;;; test-tui.scm — Tests for (geasa surfaces-tui plugin)
;;;
;;; Verifies text wrapping, command parsing, and TUI helper functions.

(define-module (test test-tui) #:use-module
               (geasa policies-guardrail plugin)
               #:use-module
               (geasa runtimes-rollback plugin)
               #:use-module
               (geasa runtimes-verify plugin)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (badb spec)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model openai)
               #:use-module
               (badb kernel registry)
               #:use-module
               (badb kernel transaction)
               #:use-module
               (badb kernel journal)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa capabilities-mcp plugin)
               #:use-module
               (geasa surfaces-tui plugin)
               #:use-module
               ((geasa surfaces-overlay plugin) #:hide (make-menu-overlay))
               #:use-module
               ((geasa surfaces-tui menus) #:select (make-menu-overlay build-default-model-menu-items default-provider-menu-items default-synth-model-menu-items default-synth-provider-menu-items))
               #:use-module
               (geasa surfaces-tui state)
               #:use-module
               (geasa surfaces-tui tools)
               #:use-module
               (geasa surfaces-tui actions)
               #:use-module
               (geasa surfaces-tui editor)
               #:use-module
               ((geasa surfaces-tui session) #:select
                (format-conversation-markdown export-conversation-markdown! default-export-markdown-path))
               #:use-module
               (geasa surfaces-tui transcript)
               #:use-module
               ((geasa surfaces-tui renderer) #:select
                (tui-transcript-search set-tui-transcript-search!
                                       tui-jump-to-bottom-visible?
                                       tui-clear-unseen-rows!
                                       tui-update-scroll-tail!
                                       tui-overlay-stack
                                       tui-push-modal-overlay!
                                       tui-pop-modal-overlay!
                                       tui-drawer-state
                                       tui-toggle-drawer!
                                       tui-cycle-drawer-panel!))
               #:use-module
               ((geasa surfaces-tui widgets) #:select
                (format-bottom-status-bar format-startup-banner))
               #:use-module
               (geasa runtimes-react plugin)
               #:use-module
               (geasa agents-lifecycle plugin)
               #:use-module
               (ice-9 threads)
               #:use-module
               (json)
               #:use-module
               (ice-9 textual-ports))

(spec-begin "surfaces-tui")

;;;
;;; 1. Word Wrapping (wrap-line and wrap-text)
;;;
(test-group "tui-wrapping"
            (let ((short-line "hello world"))
              (test-equal "short line is not wrapped" '("hello world") (wrap-line short-line 20)))

            (let* ((text "This is a sentence that should wrap nicely at word boundaries.")
                   (wrapped (wrap-line text 20)))
              (test-assert "wrapped produces multiple lines" (> (length wrapped) 1))
              (test-assert "every wrapped line is within max width"
                           (every (lambda (l) (<= (string-length l) 20)) wrapped))
              (test-equal "reconstructed string preserves all words" text (string-join wrapped " ")))

            ;; Edge cases: single word exceeding max width
            (let* ((long-word "supercalifragilisticexpialidocious")
                   (wrapped (wrap-line long-word 10)))
              (test-assert "long word is broken into chunks" (> (length wrapped) 1))
              (test-assert "all chunks <= max width" (every (lambda (l) (<= (string-length l) 10)) wrapped))
              (test-equal "concatenated chunks equal original word" long-word (apply string-append wrapped)))

            ;; Multi-line text wrapping
            (let* ((multi "Line one\nLine two is longer and needs to wrap\nLine three")
                   (wrapped (wrap-text multi 15)))
              (test-assert "multi-line wrapped produces list of lines" (> (length wrapped) 3))
              (test-assert "all lines are <= 15 chars" (every (lambda (l) (<= (string-length l) 15)) wrapped))))

;;;
;;; 2. Command Parsing (parse-command)
;;;
(test-group "tui-command-parser"
            ;; Basic commands without arguments
            (test-equal "parse /help" '("help" . "") (parse-command "/help"))
            (test-equal "parse /quit" '("quit" . "") (parse-command "/quit"))
            (test-equal "parse /features" '("features" . "") (parse-command "/features"))
            ;; Commands with arguments
            (test-equal "parse /model with argument"
                        '("model" . "minicpm5-1b:gguf:q8")
                        (parse-command "/model minicpm5-1b:gguf:q8"))
            (test-equal "parse /endpoint with URL"
                        '("endpoint" . "http://127.0.0.1:10100/inference/v1")
                        (parse-command "/endpoint http://127.0.0.1:10100/inference/v1"))
            (test-equal "parse /provider with argument"
                        '("provider" . "lmstudio")
                        (parse-command "/provider lmstudio"))
            (test-equal "parse /replay checkpoint ID"
                        '("replay" . "checkpoint-123")
                        (parse-command "/replay checkpoint-123"))
            ;; Whitespace trimming
            (test-equal
              "parse with leading and trailing whitespace"
              '("test" . "")
              (parse-command "   /test   "))
            (test-equal "parse argument with extra spaces"
                        '("model" . "llama-3")
                        (parse-command "  /model   llama-3  "))
            ;; Non-command inputs
            (test-assert "regular chat prompt returns #f"
                         (not (parse-command "Why GNU Guile?")))
            (test-assert "empty string returns #f" (not (parse-command "")))
            (test-assert
              "string with slash in middle returns #f"
              (not (parse-command "and/or question"))))

;;;
;;; 3. Input Classification (classify-input)
;;;
(test-group "tui-input-classifier"
            ;; Shell commands with '!'
            (test-equal "classify !ls" '(shell . "ls -la") (classify-input "!ls -la"))
            (test-equal "classify ! with space"
                        '(shell . "git status")
                        (classify-input "! git status"))
            (test-equal "classify ! with trailing spaces"
                        '(shell . "make test")
                        (classify-input "  ! make test   "))
            (test-equal "classify bare !" '(shell . "") (classify-input "!"))
            ;; Commas are plain chat text (the old "," scheme trigger
            ;; is gone); '(' still classifies as scheme.
            (test-equal "classify ,(+ 1 2) as chat"
                        '(chat . ",(+ 1 2)")
                        (classify-input ",(+ 1 2)"))
            (test-equal "classify , (+ 1 2) with space as chat"
                        '(chat . ", (+ 1 2)")
                        (classify-input ", (+ 1 2)"))
            (test-equal "classify bare , as chat"
                        '(chat . ",") (classify-input ","))
            (test-equal "classify direct s-expression"
                        '(scheme . "(define x 42)")
                        (classify-input "(define x 42)"))
            (test-equal
              "classify s-expression with leading whitespace"
              '(scheme . "(* x 2)")
              (classify-input "   (* x 2)  "))
            ;; Slash commands
            (test-equal "classify /help" '(slash "help" "") (classify-input "/help"))
            (test-equal "classify /model arg"
                        '(slash "model" "llama3")
                        (classify-input "/model llama3"))
            (test-equal "classify /provider arg"
                        '(slash "provider" "lmstudio")
                        (classify-input "/provider lmstudio"))
            ;; Regular chat inputs
            (test-equal "classify chat message"
                        '(chat . "Why GNU Guile?")
                        (classify-input "Why GNU Guile?"))
            (test-assert "classify empty string is #f" (not (classify-input "")))
            (test-assert "classify whitespace is #f" (not (classify-input "    "))))

;;;
;;; 4. Scheme REPL Evaluation (eval-scheme-code & make-repl-mod)
;;;
(test-group "tui-scheme-eval"
            (let*
                ((reg (make-registry))
                 (jrn
                   (make-journal
                     (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/jrn.jsonl")))
                 (mgr (make-transaction-manager reg #:journal jrn))
                 (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "dummy"))
                 (cfg (make-badb-config #:model-name "test-model"))
                 (mcp-mgr (make-mcp-manager cfg))
                 (repl-mod (make-repl-mod reg jrn mgr client cfg mcp-mgr)))
              ;; Simple arithmetic
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(+ 10 25)" repl-mod))
                (lambda (res err)
                  (test-assert "eval arithmetic succeeds" (not err))
                  (test-equal "eval arithmetic result" "=> 35" res)))
              ;; Definitions and state preservation across evaluations
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(define (double n) (* n 2))" repl-mod))
                (lambda (res err)
                  (test-assert "eval define succeeds" (not err))))
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(double 21)" repl-mod))
                (lambda (res err)
                  (test-assert "eval function call succeeds" (not err))
                  (test-equal "eval function call result" "=> 42" res)))
              ;; Accessing kernel handles
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(registry? reg)" repl-mod))
                (lambda (res err)
                  (test-assert "reg handle accessible" (not err))
                  (test-equal "reg handle is registry" "=> #t" res)))
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(journal? jrn)" repl-mod))
                (lambda (res err)
                  (test-assert "jrn handle accessible" (not err))
                  (test-equal "jrn handle is journal" "=> #t" res)))
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(badb-config? cfg)" repl-mod))
                (lambda (res err)
                  (test-assert "cfg handle accessible" (not err))
                  (test-equal "cfg handle is config" "=> #t" res)))
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(mcp-manager? mcp-mgr)" repl-mod))
                (lambda (res err)
                  (test-assert "mcp-mgr handle accessible" (not err))
                  (test-equal "mcp-mgr handle is manager" "=> #t" res)))
              ;; Error handling: numerical overflow / division by zero
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(/ 1 0)" repl-mod))
                (lambda (res err)
                  (test-assert "division by zero returns error string" (string? err))
                  (test-assert "error mentions numerical-overflow"
                               (string-contains err "numerical-overflow"))))
              ;; Error handling: syntax error
              (call-with-values
                (lambda ()
                  (eval-scheme-code "(+ 1" repl-mod))
                (lambda (res err)
                  (test-assert "incomplete syntax returns error" (string? err))
                  (test-assert "error mentions read-error" (string-contains err "read-error"))))))

;;;
;;; 5. Shell Execution (execute-shell-command)
;;;
(test-group "tui-shell-exec"
            ;; Successful echo
            (call-with-values (lambda () (execute-shell-command "echo 'hello badb shell'"))
                              (lambda (out exit-val err)
                                (test-assert "shell exec succeeds" (not err))
                                (test-equal "exit code is 0" 0 exit-val)
                                (test-equal "stdout captured" "hello badb shell" out)))

            ;; Non-zero exit code
            (call-with-values (lambda () (execute-shell-command "sh -c 'echo oops >&2; exit 42'"))
                              (lambda (out exit-val err)
                                (test-assert "shell exec captures exit" (not err))
                                (test-equal "exit code is 42" 42 exit-val)
                                (test-assert "stderr captured" (string-contains out "oops")))))

;;;
;;; 5b. Byte-exact exec log (.badb/exec-log.jsonl, BADB_EXEC_LOG override)
;;;
(test-group "tui-shell-exec-log"
            (let
                ((log-path
                   (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/execlog.jsonl")))
              (dynamic-wind
                (lambda ()
                  (setenv "BADB_EXEC_LOG" log-path)
                  (catch #t
                    (lambda ()
                      (delete-file log-path))
                    (lambda _
                      #f)))
                (lambda ()
                  (call-with-values
                    (lambda ()
                      (execute-shell-command "echo 'log me'"))
                    (lambda args
                      #f))
                  (test-assert "exec log written after a command" (file-exists? log-path))
                  (test-assert
                    "exec log line is the byte-exact command"
                    (string-contains
                      (call-with-input-file log-path get-string-all)
                      "\"cmd\":\"echo 'log me'\""))
                  (test-assert "exec log parses as JSON"
                               (let
                                   ((line
                                      (car (string-split (call-with-input-file log-path get-string-all) #\newline))))
                                 (catch #t
                                   (lambda ()
                                     (json-string->scm line)
                                     #t)
                                   (lambda _
                                     #f)))))
                (lambda ()
                  (unsetenv "BADB_EXEC_LOG")
                  (catch #t
                    (lambda ()
                      (delete-file log-path))
                    (lambda _
                      #f)))))
            ;; Empty BADB_EXEC_LOG disables logging
            (let
                ((log-path
                   (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/execlog-off.jsonl")))
              (dynamic-wind
                (lambda ()
                  (setenv "BADB_EXEC_LOG" log-path)
                  (catch #t
                    (lambda ()
                      (delete-file log-path))
                    (lambda _
                      #f)))
                (lambda ()
                  (setenv "BADB_EXEC_LOG" "")
                  (call-with-values
                    (lambda ()
                      (execute-shell-command "echo 'not logged'"))
                    (lambda args
                      #f))
                  (test-assert
                    "empty BADB_EXEC_LOG disables the exec log"
                    (not (file-exists? log-path))))
                (lambda ()
                  (unsetenv "BADB_EXEC_LOG")
                  (catch #t
                    (lambda ()
                      (delete-file log-path))
                    (lambda _
                      #f))))))

;;;
;;; 6. Model Thoughts and Reasoning Separation (split-thoughts-and-content)
;;;
(test-group "tui-thoughts-separation"
            ;; Closed <think> tag
            (call-with-values (lambda () (split-thoughts-and-content "<think>Let me reason carefully.</think>The answer is 42."))
                              (lambda (th ct)
                                (test-equal "extracts closed <think> tag thoughts" "Let me reason carefully." th)
                                (test-equal "extracts closed <think> tag content" "The answer is 42." ct)))

            ;; Closed <thought> tag
            (call-with-values (lambda () (split-thoughts-and-content "<thought>Pondering options...</thought>Option A is best."))
                              (lambda (th ct)
                                (test-equal "extracts closed <thought> tag thoughts" "Pondering options..." th)
                                (test-equal "extracts closed <thought> tag content" "Option A is best." ct)))

            ;; Streaming in-flight unclosed <think> tag
            (call-with-values (lambda () (split-thoughts-and-content "<think>Currently reasoning in real-time..."))
                              (lambda (th ct)
                                (test-equal "extracts in-flight streaming thoughts" "Currently reasoning in real-time..." th)
                                (test-equal "content is empty during in-flight thinking" "" ct)))

            ;; Multiple thought blocks
            (call-with-values (lambda () (split-thoughts-and-content "<think>Part 1</think>Content 1\n<think>Part 2</think>Content 2"))
                              (lambda (th ct)
                                (test-equal "combines multiple thought tags" "Part 1\n\nPart 2" th)
                                (test-equal "combines content around multiple thought tags" "Content 1\nContent 2" ct)))

            ;; Text with no thought tags
            (call-with-values (lambda () (split-thoughts-and-content "Pure answer with no internal thoughts."))
                              (lambda (th ct)
                                (test-assert "thoughts are #f when no tags present" (not th))
                                (test-equal "content is unchanged" "Pure answer with no internal thoughts." ct)))

            ;; Empty text
            (call-with-values (lambda () (split-thoughts-and-content ""))
                              (lambda (th ct)
                                (test-assert "thoughts are #f on empty input" (not th))
                                (test-equal "content is empty on empty input" "" ct))))

;;;
;;; 7. Slash Command Palette & Selector Filtering
;;;
(test-group "tui-slash-selector"
            ;; selector-active?
            (test-assert
              "selector is active when buffer starts with /"
              (selector-active? "/"))
            (test-assert
              "selector is active when query is being typed"
              (selector-active? "/mod"))
            (test-assert
              "selector is inactive once a space is typed (argument mode)"
              (not (selector-active? "/model ")))
            (test-assert
              "selector is inactive for normal chat"
              (not (selector-active? "hello /help")))
            (test-assert
              "selector is inactive for shell command"
              (not (selector-active? "!ls")))
            ;; %slash-commands registry contents
            (test-assert "slash commands list contains help" (assoc "help" %slash-commands))
            (test-assert "slash commands list contains model"
                         (assoc "model" %slash-commands))
            (test-assert
              "slash commands list contains endpoint"
              (assoc "endpoint" %slash-commands))
            (test-assert
              "slash commands list contains provider"
              (assoc "provider" %slash-commands))
            (test-assert "slash commands list contains mcp" (assoc "mcp" %slash-commands))
            (test-assert
              "slash commands list contains config"
              (assoc "config" %slash-commands))
            (test-assert
              "slash commands list contains guardrail"
              (assoc "guardrail" %slash-commands))
            (test-assert
              "slash commands list contains compact"
              (assoc "compact" %slash-commands))
            (test-assert
              "slash commands list contains checkpoint"
              (assoc "checkpoint" %slash-commands))
            (test-assert
              "slash commands list contains rollback"
              (assoc "rollback" %slash-commands))
            (test-assert "slash commands list contains rules"
                         (assoc "rules" %slash-commands))
            (test-assert
              "slash commands list contains geis"
              (assoc "geis" %slash-commands))
            (test-assert
              "slash commands list contains context"
              (assoc "context" %slash-commands))
            (test-assert
              "slash commands list contains features"
              (assoc "features" %slash-commands))
            (test-assert
              "slash commands list contains journal"
              (assoc "journal" %slash-commands))
            (test-assert "slash commands list does not contain test at root"
                         (not (assoc "test" %slash-commands)))
            (test-assert "slash commands list contains sh" (assoc "sh" %slash-commands))
            (test-assert "slash commands list contains eval" (assoc "eval" %slash-commands))
            (test-assert "slash commands list contains clear"
                         (assoc "clear" %slash-commands))
            (test-assert "slash commands list contains quit" (assoc "quit" %slash-commands))
            ;; matching-slash-commands filtering
            (let
                ((all-matches (matching-slash-commands "/")))
              (test-equal "bare / returns all slash commands"
                          (length %slash-commands)
                          (length all-matches)))
            (let ((m-matches (matching-slash-commands "/m")))
              (test-assert "matches commands containing m"
                           (member "model" (map car m-matches))))
            (let
                ((exact-matches (matching-slash-commands "/jour")))
              (test-equal "matches journal command" '("journal") (map car exact-matches)))
            (let
                ((geis-matches (matching-slash-commands "/geis")))
              (test-equal "matches geis command" '("geis") (map car geis-matches)))
            (let
                ((no-matches (matching-slash-commands "/xyznonexistent")))
              (test-assert "empty list for non-matching query"
                           (and (null? no-matches)
                                ;; verify selector-visible-slice bounds indices within the box
                                (call-with-values (lambda () (selector-visible-slice %slash-commands 7 0))
                                                  (lambda (vis offset sel-pos above below)
                                                    (and (= (length vis) 7) (= offset 0) (= sel-pos 0) (= above 0) (> below 0))))
                                (call-with-values (lambda () (selector-visible-slice %slash-commands 7 6))
                                                  (lambda (vis offset sel-pos above below)
                                                    (and (= (length vis) 7) (= offset 0) (= sel-pos 6) (= above 0) (> below 0))))
                                (call-with-values (lambda () (selector-visible-slice %slash-commands 7 7))
                                                  (lambda (vis offset sel-pos above below)
                                                    (and (= (length vis) 7) (= offset 1) (= sel-pos 6) (= above 1))))
                                (call-with-values (lambda () (selector-visible-slice %slash-commands 7 999))
                                                  (lambda (vis offset sel-pos above below)
                                                    (and (= (length vis) 7)
                                                         (= offset (- (length %slash-commands) 7))
                                                         (= sel-pos 6)
                                                         (= below 0))))))))

;;;
;;; 8. Morphing Single-Character Prompt Indicators (get-prompt-indicator)
;;;
(test-group "tui-prompt-indicator"
            ;; Idle prompt: single-character ❯ (fallback mode)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "idle prompt is single char ❯" "❯" glyph)
                (test-equal "idle prompt uses the accent role" 'accent role)
                (test-assert "idle prompt is bold" bold?)))
            ;; Shell mode: single-character $
            (call-with-values
              (lambda ()
                (get-prompt-indicator "!git status" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "shell prompt is single char $" "$" glyph)
                (test-equal "shell prompt uses the shell role" 'shell role)
                (test-assert "shell prompt is bold" bold?)))
            ;; Scheme mode: single-character λ (sexp buffers; comma buffers are chat)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "(+ 1 2)" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "scheme prompt is single char λ" "λ" glyph)
                (test-equal "scheme prompt uses the scheme role" 'scheme role)
                (test-assert "scheme prompt is bold" bold?)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator ",(+ 1 2)" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "comma buffer shows the chat glyph" "❯" glyph)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "(define x 42)" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "s-expr prompt is single char λ" "λ" glyph)
                (test-equal "s-expr prompt uses the scheme role" 'scheme role)))
            ;; Slash command mode: the slash stays in the entry field; the
            ;; indicator glyph must not duplicate it.
            (call-with-values
              (lambda ()
                (get-prompt-indicator "/model" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "slash prompt keeps the chat glyph" "❯" glyph)
                (test-equal "slash prompt uses the accent role" 'accent role)))
            ;; Task-based morphing indicators (fallback mode)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "STREAMING..." 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "streaming prompt is single char ⟳" "⟳" glyph)
                (test-equal "streaming prompt uses the status role" 'status role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "EXEC..." 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "executing prompt is single char ◆" "◆" glyph)
                (test-equal "executing prompt uses the shell role" 'shell role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "TOOL: read_file..." 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "tool prompt is single char ◆" "◆" glyph)
                (test-equal "tool prompt uses the tool-call role" 'tool-call role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "REACT [1/8]" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "react prompt is single char ◆" "◆" glyph)
                (test-equal "react prompt uses the tool-call role" 'tool-call role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "EVAL..." 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "evaluating prompt is single char λ" "λ" glyph)
                (test-equal "evaluating prompt uses the scheme role" 'scheme role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "TESTING..." 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "testing prompt is single char ◆" "◆" glyph)
                (test-equal "testing prompt uses the warning role" 'warning role)))
            ;; Nerd Font chrome indicators (nerd? #t)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal "nerd idle prompt uses prompt icon" (nerd-icon 'prompt #t) glyph)
                (test-equal "nerd idle prompt uses accent role" 'accent role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "!ls" "READY" 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal "nerd shell prompt uses shell icon" (nerd-icon 'shell #t) glyph)
                (test-equal "nerd shell prompt uses shell role" 'shell role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "STREAMING..." 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal "nerd streaming prompt uses sync icon" (nerd-icon 'sync #t) glyph)
                (test-equal "nerd streaming prompt uses status role" 'status role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "EXEC..." 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal "nerd exec prompt uses shell icon" (nerd-icon 'shell #t) glyph)
                (test-equal "nerd exec prompt uses shell role" 'shell role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "TOOL: read_file..." 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal "nerd tool prompt uses tool icon" (nerd-icon 'tool #t) glyph)
                (test-equal "nerd tool prompt uses tool-call role" 'tool-call role)))
            ;; Chrome icon table entries
            (test-equal "angle icon fallback is ▸" "▸" (nerd-icon 'angle #f))
            (test-assert
              "nerd chrome icons differ from unicode fallbacks"
              (and
                (not (string=? (nerd-icon 'prompt #t) (nerd-icon 'prompt #f)))
                (not (string=? (nerd-icon 'sync #t) (nerd-icon 'sync #f)))
                (not (string=? (nerd-icon 'angle #t) (nerd-icon 'angle #f))))))

;;;
;;; 9. Slim Header, Rule & Keymap Layout Formatters
;;;
(test-group "tui-header-and-rule-formatters"
            ;; Header segments
            (let ((segs (format-header-segments 80 "READY" "minicpm5-1b:gguf:q8" 3 5)))
              (test-equal "header starts with the accent wordmark at column 0"
                          '(0 "badb" accent #t)
                          (car segs))
              (test-assert "header carries the model name in dim after the wordmark"
                           (find (lambda (s) (equal? s (list 5 "minicpm5-1b:gguf:q8" 'dim #f)))
                                 segs))
              (test-assert "header carries the status word in the success role"
                           (find (lambda (s)
                                   (and (string=? (cadr s) "READY") (eq? (caddr s) 'success)))
                                 segs))
              (test-assert "header carries the feature count when nonzero"
                           (find (lambda (s) (string-contains (cadr s) "3 feats")) segs))
              (test-assert "header carries the checkpoint count when nonzero"
                           (find (lambda (s) (string-contains (cadr s) "5 chkpts")) segs))
              (test-assert "rightmost header segment fits the terminal width"
                           (let ((last-seg (car (reverse segs))))
                             (<= (+ (car last-seg) (string-length (cadr last-seg))) 80))))

            (let ((segs (format-header-segments 100 "READY" "minicpm5-1b:gguf:q8" 3 5 "1/2")))
              (test-assert "header carries the mcp count when provided"
                           (find (lambda (s) (string-contains (cadr s) "mcp 1/2")) segs))
              (test-assert "wide header still fits the terminal width"
                           (let ((last-seg (car (reverse segs))))
                             (<= (+ (car last-seg) (string-length (cadr last-seg))) 100))))

            ;; Zero counts drop out entirely
            (let ((segs (format-header-segments 80 "READY" "minicpm" 0 0)))
              (test-assert "zero counts are omitted from the header"
                           (not (find (lambda (s)
                                        (or (string-contains (cadr s) "feats")
                                            (string-contains (cadr s) "chkpts")))
                                      segs))))

            ;; Narrow terminals drop the least important right items first
            (let ((segs (format-header-segments 28 "READY" "minicpm5-1b:gguf:q8" 3 5 "1/2")))
              (test-equal "narrow header keeps the wordmark segment"
                          "badb"
                          (cadr (car segs)))
              (test-assert "narrow header keeps the status segment"
                           (find (lambda (s) (string=? (cadr s) "READY")) segs))
              (test-assert "narrow header drops the mcp count"
                           (not (find (lambda (s) (string-contains (cadr s) "mcp")) segs))))

            ;; Thin horizontal rule under the header
            (let ((rule (format-rule-line 80)))
              (test-equal "rule line fills the terminal width" 80 (string-length rule))
              (test-equal "rule line ends with the rule char" #\─ (string-ref rule 79))
              (test-equal "rule line consists of rule chars only"
                          (make-string 80 #\─)
                          rule)))

(test-group "tui-keymap-hints"
            (test-assert "chat keymap lists the modal prompt keys"
                         (string-contains (format-keymap-line 'chat) "! shell"))
            (test-assert "chat keymap lists the message selection keys"
                         (string-contains (format-keymap-line 'chat) "^↑/^↓ select"))
            (test-assert "chat keymap lists the collapse key"
                         (string-contains (format-keymap-line 'chat) "^e collapse"))
            (test-assert "shell keymap documents the run key"
                         (string-contains (format-keymap-line 'shell) "enter:run"))
            (test-assert "shell keymap documents the return key"
                         (string-contains (format-keymap-line 'shell) "backspace:back to chat"))
            (test-assert "scheme keymap documents the eval key"
                         (string-contains (format-keymap-line 'scheme) "enter:eval"))
            (test-assert "selector keymap documents the palette keys"
                         (string-contains (format-keymap-line 'selector) "↑↓:choose"))
            (test-assert "menu keymap documents the menu keys"
                         (string-contains (format-keymap-line 'menu) "enter:apply"))
            (test-assert "unknown modes fall back to the chat keymap"
                         (string=? (format-keymap-line 'anything-else)
                                   (format-keymap-line 'chat))))

;;;
;;; 10. Modal Prompt Switching & Mode Hints
;;;
(test-group "tui-modal-prompt-switching"
            ;; Mode-based indicators (fallback mode)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'shell #f))
              (lambda (glyph role bold?)
                (test-equal "shell mode indicator is $" "$" glyph)
                (test-equal "shell mode uses the shell role" 'shell role)
                (test-assert "shell mode indicator is bold" bold?)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'scheme #f))
              (lambda (glyph role bold?)
                (test-equal "scheme mode indicator is λ" "λ" glyph)
                (test-equal "scheme mode uses the scheme role" 'scheme role)
                (test-assert "scheme mode indicator is bold" bold?)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'chat #f))
              (lambda (glyph role bold?)
                (test-equal "chat mode indicator is ❯" "❯" glyph)
                (test-equal "chat mode uses the accent role" 'accent role)
                (test-assert "chat mode indicator is bold" bold?)))
            ;; Mode-based indicators (Nerd Font mode)
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'shell #t))
              (lambda (glyph role _bold?)
                (test-equal
                  "nerd shell mode indicator uses shell icon"
                  (nerd-icon 'shell #t)
                  glyph)
                (test-equal "nerd shell mode uses the shell role" 'shell role)))
            (call-with-values
              (lambda ()
                (get-prompt-indicator "" "READY" 'chat #t))
              (lambda (glyph role _bold?)
                (test-equal
                  "nerd chat mode indicator uses prompt icon"
                  (nerd-icon 'prompt #t)
                  glyph)
                (test-equal "nerd chat mode uses the accent role" 'accent role)))
            ;; Mode-based keymap hints
            (test-assert "shell keymap names the shell mode"
                         (string-contains (format-keymap-line 'shell) "enter:run"))
            (test-assert
              "shell keymap documents the backspace return"
              (string-contains (format-keymap-line 'shell) "backspace:back to chat"))
            (test-assert
              "scheme keymap names the scheme mode"
              (string-contains (format-keymap-line 'scheme) "enter:eval"))
            (test-assert
              "scheme keymap documents the backspace return"
              (string-contains (format-keymap-line 'scheme) "backspace:back to chat")))

;;;
;;; 11. Scheme Expression Normalization (normalize-scheme-expr)
;;;
(test-group "tui-scheme-normalization"
            (test-equal "preserves balanced s-expressions" "(+ 1 2)" (normalize-scheme-expr "(+ 1 2)"))

            (test-equal "auto-wraps multiple tokens without parens" "(+ 1 2)" (normalize-scheme-expr "+ 1 2"))

            (test-equal "auto-wraps trailing paren missing opening paren" "(+ 1 2)" (normalize-scheme-expr "+ 1 2)"))

            (test-equal "preserves standalone identifier" "reg" (normalize-scheme-expr "reg"))

            (test-equal "preserves standalone literal number" "42" (normalize-scheme-expr "42"))

            (test-equal "preserves complex definition"
                        "(define (double x) (* x 2))" (normalize-scheme-expr "(define (double x) (* x 2))")))

;;;
;;; 12. Visual Hierarchy & Token Segmentation (segment-line)
;;;
(test-group "tui-token-segmentation"
            ;; Plain text without special tokens
            (let ((segs (segment-line "Simple text with no tokens")))
              (test-equal "plain text is single chunk" 1 (length segs))
              (test-equal "plain text chunk uses the default role" 'default (cadr (car segs)))
              (test-assert "plain text chunk is not bold" (not (caddr (car segs)))))

            ;; Status tags
            (let ((segs-running (segment-line "[RUNNING]")))
              (test-equal "running status text" "[RUNNING]" (caar segs-running))
              (test-equal "running status uses the success role" 'success (cadar segs-running))
              (test-assert "running status is bold" (caddar segs-running)))

            (let ((segs-stopped (segment-line "[STOPPED]")))
              (test-equal "stopped status text" "[STOPPED]" (caar segs-stopped))
              (test-equal "stopped status uses the warning role" 'warning (cadar segs-stopped))
              (test-assert "stopped status is bold" (caddar segs-stopped)))

            (let ((segs-deny (segment-line "[DENY]")))
              (test-equal "deny status text" "[DENY]" (caar segs-deny))
              (test-equal "deny status uses the error role" 'error (cadar segs-deny))
              (test-assert "deny status is bold" (caddar segs-deny)))

            ;; Bullets
            (let ((segs-bullet (segment-line "• list item")))
              (test-equal "bullet glyph text" "• " (caar segs-bullet))
              (test-equal "bullet glyph uses the accent role" 'accent (cadar segs-bullet))
              (test-assert "bullet glyph is bold" (caddar segs-bullet))
              (test-equal "bullet content uses the default role" 'default (cadr (cadr segs-bullet))))

            ;; Property keys
            (let ((segs-key (segment-line "Model: moonshotai/kimi-k2.6")))
              (test-equal "property key text" "Model: " (caar segs-key))
              (test-equal "property key uses the accent role" 'accent (cadar segs-key))
              (test-equal "property value uses the default role" 'default (cadr (cadr segs-key))))

            ;; Composite MCP line: "  • filesystem: [RUNNING] (14 tools)"
            (let ((segs-mcp (segment-line "  • filesystem: [RUNNING] (14 tools)")))
              (test-assert "composite line has multiple styled segments" (>= (length segs-mcp) 5))
              ;; Verify presence of green [RUNNING] segment
              (let ((running-seg (find (lambda (s) (string=? (car s) "[RUNNING]")) segs-mcp)))
                (test-assert "running tag found in segments" running-seg)
                (test-equal "running tag uses the success role" 'success (cadr running-seg))
                (test-assert "running tag is bold" (caddr running-seg)))
              ;; Verify presence of cyan filesystem: key
              (let ((key-seg (find (lambda (s) (string=? (car s) "filesystem: ")) segs-mcp)))
                (test-assert "filesystem key found in segments" key-seg)
                (test-equal "filesystem key uses the accent role" 'accent (cadr key-seg))))

            ;; URL preservation (not broken by key label regex)
            (let ((segs-url (segment-line "Endpoint: https://openrouter.ai/api/v1")))
              (test-equal "endpoint key is matched" "Endpoint: " (caar segs-url))
              (test-equal "url is preserved intact as default role"
                          "https://openrouter.ai/api/v1" (car (cadr segs-url)))
              (test-equal "url uses the default role" 'default (cadr (cadr segs-url)))))

;;;
;;; 13. Input Buffer Cursor Editing Helpers
;;;
(test-group "tui-input-cursor"
            ;; insert-at: start / middle / end
            (call-with-values (lambda () (insert-at "world" 0 "hello "))
                              (lambda (buf pos)
                                (test-equal "insert at start" "hello world" buf)
                                (test-equal "insert at start moves cursor past str" 6 pos)))

            (call-with-values (lambda () (insert-at "ad" 1 "bc"))
                              (lambda (buf pos)
                                (test-equal "insert in middle" "abcd" buf)
                                (test-equal "insert in middle moves cursor past str" 3 pos)))

            (call-with-values (lambda () (insert-at "hello" 5 " world"))
                              (lambda (buf pos)
                                (test-equal "insert at end" "hello world" buf)
                                (test-equal "insert at end moves cursor past str" 11 pos)))

            (call-with-values (lambda () (insert-at "abc" 99 "X"))
                              (lambda (buf pos)
                                (test-equal "insert beyond end clamps to end" "abcX" buf)
                                (test-equal "insert beyond end cursor at new end" 4 pos)))

            (call-with-values (lambda () (insert-at "abc" -3 "X"))
                              (lambda (buf pos)
                                (test-equal "insert before start clamps to 0" "Xabc" buf)
                                (test-equal "insert before start cursor after str" 1 pos)))

            ;; backspace-at: no-op at 0, delete before cursor
            (call-with-values (lambda () (backspace-at "hello" 0))
                              (lambda (buf pos)
                                (test-equal "backspace at 0 is a no-op" "hello" buf)
                                (test-equal "backspace at 0 keeps cursor at 0" 0 pos)))

            (call-with-values (lambda () (backspace-at "hello" 2))
                              (lambda (buf pos)
                                (test-equal "backspace mid-buffer deletes char before cursor" "hllo" buf)
                                (test-equal "backspace mid-buffer moves cursor left" 1 pos)))

            (call-with-values (lambda () (backspace-at "hello" 5))
                              (lambda (buf pos)
                                (test-equal "backspace at end deletes last char" "hell" buf)
                                (test-equal "backspace at end moves cursor left" 4 pos)))

            ;; delete-at: KEY_DC semantics, no-op at end
            (call-with-values (lambda () (delete-at "hello" 5))
                              (lambda (buf pos)
                                (test-equal "delete at end is a no-op" "hello" buf)
                                (test-equal "delete at end keeps cursor" 5 pos)))

            (call-with-values (lambda () (delete-at "hello" 1))
                              (lambda (buf pos)
                                (test-equal "delete mid-buffer removes char at cursor" "hllo" buf)
                                (test-equal "delete mid-buffer keeps cursor" 1 pos)))

            (call-with-values (lambda () (delete-at "hello" 0))
                              (lambda (buf pos)
                                (test-equal "delete at start removes first char" "ello" buf)
                                (test-equal "delete at start keeps cursor at 0" 0 pos)))

            ;; clamp-cursor
            (test-equal "clamp negative pos to 0" 0 (clamp-cursor -5 "abc"))
            (test-equal "clamp pos beyond end to length" 3 (clamp-cursor 99 "abc"))
            (test-equal "clamp keeps valid position" 2 (clamp-cursor 2 "abc"))
            (test-equal "clamp on empty buffer is 0" 0 (clamp-cursor 3 ""))

            ;; input-visible-window: buffer fits entirely
            (call-with-values (lambda () (input-visible-window "abc" 2 10))
                              (lambda (vis cx)
                                (test-equal "short buffer shown whole" "abc" vis)
                                (test-equal "short buffer cursor keeps absolute offset" 2 cx)))

            ;; cursor at start of long buffer: no scroll, cursor at x 0
            (call-with-values (lambda () (input-visible-window "0123456789" 0 5))
                              (lambda (vis cx)
                                (test-equal "cursor at start shows window head" "01234" vis)
                                (test-equal "cursor at start x is 0" 0 cx)))

            ;; cursor past right edge: window scrolls to keep cursor visible with right context
            (call-with-values (lambda () (input-visible-window "0123456789" 7 5))
                              (lambda (vis cx)
                                (test-equal "cursor past right edge scrolls window" "45678" vis)
                                (test-equal "cursor past right edge keeps cursor in window" 3 cx)
                                (test-assert "cursor past right edge shows right context"
                                             (and (>= cx 0) (< cx 4)))))

            ;; cursor at very end of long buffer: tail window, cursor after last char
            (call-with-values (lambda () (input-visible-window "0123456789" 10 5))
                              (lambda (vis cx)
                                (test-equal "cursor at end shows tail window" "56789" vis)
                                (test-equal "cursor at end x equals window width" 5 cx)))

            ;; tiny avail-width: single column window
            (call-with-values (lambda () (input-visible-window "abcdef" 2 1))
                              (lambda (vis cx)
                                (test-equal "tiny width shows char at cursor" "c" vis)
                                (test-equal "tiny width cursor x is 0" 0 cx)))

            (call-with-values (lambda () (input-visible-window "abcdef" 6 1))
                              (lambda (vis cx)
                                (test-equal "tiny width at end shows empty window" "" vis)
                                (test-equal "tiny width at end cursor x is 0" 0 cx)))

            ;; cursor position is always inside the window
            (test-assert "cursor always visible in window for sweep of positions"
                         (let loop ((pos 0) (ok? #t))
                                   (if (> pos 12)
                                     ok?
                                     (call-with-values
                                       (lambda () (input-visible-window "0123456789AB" pos 5))
                                       (lambda (vis cx)
                                         (loop (+ pos 1)
                                               (and ok?
                                                    (<= 0 cx 5)
                                                    (or (= cx 5)
                                                        (string-prefix? (substring vis cx (min (string-length vis) (+ cx 1)))
                                                                        (substring "0123456789AB" pos)))))))))))

;;;
;;; 14. Input History Recall & Session Persistence
;;;
(test-group "tui-input-history"
            ;; Construction & accessors
            (let ((h (make-history)))
              (test-assert "fresh history object" (input-history? h))
              (test-equal "fresh history is empty" '() (history-entries h))
              (test-equal "fresh history length is 0" 0 (history-length h)))

            (let ((h (make-history '("alpha" "beta"))))
              (test-equal "seeded entries are oldest first"
                          '("alpha" "beta")
                          (history-entries h))
              (test-equal "seeded history length is 2" 2 (history-length h)))

            ;; history-add: appending, trimming, and dedupe
            (let ((h (make-history)))
              (test-equal "history-add returns #t on append" #t (history-add h "first"))
              (test-equal "history-add returns #t on second append" #t (history-add h "second"))
              (test-equal "history-add appends in order"
                          '("first" "second")
                          (history-entries h))
              (test-equal "history-add skips identical most recent entry"
                          #f
                          (history-add h "second"))
              (test-equal "dedupe keeps length unchanged" 2 (history-length h))
              (test-equal "history-add trims surrounding whitespace"
                          #t
                          (history-add h "  padded  "))
              (test-equal "trimmed entry compared against most recent"
                          #f
                          (history-add h "padded"))
              (test-equal "history-add skips empty input" #f (history-add h ""))
              (test-equal "history-add skips whitespace-only input" #f (history-add h "   "))
              (test-equal "skips leave length unchanged" 3 (history-length h))
              (test-equal "re-adding an older value is allowed"
                          #t
                          (history-add h "first")))

            ;; Cap behavior: oldest entries dropped beyond the 500 cap
            (let ((h (make-history)))
              (let loop ((i 0))
                        (when (< i (+ %history-max-entries 5))
                          (history-add h (format #f "cmd-~a" i))
                          (loop (+ i 1))))
              (test-equal "history is capped at the maximum"
                          %history-max-entries
                          (history-length h))
              (test-equal "oldest entries are dropped on cap"
                          "cmd-5"
                          (car (history-entries h)))
              (test-equal "newest entry is preserved on cap"
                          (format #f "cmd-~a" (+ %history-max-entries 4))
                          (last (history-entries h))))

            ;; Recall ordering: Up walks older, Down walks newer
            (let ((h (make-history '("one" "two" "three"))))
              (test-equal "first Up recalls the newest entry" "three" (history-recall h -1))
              (test-equal "recall position is the newest index" 2 (history-recall-position h))
              (test-equal "second Up recalls the older entry" "two" (history-recall h -1))
              (test-equal "third Up recalls the oldest entry" "one" (history-recall h -1))
              (test-equal "Up at the oldest entry stays at the oldest"
                          "one"
                          (history-recall h -1))
              (test-equal "Down recalls the newer entry" "two" (history-recall h 1))
              (test-equal "Down again recalls the newest entry" "three" (history-recall h 1))
              (test-equal "Down past the newest returns #f (restore draft)"
                          #f
                          (history-recall h 1))
              (test-equal "Down at the draft boundary still returns #f"
                          #f
                          (history-recall h 1))
              (test-equal "recall position resets to draft at newest boundary"
                          #f
                          (history-recall-position h))
              (test-equal "Up from draft again recalls the newest"
                          "three"
                          (history-recall h -1)))

            ;; Empty history never recalls
            (let ((h (make-history)))
              (test-equal "Up on an empty history returns #f" #f (history-recall h -1))
              (test-equal "Down on an empty history returns #f" #f (history-recall h 1)))

            ;; Reset-on-edit semantics
            (let ((h (make-history '("one" "two" "three"))))
              (history-recall h -1)
              (history-recall h -1)
              (test-equal "recall position is mid-history before reset"
                          1
                          (history-recall-position h))
              (history-reset-nav h)
              (test-equal "history-reset-nav returns to the draft boundary"
                          #f
                          (history-recall-position h))
              (test-equal "Up after reset starts from the newest entry"
                          "three"
                          (history-recall h -1))
              (history-reset-nav h)
              (test-equal "Down after reset stays at draft (no stale restore)"
                          #f
                          (history-recall h 1))))

;;;
;;; 15. Input History JSONL Persistence
;;;
(test-group "tui-input-history-jsonl"
            ;; Serialize / parse round-trip
            (let* ((line (history-entry->jsonl-line "ls -la" "shell" 1700000000))
                   (entry (jsonl-line->history-entry line)))
              (test-assert "serialized line is a string" (string? line))
              (test-equal "round-trip preserves input" "ls -la" (assoc-ref entry "input"))
              (test-equal "round-trip preserves mode" "shell" (assoc-ref entry "mode"))
              (test-equal "round-trip preserves timestamp" 1700000000 (assoc-ref entry "ts")))

            ;; Special characters survive the round-trip on a single line
            (let* ((tricky "say \"hi\"\nnewline & <tag>")
                   (line (history-entry->jsonl-line tricky "chat" 1))
                   (entry (jsonl-line->history-entry line)))
              (test-equal "serialized line contains no raw newline"
                          #f
                          (string-index line #\newline))
              (test-equal "round-trip preserves escaped special characters"
                          tricky
                          (assoc-ref entry "input")))

            ;; Defensive parsing
            (test-equal "parse blank line returns #f" #f (jsonl-line->history-entry ""))
            (test-equal "parse whitespace line returns #f" #f (jsonl-line->history-entry "   "))
            (test-equal "parse garbage returns #f" #f (jsonl-line->history-entry "not json {"))
            (test-equal "parse entry without input returns #f"
                        #f
                        (jsonl-line->history-entry "{\"mode\":\"chat\"}"))
            (let ((minimal (jsonl-line->history-entry "{\"input\":\"hi\"}")))
              (test-equal "entry missing mode defaults to chat" "chat" (assoc-ref minimal "mode"))
              (test-equal "entry missing ts defaults to 0" 0 (assoc-ref minimal "ts")))
            (test-equal "serialize symbol mode as string"
                        "scheme"
                        (assoc-ref (jsonl-line->history-entry
                                     (history-entry->jsonl-line "(+ 1 2)" 'scheme 42))
                                   "mode"))
            (test-equal "serialize non-string input defensively"
                        "42"
                        (assoc-ref (jsonl-line->history-entry
                                     (history-entry->jsonl-line 42 "chat" 0))
                                   "input")))

;;;
;;; 16. Input History File Load & Append
;;;
(test-group "tui-input-history-persistence"
            (let
                ((path (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/history.jsonl")))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f))
              (test-equal "append writes and returns #t"
                          #t
                          (append-history-file-entry! path "alpha" "chat"))
              (test-equal "append is idempotent on success"
                          #t
                          (append-history-file-entry! path "beta" "shell"))
              (test-equal "load returns inputs oldest first"
                          '("alpha" "beta")
                          (load-history-file path))
              (test-equal
                "load missing file yields empty history"
                '()
                (load-history-file
                  (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/no-such-history.jsonl")))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f)))
            ;; Load respects the 500-entry cap
            (let
                ((path
                   (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/history-cap.jsonl")))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f))
              (call-with-output-file path
                                     (lambda (port)
                                       (let loop
                                         ((i 0))
                                         (when (< i (+ %history-max-entries 2))
                                           (display (history-entry->jsonl-line (format #f "cmd-~a" i) "chat" i) port)
                                           (newline port)
                                           (loop (+ i 1))))))
              (let ((loaded (load-history-file path)))
                (test-equal "load respects the entry cap" %history-max-entries (length loaded))
                (test-equal "load drops the oldest entries beyond the cap" "cmd-2" (car loaded)))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f))))

;;;
;;; 17. Chat Session Persistence (/resume)
;;;
(test-group "tui-session-turn-jsonl"
            ;; Serialize / parse round-trip of one conversation turn
            (let* ((line (turn->jsonl-line '((role . "user") (content . "hello there"))))
                   (turn (jsonl-line->turn line)))
              (test-assert "serialized line is a string" (string? line))
              (test-equal "serialized line contains no raw newline"
                          #f
                          (string-index line #\newline))
              (test-equal "round-trip preserves role" "user" (assoc-ref turn 'role))
              (test-equal "round-trip preserves content"
                          "hello there"
                          (assoc-ref turn 'content)))

            ;; Special characters survive the round-trip on a single line
            (let* ((tricky "say \"hi\"\nnewline & <tool_call>")
                   (turn (jsonl-line->turn (turn->jsonl-line
                                             `((role . "assistant") (content . ,tricky))))))
              (test-equal "round-trip preserves escaped special characters"
                          tricky
                          (assoc-ref turn 'content)))

            ;; Defensive parsing
            (test-equal "parse blank line returns #f" #f (jsonl-line->turn ""))
            (test-equal "parse garbage returns #f" #f (jsonl-line->turn "not json {"))
            (test-equal "parse entry without content returns #f"
                        #f
                        (jsonl-line->turn "{\"role\":\"user\"}"))
            (test-equal "serialize non-string content defensively"
                        "42"
                        (assoc-ref (jsonl-line->turn (turn->jsonl-line '((role . "user") (content . 42))))
                                   'content)))

(test-group "tui-session-file-persistence"
            (let
                ((path (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/session.jsonl")))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f))
              (test-equal "persist writes and returns #t"
                          #t
                          (persist-session-file! path
                                                 `(((role . "system") (content . "big system prompt"))
                                                   ((role . "user") (content . "hello"))
                                                   ((role . "assistant") (content . "hi there")))))
              (let ((loaded (load-session-file path)))
                (test-equal "load restores the turn count" 3 (length loaded))
                (test-equal
                  "load restores the system prompt first line"
                  "big system prompt"
                  (assoc-ref (car loaded) 'content))
                (test-equal "load preserves roles" "user" (assoc-ref (cadr loaded) 'role))
                (test-equal "load preserves content" "hello" (assoc-ref (cadr loaded) 'content)))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f)))
            ;; Malformed lines are skipped on load
            (let
                ((path
                   (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/session-bad.jsonl")))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f))
              (call-with-output-file path
                                     (lambda (port)
                                       (display (turn->jsonl-line '((role . "user") (content . "good"))) port)
                                       (newline port)
                                       (display "this is not json" port)
                                       (newline port)
                                       (display (turn->jsonl-line '((role . "assistant") (content . "fine"))) port)
                                       (newline port)))
              (let ((loaded (load-session-file path)))
                (test-equal "malformed lines skipped, good lines kept" 2 (length loaded))
                (test-equal "kept content survives" "good" (assoc-ref (car loaded) 'content)))
              (catch #t
                (lambda ()
                  (delete-file path))
                (lambda _
                  #f)))
            (test-equal
              "load missing session yields empty list"
              '()
              (load-session-file
                (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/no-such-session.jsonl"))))

(test-group "tui-recent-session-files"
            (let
                ((dir (mkdtemp "/tmp/badb-tui-sess-XXXXXX")))
              (catch #t
                (lambda ()
                  (delete-file (string-append dir "/a.jsonl")))
                (lambda _
                  #f))
              (catch #t
                (lambda ()
                  (delete-file (string-append dir "/b.jsonl")))
                (lambda _
                  #f))
              (catch #t
                (lambda ()
                  (rmdir dir))
                (lambda _
                  #f))
              (test-equal "missing directory yields empty list"
                          '()
                          (recent-session-files dir))
              (catch #t
                (lambda ()
                  (mkdir dir)
                  #t)
                (lambda _
                  #f))
              (let
                  ((a (string-append dir "/a.jsonl")) (b (string-append dir "/b.jsonl")))
                (call-with-output-file a
                                       (lambda (port)
                                         (display "x" port)))
                (call-with-output-file b
                                       (lambda (port)
                                         (display "x" port)))
                (utime a 100 100)
                (utime b 200 200)
                (test-equal "most recently modified first"
                            (list b a)
                            (recent-session-files dir))
                (test-equal "non-jsonl entries ignored" 2 (length (recent-session-files dir))))
              (catch #t
                (lambda ()
                  (delete-file (string-append dir "/a.jsonl")))
                (lambda _
                  #f))
              (catch #t
                (lambda ()
                  (delete-file (string-append dir "/b.jsonl")))
                (lambda _
                  #f))
              (catch #t
                (lambda ()
                  (rmdir dir))
                (lambda _
                  #f)))
            ;; Listing caps at 7 entries
            (let
                ((dir (mkdtemp "/tmp/badb-tui-sesscap-XXXXXX")))
              (catch #t
                (lambda ()
                  (system* "rm" "-rf" dir))
                (lambda _
                  #f))
              (catch #t
                (lambda ()
                  (mkdir dir)
                  #t)
                (lambda _
                  #f))
              (let loop
                ((i 0))
                (when (< i 9)
                  (call-with-output-file
                    (string-append dir "/s" (number->string i) ".jsonl")
                    (lambda (port)
                      (display "x" port)))
                  (loop (+ i 1))))
              (test-equal "listing capped at 7 most recent"
                          7
                          (length (recent-session-files dir)))
              (catch #t
                (lambda ()
                  (system* "rm" "-rf" dir))
                (lambda _
                  #f))))

(test-group "tui-session-helpers"
            (test-equal "truncate-string keeps short strings"
                        "short.jsonl"
                        (truncate-string "short.jsonl" 12))
            (test-equal "truncate-string caps long strings with ellipsis"
                        (string-append (make-string 37 #\a) "...")
                        (truncate-string (make-string 60 #\a) 40))
            (test-assert "sessions dir is a string ending in badb/sessions"
                         (string-suffix? "/badb/sessions" (default-sessions-dir)))
            (test-assert "session file path is jsonl under the sessions dir"
                         (and (string-suffix? ".jsonl" (session-file-path))
                              (string-contains (session-file-path) (default-sessions-dir)))))

;;;
;;; 18. Message Collapse State Helpers
;;;
(test-group "tui-message-collapse"
            ;; Flag presence & lookup
            (test-assert "absent collapsed flag means not collapsed"
                         (not (message-collapsed? `((role . "user") (content . "hi")))))
            (test-assert "truthy collapsed flag means collapsed"
                         (message-collapsed? `((role . "user") (content . "hi") (collapsed? . #t))))

            ;; make-collapsed-message: pure constructor
            (let ((orig `((role . "assistant") (thoughts . "abc") (content . "def"))))
              (test-assert "make-collapsed-message sets the flag"
                           (message-collapsed? (make-collapsed-message orig)))
              (test-assert "make-collapsed-message leaves the original untouched"
                           (not (message-collapsed? orig))))

            ;; message-with-collapsed: pure update / removal
            (let* ((orig `((role . "user") (content . "hi")))
                   (collapsed (message-with-collapsed orig #t))
                   (restored (message-with-collapsed collapsed #f)))
              (test-assert "message-with-collapsed #t collapses" (message-collapsed? collapsed))
              (test-assert "message-with-collapsed #f expands" (not (message-collapsed? restored)))
              (test-equal "flag removal round-trips to the original alist" orig restored))

            ;; Toggle round-trip preserving payload fields
            (let* ((m `((role . "assistant") (thoughts . "deep thoughts") (content . "final answer")))
                   (once (message-toggle-collapsed m))
                   (twice (message-toggle-collapsed once)))
              (test-assert "toggle collapses an expanded message" (message-collapsed? once))
              (test-assert "toggle expands a collapsed message" (not (message-collapsed? twice)))
              (test-equal "round-trip preserves role" "assistant" (assoc-ref twice 'role))
              (test-equal "round-trip preserves thoughts" "deep thoughts" (assoc-ref twice 'thoughts))
              (test-equal "round-trip preserves content" "final answer" (assoc-ref twice 'content)))

            ;; default-collapsed-role? per role
            (test-assert "thought cards collapse by default" (default-collapsed-role? "thought"))
            (test-assert "thinking cards collapse by default" (default-collapsed-role? "thinking"))
            (test-assert "symbol thought collapses by default" (default-collapsed-role? 'thought))
            (for-each
              (lambda (r)
                (test-assert (format #f "role '~a' stays expanded by default" r)
                             (not (default-collapsed-role? r))))
              '("user" "assistant" "system" "notice" "error" "shell-cmd" "shell-out"
                "scheme-in" "scheme-out" "tool-call" "tool-result"))

            ;; message-collapsible?
            (test-assert "user message with content is collapsible"
                         (message-collapsible? `((role . "user") (content . "hi"))))
            (test-assert "assistant message with thoughts is collapsible"
                         (message-collapsible? `((role . "assistant") (thoughts . "hmm") (content . ""))))
            (test-assert "empty message is not collapsible"
                         (not (message-collapsible? `((role . "user") (content . "")))))
            (test-assert "whitespace-only message is not collapsible"
                         (not (message-collapsible? `((role . "notice") (content . "   ")))))

            ;; default-collapse-message policy
            (test-assert "assistant with thoughts collapses by default"
                         (message-collapsed?
                           (default-collapse-message
                             `((role . "assistant") (thoughts . "hmm") (content . "c")))))
            (test-assert "assistant without thoughts stays expanded"
                         (not (message-collapsed?
                                (default-collapse-message
                                  `((role . "assistant") (thoughts . #f) (content . "c"))))))
            (test-assert "user messages never collapse by default"
                         (not (message-collapsed?
                                (default-collapse-message `((role . "user") (content . "hi"))))))
            (test-assert "explicit user collapse is preserved"
                         (message-collapsed?
                           (default-collapse-message
                             `((role . "user") (content . "hi") (collapsed? . #t)))))
            (test-assert "explicit user expansion is preserved"
                         (not (message-collapsed?
                                (default-collapse-message
                                  `((role . "assistant") (thoughts . "hmm") (content . "c")
                                    (collapsed? . #f))))))

            ;; Collapsed summary lines
            (let ((s (format-collapsed-summary-line "thinking" 12)))
              (test-assert "summary line carries the block label"
                           (string-contains s "thinking"))
              (test-assert "summary line mentions the toggle key"
                           (string-contains s "ctrl+e"))
              (test-assert "summary line mentions the hidden line count"
                           (string-contains s "12")))
            (test-equal "single hidden line reads singular"
                        "you (1 line) — ctrl+e to expand"
                        (format-collapsed-summary-line "you" 1))
            (test-equal "multiple hidden lines read plural"
                        "you (3 lines) — ctrl+e to expand"
                        (format-collapsed-summary-line "you" 3))

            ;; Thought previews

            ;; Thought previews
            (test-equal "preview keeps short thoughts intact"
                        "short thought"
                        (thoughts-preview "short thought"))
            (test-equal "preview truncates at 40 characters"
                        40
                        (string-length (thoughts-preview (make-string 90 #\a))))
            (test-equal "preview uses only the first line"
                        "first line"
                        (thoughts-preview "first line\nsecond line")))

;;;
;;; 18. Collapse-Aware Block Rendering (format-message-entry)
;;;
(test-group "tui-collapse-rendering"
            ;; Collapsed non-assistant message: exactly one content row
            (let* ((msg `((role . "user")
                          (content . "a longer user message that wraps across a couple of lines")))
                   (rows (format-message-entry (make-collapsed-message msg) 40))
                   (content-rows (filter (lambda (e) (not (string=? (car e) "spacer"))) rows)))
              (test-equal "collapsed message renders exactly one content row"
                          1
                          (length content-rows))
              (test-equal "collapsed row is a block-summary row"
                          "block-summary"
                          (car (car content-rows)))
              (test-equal "collapsed summary row carries the user theme role"
                          'user
                          (cadr (car content-rows)))
              (test-assert "collapsed summary line documents the expand key"
                           (string-contains (caddr (car content-rows)) "ctrl+e"))
              (test-assert "collapsed summary line carries the role label"
                           (string-contains (caddr (car content-rows)) "you")))

            ;; Expanded message renders the full flat block
            (let* ((msg `((role . "user") (content . "hello from the user")))
                   (rows (format-message-entry msg 40))
                   (label-row (find (lambda (e) (string=? (car e) "block-label")) rows)))
              (test-assert "expanded message renders a block-label row"
                           label-row)
              (test-assert "expanded message renders a block-body row"
                           (any (lambda (e) (string=? (car e) "block-body")) rows))
              (test-equal "label row carries the lowercase role label"
                          "you"
                          (cadr label-row))
              (test-equal "label row carries the user theme role"
                          'user
                          (caddr label-row))
              (test-equal "expanded message ends with a single spacer row"
                          "spacer"
                          (car (last rows))))

            ;; Collapsed assistant reasoning: one summary line, content block visible
            (let* ((msg `((role . "assistant")
                          (thoughts . "internal reasoning about the task")
                          (content . "final answer")))
                   (rows (format-message-entry (make-collapsed-message msg) 60))
                   (summaries (filter (lambda (e) (string=? (car e) "block-summary")) rows))
                   (bodies (filter (lambda (e) (string=? (car e) "block-body")) rows)))
              (test-equal "collapsed thoughts render one summary row"
                          1
                          (length summaries))
              (test-assert "summary row reports the thinking label"
                           (string-contains (caddr (car summaries)) "thinking"))
              (test-assert "summary row documents the expand key"
                           (string-contains (caddr (car summaries)) "ctrl+e"))
              (test-equal "assistant content body stays visible"
                          "final answer"
                          (caddr (find (lambda (e)
                                         (and (string=? (car e) "block-body")
                                              (eq? (cadr e) 'assistant)))
                                       bodies)))
              (test-assert "no thought body rows while collapsed"
                           (not (any (lambda (e)
                                       (and (string=? (car e) "block-body")
                                            (eq? (cadr e) 'thought)))
                                     rows))))

            ;; Expanded assistant reasoning: thought block plus content block
            (let* ((msg `((role . "assistant") (thoughts . "internal reasoning") (content . "answer")))
                   (rows (format-message-entry msg 60)))
              (test-assert "expanded thoughts render thought body rows"
                           (any (lambda (e)
                                  (and (string=? (car e) "block-body")
                                       (eq? (cadr e) 'thought)))
                                rows))
              (test-assert "expanded assistant renders content body rows"
                           (any (lambda (e)
                                  (and (string=? (car e) "block-body")
                                       (eq? (cadr e) 'assistant)))
                                rows))
              (test-assert "expanded reasoning renders no summary rows"
                           (not (any (lambda (e) (string=? (car e) "block-summary")) rows)))
              (test-equal "assistant message ends with exactly one spacer row"
                          1
                          (length (filter (lambda (e) (string=? (car e) "spacer")) rows))))

            ;; Collapsing shrinks the rendered row count
            (let* ((msg `((role . "user")
                          (content . "line one of a fairly long message that will wrap around the narrow column limit")))
                   (expanded-count (length (format-message-entry msg 40)))
                   (collapsed-count (length (format-message-entry (make-collapsed-message msg) 40))))
              (test-assert "collapsed renders fewer rows than expanded"
                           (< collapsed-count expanded-count)))

            ;; Non-collapsible message ignores the collapse flag
            (let ((rows (format-message-entry `((role . "user") (content . "") (collapsed? . #t)) 40)))
              (test-assert "empty message ignores the collapse flag"
                           (any (lambda (e) (string=? (car e) "block-label")) rows))))

;;;
;;; 19. Role Labels, Theme Mapping & Color Constants
;;;
(test-group "tui-role-labels-and-theme-mapping"
            ;; Role label text
            (test-equal "user role label" "you" (message-role-label "user"))
            (test-equal "assistant role label" "assistant" (message-role-label "assistant"))
            (test-equal "thought role label" "thinking" (message-role-label "thought"))
            (test-equal "shell-cmd role label" "shell" (message-role-label "shell-cmd"))
            (test-equal "shell-out role label" "shell output" (message-role-label "shell-out"))
            (test-equal "scheme-in role label" "scheme" (message-role-label "scheme-in"))
            (test-equal "scheme-out role label" "scheme output" (message-role-label "scheme-out"))
            (test-equal "tool-call role label" "tool" (message-role-label "tool-call"))
            (test-equal "tool role label" "tool" (message-role-label "tool"))
            (test-equal "tool-result role label" "tool result" (message-role-label "tool-result"))
            (test-equal "error role label" "error" (message-role-label "error"))
            (test-equal "notice role label" "notice" (message-role-label "notice"))
            (test-equal "unknown roles fall back to system"
                        "system"
                        (message-role-label "mystery"))

            ;; Theme role mapping
            (test-equal "user maps to the user theme role" 'user (message-role->theme-role "user"))
            (test-equal "assistant maps to the assistant theme role"
                        'assistant
                        (message-role->theme-role "assistant"))
            (test-equal "thought maps to the thought theme role" 'thought (message-role->theme-role "thought"))
            (test-equal "shell roles map to the shell theme role"
                        'shell
                        (message-role->theme-role "shell-out"))
            (test-equal "scheme roles map to the scheme theme role"
                        'scheme
                        (message-role->theme-role "scheme-in"))
            (test-equal "tool calls map to the tool-call theme role"
                        'tool-call
                        (message-role->theme-role "tool"))
            (test-equal "tool results map to the tool-result theme role"
                        'tool-result
                        (message-role->theme-role "tool-result"))
            (test-equal "notice maps to the notice theme role" 'notice (message-role->theme-role "notice"))
            (test-equal "unknown roles map to the system theme role"
                        'system
                        (message-role->theme-role "mystery"))

            ;; System message labels derive from content
            (test-equal "mcp listing content"
                        "mcp servers"
                        (system-message-label "Configured MCP Servers:\n- filesystem"))
            (test-equal "configuration content"
                        "configuration"
                        (system-message-label "badb Configuration:\nModel: x"))
            (test-equal "guardrail content"
                        "guardrails"
                        (system-message-label "Guardrail Policy Level: cautious"))
            (test-equal "help content"
                        "help"
                        (system-message-label "Help & Commands"))
            (test-equal "checkpoint content"
                        "journal"
                        (system-message-label "Created checkpoint 'abc' (desc)."))
            (test-equal "generic system content"
                        "system"
                        (system-message-label "something unmatched"))

            ;; Color symbol -> ncurses constant mapping
            (test-equal "cyan maps to COLOR_CYAN" 'COLOR_CYAN (color-symbol->ncurses-constant 'cyan))
            (test-equal "black maps to COLOR_BLACK" 'COLOR_BLACK (color-symbol->ncurses-constant 'black))
            (test-equal "white maps to COLOR_WHITE" 'COLOR_WHITE (color-symbol->ncurses-constant 'white))
            (test-equal "magenta maps to COLOR_MAGENTA"
                        'COLOR_MAGENTA
                        (color-symbol->ncurses-constant 'magenta))
            (test-equal "default maps to COLOR_WHITE"
                        'COLOR_WHITE
                        (color-symbol->ncurses-constant 'default))
            (test-equal "invalid colors map to COLOR_WHITE"
                        'COLOR_WHITE
                        (color-symbol->ncurses-constant 'sparkly)))

;;;
;;; 20. Interactive Menu Model (make-menu & friends)
;;;
(test-group "tui-menu-model"
            ;; Construction & accessors
            (let* ((items (list (cons (cons "Model" "Switch model") 'open-model)
                                (cons (cons "Endpoint" "Switch endpoint") 'open-endpoint)
                                (cons (cons "Theme" "Choose theme") 'open-theme)))
                   (m (make-menu "Configuration" items)))
              (test-assert "make-menu returns a menu" (menu? m))
              (test-equal "menu title is stored" "Configuration" (menu-title m))
              (test-equal "menu count is 3" 3 (menu-count m))
              (test-equal "default selected index is 0" 0 (menu-selected-index m))
              (test-equal "selected item is the first item" (car items) (menu-selected-item m))
              (test-equal "menu items are preserved" 3 (length (menu-items m))))

            ;; Item accessors: label, description, action data
            (let ((item (cons (cons "Theme" "Choose UI theme") (cons 'set-theme "nord"))))
              (test-equal "menu-item-label returns the label" "Theme" (menu-item-label item))
              (test-equal "menu-item-description returns the description"
                          "Choose UI theme"
                          (menu-item-description item))
              (test-equal "menu-item-action returns the action data"
                          '(set-theme . "nord")
                          (menu-item-action item)))

            ;; Bare-string items are normalized with an empty description
            (let ((m (make-menu "T" (list "plain"))))
              (test-equal "bare string item normalized to a label"
                          "plain"
                          (menu-item-label (menu-selected-item m)))
              (test-equal "bare string item has empty description"
                          ""
                          (menu-item-description (menu-selected-item m))))

            ;; #:selected-index keyword & clamping
            (let ((m (make-menu "T"
                                (list (cons (cons "a" "1") 'x)
                                      (cons (cons "b" "2") 'y)
                                      (cons (cons "c" "3") "z"))
                                #:selected-index 1)))
              (test-equal "selected index keyword is honored" 1 (menu-selected-index m))
              (test-equal "selected item follows the index"
                          "b"
                          (menu-item-label (menu-selected-item m))))
            (let ((m (make-menu "T" (list (cons (cons "a" "1") 'x)) #:selected-index 42)))
              (test-equal "selected index clamps to the last item" 0 (menu-selected-index m)))
            (let ((m (make-menu "T" '())))
              (test-equal "empty menu count is 0" 0 (menu-count m))
              (test-equal "empty menu selected index stays 0" 0 (menu-selected-index m))
              (test-assert "empty menu has no selected item" (not (menu-selected-item m))))

            ;; menu-move: advancing, retreating, and wrap-around
            (let* ((items (map (lambda (i) (cons (cons (format #f "i~a" i) "") i)) (iota 3)))
                   (m (make-menu "T" items)))
              (test-assert "menu-move returns a fresh menu" (menu? (menu-move m 1)))
              (test-equal "menu-move preserves the item list"
                          (menu-items m)
                          (menu-items (menu-move m 1)))
              (test-equal "move down advances the selection" 1 (menu-selected-index (menu-move m 1)))
              (test-equal "move up retreats the selection"
                          1
                          (menu-selected-index
                            (menu-move (make-menu "T" items #:selected-index 2) -1)))
              (test-equal "move down past the end wraps to the top"
                          0
                          (menu-selected-index (menu-move (menu-move (menu-move m 1) 1) 1)))
              (test-equal "move up at the top wraps to the bottom"
                          2
                          (menu-selected-index (menu-move m -1)))
              (test-equal "large deltas wrap modulo the count"
                          1
                          (menu-selected-index (menu-move m 7))))

            ;; menu-move on an empty menu is a no-op
            (let ((m (make-menu "T" '())))
              (test-equal "moving an empty menu changes nothing" m (menu-move m 1)))

            ;; menu-visible-slice: short menus return everything with offset 0
            (let ((m (make-menu "T" (list (cons (cons "a" "1") 'x)
                                          (cons (cons "b" "2") 'y)))))
              (call-with-values (lambda () (menu-visible-slice m 5))
                                (lambda (vis offset)
                                  (test-equal "short menu returns all items" 2 (length vis))
                                  (test-equal "short menu offset is 0" 0 offset))))

            ;; menu-visible-slice: long menus window around the selection
            (let* ((items (map (lambda (i) (cons (cons (format #f "item ~a" i) "") i)) (iota 20)))
                   (m (make-menu "Long" items)))
              ;; selection at the top: window anchored at the start
              (call-with-values (lambda () (menu-visible-slice m 5))
                                (lambda (vis offset)
                                  (test-equal "window caps at max-visible items" 5 (length vis))
                                  (test-equal "window anchored at the top initially" 0 offset)
                                  (test-equal "first visible item is the first item"
                                              "item 0"
                                              (menu-item-label (car vis)))))
              ;; selection near the bottom: window scrolls to keep it visible
              (let ((m9 (make-menu "Long" items #:selected-index 9)))
                (call-with-values (lambda () (menu-visible-slice m9 5))
                                  (lambda (vis offset)
                                    (test-equal "window scrolls to follow the selection" 5 offset)
                                    (test-equal "selected item stays visible at the window bottom"
                                                "item 9"
                                                (menu-item-label (car (reverse vis)))))))
              ;; selection at the very end: window clamps to the list end
              (let ((m19 (make-menu "Long" items #:selected-index 19)))
                (call-with-values (lambda () (menu-visible-slice m19 5))
                                  (lambda (vis offset)
                                    (test-equal "window ends at the last item" 15 offset)
                                    (test-equal "last item is visible"
                                                "item 19"
                                                (menu-item-label (car (reverse vis)))))))
              ;; cap larger than the menu returns everything
              (call-with-values (lambda () (menu-visible-slice m 50))
                                (lambda (vis offset)
                                  (test-equal "cap beyond count returns all items" 20 (length vis))
                                  (test-equal "offset is 0 when everything fits" 0 offset)))))

(test-group "tui-model-detection-decision"
            ;; A specific current model always skips detection
            (call-with-values
              (lambda () (detect-model-decision "gpt-4o-mini" #f #f))
              (lambda (new-model kind)
                (test-equal "specific model is kept" "gpt-4o-mini" new-model)
                (test-equal "specific model skips detection" 'skipped kind)))
            (call-with-values
              (lambda () (detect-model-decision "gpt-4o-mini" "qwen3-1.7b" #f))
              (lambda (new-model kind)
                (test-equal "specific model ignores a detected model" "gpt-4o-mini" new-model)
                (test-equal "specific model skips even on success" 'skipped kind)))
            (call-with-values
              (lambda () (detect-model-decision "gpt-4o-mini" #f "endpoint down"))
              (lambda (new-model kind)
                (test-equal "specific model never reports failure" 'skipped kind)))

            ;; Generic current model adopts the detected one
            (call-with-values
              (lambda () (detect-model-decision #f "qwen3-1.7b" #f))
              (lambda (new-model kind)
                (test-equal "generic #f model adopts the detected model" "qwen3-1.7b" new-model)
                (test-equal "adoption is reported" 'adopted kind)))
            (call-with-values
              (lambda () (detect-model-decision "" "qwen3-1.7b" #f))
              (lambda (new-model kind)
                (test-equal "empty model adopts the detected model" "qwen3-1.7b" new-model)
                (test-equal "empty model adoption is reported" 'adopted kind)))
            (call-with-values
              (lambda () (detect-model-decision "default" "qwen3-1.7b" #f))
              (lambda (new-model kind)
                (test-equal "'default' model adopts the detected model" "qwen3-1.7b" new-model)
                (test-equal "'default' model adoption is reported" 'adopted kind)))

            ;; Generic current model with a detection failure
            (call-with-values
              (lambda () (detect-model-decision "default" #f "connect failed"))
              (lambda (new-model kind)
                (test-equal "failed detection yields no model" #f new-model)
                (test-equal "failure is reported" 'failed kind)))

            ;; Generic current model, no error, nothing detected
            (call-with-values
              (lambda () (detect-model-decision #f #f #f))
              (lambda (new-model kind)
                (test-equal "no detected model yields #f" #f new-model)
                (test-equal "unavailable outcome is reported" 'unavailable kind))))

(test-group "tui-model-menu-items"
            (let* ((ids '("qwen3-1.7b" "llama-3.2-3b-instruct" "gpt-4o-mini"))
                   (items (build-model-menu-items ids "llama-3.2-3b-instruct")))
              (test-equal "one item per id plus the manual entry" 4 (length items))
              (test-equal "ids keep their order"
                          ids
                          (map menu-item-label (take items 3)))
              (test-equal "every id item carries a set-model action"
                          (map (lambda (id) (cons 'set-model id)) ids)
                          (map menu-item-action (take items 3)))
              (test-equal "active model is marked in its description"
                          "active"
                          (menu-item-description (cadr items)))
              (test-equal "other models describe availability"
                          "available"
                          (menu-item-description (car items)))
              (test-equal "trailing item is the manual entry"
                          "Set model..."
                          (menu-item-label (car (take-right items 1))))
              (test-equal "manual entry carries the prefill action"
                          'prefill-model
                          (menu-item-action (car (take-right items 1)))))

            ;; Active model absent from the list: nothing is marked active
            (let ((items (build-model-menu-items '("qwen3-1.7b" "gpt-4o-mini")
                                                 "claude-4-opus")))
              (test-assert "no item is marked active when the model is absent"
                           (not (member "active" (map menu-item-description items)))))

            ;; Generic active model marks nothing
            (let ((items (build-model-menu-items '("qwen3-1.7b") "default")))
              (test-equal "generic active model marks nothing"
                          '("available")
                          (map menu-item-description (take items 1))))

            ;; Empty id list: only the manual entry survives
            (let ((items (build-model-menu-items '() #f)))
              (test-equal "empty id list yields a single item" 1 (length items))
              (test-equal "empty id list leaves only the manual entry"
                          "Set model..."
                          (menu-item-label (car items))))

            ;; The items plug straight into the pure menu model
            (let ((m (make-menu "Model"
                                (build-model-menu-items '("qwen3-1.7b" "gpt-4o-mini")
                                                        "gpt-4o-mini"))))
              (test-equal "items build a valid menu" 3 (menu-count m))
              (test-equal "menu labels come from the ids"
                          "qwen3-1.7b"
                          (menu-item-label (menu-selected-item m)))))

(test-group "tui-parse-default-flag-arg"
            (call-with-values
              (lambda () (parse-default-flag-arg "claude-4-opus"))
              (lambda (persist? rest)
                (test-assert "plain arg does not persist" (not persist?))
                (test-equal "plain arg passes through" "claude-4-opus" rest)))
            (call-with-values
              (lambda () (parse-default-flag-arg "--default claude-4-opus"))
              (lambda (persist? rest)
                (test-assert "--default flag persists" persist?)
                (test-equal "--default flag strips the flag" "claude-4-opus" rest)))
            (call-with-values
              (lambda () (parse-default-flag-arg ""))
              (lambda (persist? rest)
                (test-assert "empty arg does not persist" (not persist?))
                (test-equal "empty arg stays empty" "" rest))))

(test-group "tui-default-model-menu-items"
            (let* ((ids '("qwen3-1.7b" "llama-3.2-3b-instruct"))
                   (items (build-default-model-menu-items ids "llama-3.2-3b-instruct")))
              (test-equal "one item per id" 2 (length items))
              (test-equal "every item carries a set-default-model action"
                          (map (lambda (id) (cons 'set-default-model id)) ids)
                          (map menu-item-action items))
              (test-equal "current default is marked"
                          "current default"
                          (menu-item-description (cadr items)))
              (test-equal "other models offer to become the default"
                          "set as default"
                          (menu-item-description (car items))))
            (let ((items (build-default-model-menu-items '() "qwen3-1.7b")))
              (test-equal "empty id list yields no items" 0 (length items))))

(test-group "tui-default-provider-menu-items"
            (let* ((sexp
                     '(badb-config
                       (model (name "default-model") (endpoint "http://127.0.0.1:1234/v1"))
                       (options
                        (providers
                         (lmstudio (endpoint "http://127.0.0.1:1234/v1")
                          (api-key "lm-studio")
                          (models ("meta-llama-3.1-8b-instruct")))))))
                   (cfg (parse-config-sexp sexp))
                   (items (default-provider-menu-items cfg)))
              (test-equal "one item per chat preset" 1 (length items))
              (test-equal "items carry set-default-provider actions"
                          '((set-default-provider . "lmstudio"))
                          (map menu-item-action items))
              (test-assert "preset matching the configured endpoint is marked"
                           (string-contains
                             (menu-item-description (car items))
                             "[current default]"))))

(test-group "tui-default-synth-menu-items"
            (let* ((sexp
                     '(badb-config
                       (model (name "default-model") (endpoint "http://localhost:8000"))
                       (options
                        (agents
                         (synthesis (model "qwen3.6-35b-a3b")))
                        (providers
                         (lmstudio (endpoint "http://127.0.0.1:1234/v1")
                          (api-key "lm-studio")
                          (models ("meta-llama-3.1-8b-instruct")))))))
                   (cfg (parse-config-sexp sexp))
                   (model-items (default-synth-model-menu-items cfg))
                   (provider-items (default-synth-provider-menu-items cfg)))
              (test-assert "synth model items exist"
                           (pair? model-items))
              (test-assert "every synth model item carries set-default-synth-model"
                           (every (lambda (item)
                                    (and (pair? (menu-item-action item))
                                         (eq? (car (menu-item-action item))
                                              'set-default-synth-model)))
                                  model-items))
              (test-assert "configured synthesis model is marked as current default"
                           (find (lambda (item)
                                   (string-contains (menu-item-description item)
                                                    "[current default]"))
                                 model-items))
              (test-assert "provider items carry set-default-synth-provider actions"
                           (every (lambda (item)
                                    (and (pair? (menu-item-action item))
                                         (eq? (car (menu-item-action item))
                                              'set-default-synth-provider)))
                                  provider-items))
              (test-assert "inherit entry is present"
                           (find (lambda (item)
                                   (string-contains (menu-item-label item)
                                                    "Inherit chat provider"))
                                 provider-items))))

;;;
;;; Agent Steering: Pure Keyboard & Presentation Helpers
;;;
(test-group "tui-agent-steering"
            ;; steering-key-handle: printable characters append
            (call-with-values
              (lambda ()
                (steering-key-handle "go nor" #\t))
              (lambda (new-buffer action)
                (test-equal "printable character appends" "go nort" new-buffer)
                (test-equal "append action reported" 'append action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "" #\a))
              (lambda (new-buffer action)
                (test-equal "append works on empty buffer" "a" new-buffer)
                (test-equal "append action reported" 'append action)))
            ;; Integer codes in the printable range also append
            (call-with-values
              (lambda ()
                (steering-key-handle "x" 98))
              (lambda (new-buffer action)
                (test-equal "integer printable code appends" "xb" new-buffer)
                (test-equal "append action reported" 'append action)))
            ;; Backspace / Ctrl+H / DEL delete the last character
            (call-with-values
              (lambda ()
                (steering-key-handle "abc" 127))
              (lambda (new-buffer action)
                (test-equal "DEL deletes the last character" "ab" new-buffer)
                (test-equal "backspace action reported" 'backspace action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "abc" 8))
              (lambda (new-buffer action)
                (test-equal "Ctrl+H deletes the last character" "ab" new-buffer)
                (test-equal "backspace action reported" 'backspace action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "" 127))
              (lambda (new-buffer action)
                (test-equal "backspace on empty buffer is a no-op" "" new-buffer)
                (test-equal "empty backspace reports none" 'none action)))
            ;; Enter queues non-blank buffers and clears them
            (call-with-values
              (lambda ()
                (steering-key-handle "go north" #\newline))
              (lambda (new-buffer action)
                (test-equal "enter clears the buffer" "" new-buffer)
                (test-equal "enter on non-empty buffer queues" 'queue action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "go north" 10))
              (lambda (new-buffer action)
                (test-equal "integer newline code queues" 'queue action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "ok" 13))
              (lambda (new-buffer action)
                (test-equal "carriage return code queues" 'queue action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "   " #\newline))
              (lambda (new-buffer action)
                (test-equal "blank buffer survives a blank submit" "   " new-buffer)
                (test-equal "enter on blank buffer reports none" 'none action)))
            ;; Ctrl+I (Tab) requests an interrupt and discards the buffer
            (call-with-values
              (lambda ()
                (steering-key-handle "partial" 9))
              (lambda (new-buffer action)
                (test-equal "ctrl+i discards the pending buffer" "" new-buffer)
                (test-equal "ctrl+i reports interrupt" 'interrupt action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "" #\tab))
              (lambda (new-buffer action)
                (test-equal "tab character also reports interrupt" 'interrupt action)))
            ;; Escape clears the buffer
            (call-with-values
              (lambda ()
                (steering-key-handle "abc" 27))
              (lambda (new-buffer action)
                (test-equal "escape clears the buffer" "" new-buffer)
                (test-equal "escape reports clear" 'clear action)))
            ;; Other control chars and curses key codes are ignored
            (call-with-values
              (lambda ()
                (steering-key-handle "abc" 3))
              (lambda (new-buffer action)
                (test-equal "unmapped control char leaves the buffer" "abc" new-buffer)
                (test-equal "unmapped control char reports none" 'none action)))
            (call-with-values
              (lambda ()
                (steering-key-handle "abc" 259))
              (lambda (new-buffer action)
                (test-equal "curses key code leaves the buffer" "abc" new-buffer)
                (test-equal "curses key code reports none" 'none action)))
            ;; steering-pending-line: nothing pending yields #f
            (test-equal "no buffer and no queue yields #f" #f (steering-pending-line "" 0))
            ;; In-progress buffer display
            (test-equal
              "buffer alone renders the steering line"
              "steering: slow down"
              (steering-pending-line "slow down" 0))
            ;; Queued-but-unconsumed count display
            (test-equal
              "queue count alone renders the queued line"
              "steering: 2 queued"
              (steering-pending-line "" 2))
            ;; Buffer plus queued entries
            (test-equal "buffer and queue render combined"
                        "steering: hi (+1 queued)"
                        (steering-pending-line "hi" 1))
            ;; Interrupt pill takes precedence
            (test-equal "interrupt request renders the pill"
                        "steering: interrupt requested"
                        (steering-pending-line "" 0 #t))
            (test-equal
              "interrupt request beats a typed buffer"
              "steering: interrupt requested"
              (steering-pending-line "typing" 1 #t))
            ;; agent-run-active?: status text classification
            (test-assert "REACT status marks an active run"
                         (agent-run-active? "REACT [3/15]"))
            (test-assert "TOOL status marks an active run"
                         (agent-run-active? "TOOL: read_file..."))
            (test-assert "READY is not an active run" (not (agent-run-active? "READY")))
            (test-assert "STREAMING is not an agent run"
                         (not (agent-run-active? "STREAMING...")))
            (test-assert
              "non-string status is not an active run"
              (not (agent-run-active? #f)))
            ;; Steering keymap hint shown while the agent runs
            (test-assert
              "steering keymap documents the steer key"
              (string-contains (format-keymap-line 'steering) "enter:steer"))
            (test-assert
              "steering keymap documents the stop key"
              (string-contains (format-keymap-line 'steering) "esc:stop"))
            (test-assert
              "steering keymap documents the abort key"
              (string-contains (format-keymap-line 'steering) "^c:abort"))
            ;; /steer and /interrupt are registered in the slash command palette
            (test-assert "slash commands list contains steer"
                         (assoc "steer" %slash-commands))
            (test-assert
              "slash commands list contains interrupt"
              (assoc "interrupt" %slash-commands)))

;;;
;;; Key normalization (key->code)
;;;
(test-group "tui-key-normalization"
            ;; guile-ncurses getch returns chars for ordinary/control keys and
            ;; integers for function-key constants; dispatch must normalize.
            (test-equal "escape char becomes 27" 27 (key->code #\esc))
            (test-equal "ctrl-e char becomes 5" 5 (key->code #\x05))
            (test-equal "ctrl-p char becomes 16" 16 (key->code #\x10))
            (test-equal "letter char becomes codepoint" 97 (key->code #\a))
            (test-equal "newline char becomes 10" 10 (key->code #\newline))
            (test-equal "return char becomes 13" 13 (key->code #\return))
            (test-equal "tab char becomes 9" 9 (key->code #\tab))
            (test-equal "delete char becomes 127" 127 (key->code #\del))
            (test-equal "integer key constants pass through" 259 (key->code 259))
            (test-equal "KEY_ENTER integer passes through" 343 (key->code 343))
            (test-eq "small integers pass through unchanged" 13 (key->code 13))
            (test-assert "#f stays #f (non-blocking read miss)" (not (key->code #f)))
            (test-assert "chars and their codes are NOT eqv? in Guile"
                         (not (eqv? #\esc 27))))

;;;
;;; Modified key resolution (resolve-modified-key)
;;;
(test-group "tui-resolve-modified-key"
            ;; Ctrl+Up/Ctrl+Down codes are terminfo-assigned; the resolver probes
            ;; first, binds a fallback, and never returns a code a keypress yields
            ;; when resolution fails.
            (test-equal "terminfo-assigned code wins without binding"
                        575
                        (resolve-modified-key "[1;5A"
                                              (lambda (s) (and (string=? s "[1;5A") 575))
                                              (lambda _ (error "must not bind"))
                                              362))
            (test-equal "unbound sequence binds the fallback code"
                        362
                        (resolve-modified-key "[1;5A"
                                              (lambda _ #f)
                                              (lambda (s code) (and (string=? s "[1;5A")
                                                                    (= code 362)
                                                                    #t))
                                              362))
            (test-equal "binding failure resolves to 0"
                        0
                        (resolve-modified-key "[1;5A" (lambda _ #f) (lambda _ #f) 362)))

(test-group "tui-conversation-transcript"
            (let*
                ((msgs
                   '(((role . "user") (content . "hello"))
                     ((role . "assistant") (thoughts . "hmm") (content . "hi there"))
                     ((role . "error") (content . "boom"))))
                 (txt (format-conversation-transcript msgs)))
              (test-assert "transcript has header"
                           (string-prefix? ";; badb conversation transcript" txt))
              (test-assert "user block present" (string-contains txt "=== USER ==="))
              (test-assert "assistant block present"
                           (string-contains txt "=== ASSISTANT ==="))
              (test-assert "thinking section present" (string-contains txt "[thinking]"))
              (test-assert "thinking content recorded" (string-contains txt "hmm"))
              (test-assert "content recorded" (string-contains txt "hi there"))
              (test-assert "error block present" (string-contains txt "=== ERROR ==="))
              (test-assert "error content recorded" (string-contains txt "boom")))
            (test-assert
              "empty transcript is just the header"
              (string=? ";; badb conversation transcript\n"
                        (format-conversation-transcript '())))
            (test-assert "non-string content is stringified"
                         (string-contains
                           (format-conversation-transcript '(((role . "system") (content . 42))))
                           "42"))
            (test-assert "symbol roles become string headers"
                         (string-contains
                           (format-conversation-transcript '(((role . user) (content . "x"))))
                           "=== USER ==="))
            (test-assert "slash commands list omits top-level dump" (not (assoc "dump" %slash-commands)))
            (test-assert "slash commands list contains debug" (assoc "debug" %slash-commands))
            (test-assert "slash commands list contains exit" (assoc "exit" %slash-commands)))

(test-group "tui-conversation-markdown-export"
            (let*
                ((msgs
                   '(((role . "user") (content . "hello"))
                     ((role . "assistant") (thoughts . "hmm") (content . "hi there"))))
                 (md (format-conversation-markdown msgs)))
              (test-assert "markdown has title header"
                           (string-prefix? "# badb conversation" md))
              (test-assert "markdown has exported stamp" (string-contains md "**Exported:**"))
              (test-assert "markdown has message count"
                           (string-contains md "**Messages:** 2"))
              (test-assert "user heading present" (string-contains md "## User"))
              (test-assert "assistant heading present" (string-contains md "## Assistant"))
              (test-assert "thinking blockquoted" (string-contains md "> hmm"))
              (test-assert "content recorded" (string-contains md "hi there"))
              (test-assert "tool-call heading titlecased"
                           (string-contains
                             (format-conversation-markdown '(((role . "tool-call") (content . "read_file"))))
                             "## Tool Call"))
              (test-assert "symbol role becomes heading"
                           (string-contains
                             (format-conversation-markdown '(((role . user) (content . "x"))))
                             "## User"))
              (test-assert "empty markdown is just the header"
                           (and
                             (string-prefix?
                               "# badb conversation\n\n- **Exported:** "
                               (format-conversation-markdown '()))
                             (string-contains (format-conversation-markdown '()) "- **Messages:** 0\n\n"))))
            (let*
                ((tmp
                   (string-append
                     (mkdtemp "/tmp/badb-export-test-XXXXXX")
                     (number->string (getpid))))
                 (path (string-append tmp "/conversation.md"))
                 (here (getcwd)))
              (dynamic-wind
                (lambda ()
                  (system* "rm" "-rf" tmp)
                  (mkdir tmp))
                (lambda ()
                  (let
                      ((res
                         (export-conversation-markdown! '(((role . "user") (content . "hello"))) path)))
                    (test-assert "export to explicit path returns ok" (eq? (car res) 'ok))
                    (test-assert "export echoes target path" (string=? (cdr res) path))
                    (test-assert "export file exists" (file-exists? path))
                    (test-assert "export file is pretty markdown"
                                 (string-prefix? "# badb conversation"
                                                 (call-with-input-file path get-string-all))))
                  (test-assert
                    "export to a directory fails gracefully"
                    (eq?
                      (car (export-conversation-markdown! '(((role . "user") (content . "x"))) tmp))
                      'err))
                  (chdir tmp)
                  (let
                      ((res (export-conversation-markdown! '(((role . "user") (content . "hello"))))))
                    (test-assert
                      "default export lands in the startup directory"
                      (and (eq? (car res) 'ok)
                           (string-prefix? (string-append tmp "/") (cdr res))
                           (file-exists? (cdr res)))))
                  (let*
                      ((st (make-tui-state)) (out (string-append tmp "/dispatched.md")))
                    (tui-add-msg! st "user" "hello")
                    (tui-handle-command! st (cons "export" out) '())
                    (test-assert "/export reports the dump path"
                                 (string-contains (assoc-ref (last (tui-messages st)) 'content) "dumped to"))
                    (test-assert "/export wrote the file" (file-exists? out))))
                (lambda ()
                  (chdir here)
                  (system* "rm" "-rf" tmp)))))

;;;
;;; Wrapped input layout (input-wrapped-rows)
;;;
(test-group "tui-wrapped-input"
            (call-with-values
              (lambda () (input-wrapped-rows "hello world" 11 5 4))
              (lambda (lines row col)
                (test-equal "wraps to two lines" '("hello" "world") lines)
                (test-equal "cursor row at end" 1 row)
                (test-equal "cursor col at end" 5 col)))
            (call-with-values
              (lambda () (input-wrapped-rows "hello world" 5 5 4))
              (lambda (lines row col)
                (test-equal "same layout" '("hello" "world") lines)
                (test-equal "cursor on first line" 0 row)
                (test-equal "cursor col on first line" 5 col)))
            (call-with-values
              (lambda () (input-wrapped-rows "" 0 20 4))
              (lambda (lines row col)
                (test-equal "empty buffer is one empty line" '("") lines)
                (test-equal "empty buffer cursor row 0" 0 row)
                (test-equal "empty buffer cursor col 0" 0 col)))
            (call-with-values
              (lambda () (input-wrapped-rows (make-string 95 #\a) 95 10 3))
              (lambda (lines row col)
                (test-equal "long input scrolled to last rows" 3 (length lines))
                (test-equal "scrolled window shows the tail"
                            "aaaaa" (list-ref lines 2))
                (test-equal "cursor row within window" 2 row)
                (test-equal "cursor col at tail end" 5 col)))
            (call-with-values
              (lambda () (input-wrapped-rows (make-string 95 #\a) 0 10 3))
              (lambda (lines row col)
                (test-equal "cursor at start keeps the first rows"
                            "aaaaaaaaaa" (car lines))
                (test-equal "cursor row stays visible" 0 row)
                (test-equal "cursor col at start" 0 col))))

;;;
;;; Formatted-Row Cache (incremental rendering)
;;;
(test-group "tui-row-cache"
            (let* ((c (make-row-cache))
                   (m1 '((role . "user") (content . "hello world")))
                   (m2 '((role . "assistant") (thoughts . "hmm") (content . "hi")))
                   (rows1 (row-cache-rows c m1 40))
                   (rows1-again (row-cache-rows c m1 40)))
              (test-assert "cache object predicate" (row-cache? c))
              (test-assert "identical object returns identical (eq?) rows"
                           (eq? rows1 rows1-again))
              (test-assert "rows equal a fresh format"
                           (equal? rows1 (format-message-entry m1 40)))
              (let ((rows2 (row-cache-rows c m2 40)))
                (test-assert "different message formats separately"
                             (not (eq? rows1 rows2)))
                ;; streaming update: a REPLACED object must miss the cache
                (let* ((m2-toggled (message-toggle-collapsed m2))
                       (rows-toggled (row-cache-rows c m2-toggled 40)))
                  (test-assert "collapse toggle (new object) misses the cache"
                               (not (eq? rows2 rows-toggled)))
                  (test-assert "toggled rows reflect the collapsed state"
                               (message-collapsed? m2-toggled)))
                ;; width change invalidates wholesale
                (let ((rows-wide (row-cache-rows c m1 80)))
                  (test-assert "width change forces re-format"
                               (not (eq? rows1 rows-wide)))
                  (test-equal "re-formatted wide rows match a fresh wide format"
                              (format-message-entry m1 80) rows-wide))
                ;; pruning evicts messages that left the transcript
                (let ((rows3 (row-cache-rows c m2 40)))
                  (row-cache-prune! c (list m1))
                  (let ((rows3-after (row-cache-rows c m2 40)))
                    (test-assert "pruned message is re-formatted on next access"
                                 (not (eq? rows3 rows3-after)))
                    (test-assert "kept message still cached"
                                 (eq? (row-cache-rows c m1 40)
                                      (row-cache-rows c m1 40))))
                  (let ((before-prune (row-cache-rows c m1 40)))
                    (row-cache-prune! c '())
                    (test-assert "prune with empty transcript evicts everything"
                                 (not (eq? before-prune (row-cache-rows c m1 40)))))))))

;;;
;;; Geis Slash Command & Dynamic Synthesis Prompt
;;;
(test-group "tui-geis-slash-command"
            (test-assert "slash commands list contains geis"
                         (assoc "geis" %slash-commands))
            (test-assert "matching-slash-commands finds geis"
                         (member "geis" (map car (matching-slash-commands "/geis"))))
            (test-assert "build-geis-add-prompt embeds description and contract-first instructions"
                         (let ((prompt (build-geis-add-prompt "retrieval for the numpy docs")))
                           (and (string-contains prompt "retrieval for the numpy docs")
                                (string-contains prompt "spec.lock")
                                (string-contains prompt "spec.synthesize")
                                (string-contains prompt "contract-gated dynamic synthesis workflow")
                                (string-contains prompt "SRFI-64"))))
            (test-assert "spec.synthesize is registered in spec tools"
                         (let ((reg (make-registry)))
                           (register-spec-tools! reg)
                           (and (registry-lookup reg "spec.lock")
                                (registry-lookup reg "spec.verify")
                                (registry-lookup reg "spec.status")
                                (registry-lookup reg "spec.synthesize"))))
            (test-equal "parse-command parses /geis model"
                        '("geis" . "model")
                        (parse-command "/geis model"))
            (test-equal "parse-command parses /geis model with model name"
                        '("geis" . "model qwen-2.5")
                        (parse-command "/geis model qwen-2.5"))
            (test-equal "classify-input classifies /geis model command"
                        '(slash "geis" "model qwen-2.5")
                        (classify-input "/geis model qwen-2.5")))

(test-group "exec-shell-tool-impl bounded output"
            (let
                ((plain (exec-shell-tool-impl "seq 1 5000"))
                 (unixy (exec-shell-tool-impl "seq 1 5000 | grep 4")))
              (test-assert "long output truncates"
                           (string-contains plain "[Output truncated"))
              (test-assert
                "plain truncation carries no unix tip"
                (not (string-contains plain "Tip: raw bash")))
              (test-assert
                "unix truncation carries the redirection tip"
                (string-contains unixy "Tip: raw bash"))
              (test-assert "tip points at file_search" (string-contains unixy "file_search"))
              (test-assert "short output passes through"
                           (string-contains (exec-shell-tool-impl "echo ok") "[exit 0]"))))

(test-group "tui-enter-burst"
            (test-equal "enter with no pending input submits"
                        #f
                        (collect-enter-burst 10
                                             (lambda ()
                                               #f)
                                             (lambda ()
                                               '(97))))
            (test-equal
              "enter with pending non-payload key (empty burst) submits"
              #f
              (collect-enter-burst 1115121
                                   (lambda ()
                                     #t)
                                   (lambda ()
                                     '())))
            (test-equal
              "enter with pending payload codepoints collects multiline burst"
              '(10 104 105)
              (collect-enter-burst 10
                                   (lambda ()
                                     #t)
                                   (lambda ()
                                     '(104 105)))))

(let
    ((nc-mod (false-if-exception (resolve-module '(notcurses compat curses)))))
  (when nc-mod
    (let*
        ((structs-mod (resolve-module '(notcurses structs)))
         (consts-mod (resolve-module '(notcurses constants)))
         (make-ncinput (module-ref structs-mod 'make-ncinput))
         (ncinput-copy! (module-ref structs-mod 'ncinput-copy!))
         (ncinput-set-evtype! (module-ref structs-mod 'ncinput-set-evtype!))
         (ncinput (module-ref nc-mod '%ncinput))
         (nctype-release (module-ref consts-mod 'NCTYPE_RELEASE))
         (nckey-invalid (module-ref consts-mod 'NCKEY_INVALID))
         (pre-base nckey-invalid)
         (key-enter (module-ref nc-mod 'KEY_ENTER))
         (key-up (module-ref nc-mod 'KEY_UP))
         (input-pending? (module-ref nc-mod 'input-pending?))
         (drain-burst! (module-ref nc-mod 'drain-input-burst!))
         (pushback-count (module-ref nc-mod 'pushback-count))
         (drain-mouse! (module-ref nc-mod 'drain-mouse-events))
         (push-evt!
           (lambda (id evtype)
             (let ((copy (make-ncinput)))
               (ncinput-set-evtype! copy evtype)
               (module-set! nc-mod
                            '%pushback
                            (append (module-ref nc-mod '%pushback) (list (cons id copy)))))))
         (saved-pushback (module-ref nc-mod '%pushback))
         (saved-mouse (module-ref nc-mod '%mouse-queue))
         (saved-ncinput (make-ncinput)))
      (ncinput-copy! saved-ncinput ncinput)
      (dynamic-wind
        (lambda ()
          #f)
        (lambda ()
          (test-group "nc-input-pending-and-burst"
                      (module-set! nc-mod '%pushback '())
                      (module-set! nc-mod '%mouse-queue '())
                      (push-evt! key-enter nctype-release)
                      (test-assert
                        "trailing kitty release is not pending input"
                        (not (input-pending?)))
                      (test-equal "release noise is drained from pushback" 0 (pushback-count))
                      (push-evt! (+ pre-base 99) 1)
                      (push-evt! nckey-invalid 1)
                      (test-assert
                        "undelivered preterunicode and invalid sentinels are not pending"
                        (not (input-pending?)))
                      (test-equal "undelivered preterunicode noise is drained" 0 (pushback-count))
                      (push-evt! (+ pre-base 201) 1)
                      (test-assert
                        "mouse press is queued rather than treated as pending key"
                        (not (input-pending?)))
                      (test-equal "mouse press queued during peek" '((1 0 0)) (drain-mouse!))
                      (push-evt! key-enter nctype-release)
                      (push-evt! 97 1)
                      (test-assert "payload after release still reports pending" (input-pending?))
                      (test-equal
                        "drain-input-burst! collects payload after release"
                        '(97)
                        (drain-burst!))
                      (test-equal "pushback empty after payload burst" 0 (pushback-count))
                      (push-evt! key-up 1)
                      (push-evt! 97 1)
                      (test-assert "deliverable non-payload key reports pending" (input-pending?))
                      (test-equal
                        "drain-input-burst! returns empty on non-payload key"
                        '()
                        (drain-burst!))
                      (test-equal
                        "non-payload key and trailing input keep FIFO pushback order"
                        (list key-up 97)
                        (map car (module-ref nc-mod '%pushback))))
          (test-group "nc-shift-enter"
                      (let
                          ((set-mods! (module-ref structs-mod 'ncinput-set-modifiers!))
                           (mod-shift (module-ref consts-mod 'NCKEY_MOD_SHIFT)))
                        (set-mods! ncinput 0)
                        (test-assert "nc-shift-held? is #f when modifiers = 0" (not (nc-shift-held?)))
                        (set-mods! ncinput mod-shift)
                        (test-assert
                          "nc-shift-held? is #t when NCKEY_MOD_SHIFT is set"
                          (nc-shift-held?)))
                      (test-equal "format-key-spec formats shift-enter"
                                  "Shift+Enter"
                                  ((@(geasa surfaces-tui editor) format-key-spec) 'shift-enter))
                      (test-equal
                        "default keymap binds shift-enter to insert-newline"
                        'insert-newline
                        (keymap-lookup (make-default-keymap) 'shift-enter))))
        (lambda ()
          (module-set! nc-mod '%pushback saved-pushback)
          (module-set! nc-mod '%mouse-queue saved-mouse)
          (ncinput-copy! ncinput saved-ncinput))))))

(test-group "mid-run-steering-and-force-stop"
            ;; Mid-run safe slash command predicate
            (for-each
              (lambda (cmd)
                (test-assert
                  (format #f "mid-run safe command ~a accepted" cmd)
                  (mid-run-safe-command? cmd)))
              '("context" "/context"
                "usage"
                "/theme nord"
                "help"
                "?"
                "/subagents"
                "/stop"
                "/steer"
                "interrupt"))
            (for-each
              (lambda (cmd)
                (test-assert
                  (format #f "unsafe mid-run command ~s rejected" cmd)
                  (not (mid-run-safe-command? cmd))))
              '("clear" "/clear" "/compact" "/rollback" "/model" "/reset" "" "   " #f))
            ;; /steer urgency argument parsing
            (call-with-values
              (lambda ()
                (parse-steer-argument "--urgent switch to sqlite"))
              (lambda (urgent? text)
                (test-assert "--urgent sets urgent?" urgent?)
                (test-equal "--urgent strips prefix" "switch to sqlite" text)))
            (call-with-values
              (lambda ()
                (parse-steer-argument "! focus on tests"))
              (lambda (urgent? text)
                (test-assert "! sets urgent?" urgent?)
                (test-equal "! strips prefix" "focus on tests" text)))
            (call-with-values
              (lambda ()
                (parse-steer-argument "keep going"))
              (lambda (urgent? text)
                (test-assert "plain steer is not urgent" (not urgent?))
                (test-equal "plain steer preserves text" "keep going" text)))
            ;; dispatch-mid-run-input classification
            (test-equal "blank input yields noop" '(noop) (dispatch-mid-run-input "   "))
            (test-equal "safe slash /context dispatches"
                        '(safe-slash "context" "")
                        (dispatch-mid-run-input "/context"))
            (test-equal
              "safe slash /theme nord dispatches with arg"
              '(safe-slash "theme" "nord")
              (dispatch-mid-run-input "/theme nord"))
            (test-equal "safe slash /stop dispatches"
                        '(safe-slash "stop" "")
                        (dispatch-mid-run-input "/stop"))
            (test-equal
              "unsafe slash /clear is blocked mid-run"
              '(blocked-slash "clear" "")
              (dispatch-mid-run-input "/clear"))
            (test-equal "plain text dispatches as steer"
                        '(steer . "check edge cases")
                        (dispatch-mid-run-input "  check edge cases  "))
            ;; Mid-run slash autocomplete matching
            (test-assert
              "matching-mid-run-slash-commands /st includes stop and steer"
              (let
                  ((names (map car (matching-mid-run-slash-commands "/st"))))
                (and (member "stop" names) (member "steer" names))))
            (test-assert
              "matching-mid-run-slash-commands / returns full safe palette"
              (>= (length (matching-mid-run-slash-commands "/")) 7))
            ;; push-urgent-steering! front-loads steering-queue ahead of queued entries
            (let*
                ((q (make-steering-queue)) (killed? #f) (cb-msg #f))
              (steering-push! q "first queued")
              (steering-push! q "second queued")
              (test-assert
                "push-urgent-steering! returns #t on valid input"
                (push-urgent-steering! q
                                       "  urgent override  "
                                       #:kill-subprocess!
                                       (lambda ()
                                         (set! killed? #t))
                                       #:on-urgent
                                       (lambda (m)
                                         (set! cb-msg m))))
              (test-assert "urgent push invokes subprocess killer" killed?)
              (test-equal
                "urgent push passes trimmed message to callback"
                "urgent override"
                cb-msg)
              (test-equal
                "urgent entry drains first ahead of previously queued entries"
                '("urgent override" "first queued" "second queued")
                (steering-drain! q))
              (test-assert
                "push-urgent-steering! rejects blank text"
                (not (push-urgent-steering! q "   ")))
              (test-assert
                "push-urgent-steering! rejects non-queue"
                (not (push-urgent-steering! #f "hi"))))
            ;; force-stop-agent! cancels live thread, pushes 'interrupt, kills subprocess
            (let*
                ((q (make-steering-queue)) (sub-killed? #f)
                 (on-stop-called? #f)
                 (ready-m (make-mutex))
                 (ready-cv (make-condition-variable))
                 (started? #f)
                 (worker
                   (call-with-new-thread
                     (lambda ()
                       (with-mutex ready-m (set! started? #t) (signal-condition-variable ready-cv))
                       (let loop
                         ()
                         (usleep 50000)
                         (loop))))))
              (with-mutex ready-m
                          (while (not started?) (wait-condition-variable ready-cv ready-m)))
              (let
                  ((res
                     (force-stop-agent! worker
                                        #:steering-queue
                                        q
                                        #:kill-subprocess!
                                        (lambda ()
                                          (set! sub-killed? #t))
                                        #:on-stop
                                        (lambda ()
                                          (set! on-stop-called? #t)))))
                (join-thread worker (+ (current-time) 2))
                (test-assert "force-stop-agent! reports stopped?" (assoc-ref res 'stopped?))
                (test-assert
                  "force-stop-agent! reports thread-cancelled?"
                  (assoc-ref res 'thread-cancelled?))
                (test-assert "worker thread exited after cancel" (thread-exited? worker))
                (test-assert "kill-subprocess! callback ran" sub-killed?)
                (test-assert "on-stop callback ran" on-stop-called?)
                (test-assert "interrupt pushed onto steering queue" (steering-has-interrupt? q)))
              ;; Idempotent when thread is #f or already exited
              (let
                  ((res2 (force-stop-agent! #f #:kill-subprocess! #f)))
                (test-assert
                  "force-stop-agent! on #f returns stopped? #f"
                  (not (assoc-ref res2 'stopped?)))))
            ;; Redesigned steering bar layout
            (let
                ((idle-bar (steering-bar-layout "" 0 80 #:status-text "REACT [2/15]")))
              (test-equal "empty steering bar mode is steer"
                          'steer
                          (assoc-ref idle-bar 'mode))
              (test-assert
                "empty steering bar hides [STEER] header when nothing queued"
                (not (assoc-ref idle-bar 'show-header?)))
              (test-assert
                "empty steering bar shows placeholder"
                (assoc-ref idle-bar 'placeholder?))
              (test-equal "empty steering bar cursor at 0" 0 (assoc-ref idle-bar 'cursor-col))
              (test-assert
                "steering bar hint mentions enter:steer"
                (string-contains (assoc-ref idle-bar 'hint) "enter:steer"))
              (test-assert
                "steering bar hint mentions esc:stop"
                (string-contains (assoc-ref idle-bar 'hint) "esc:stop")))
            (let
                ((cmd-bar (steering-bar-layout "/con" 2 80 #:status-text "REACT [1/15]")))
              (test-equal "slash prefix sets mode to slash" 'slash (assoc-ref cmd-bar 'mode))
              (test-equal "slash mode badge is [CMD]" "[CMD]" (assoc-ref cmd-bar 'badge))
              (test-assert "slash mode shows header" (assoc-ref cmd-bar 'show-header?))
              (test-equal
                "slash mode cursor col matches length"
                4
                (assoc-ref cmd-bar 'cursor-col))
              (test-equal "queue summary formats count"
                          "+2 queued"
                          (assoc-ref cmd-bar 'queue-summary))
              (test-assert "slash hint mentions enter:run"
                           (string-contains (assoc-ref cmd-bar 'hint) "enter:run")))
            (let
                ((urg-bar (steering-bar-layout "now" 1 80 #:urgent-pending? #t))
                 (int-bar (steering-bar-layout "" 0 80 #:interrupt-requested? #t))
                 (narrow-bar (steering-bar-layout "abcdefghijklmnopqrstuvwxyz" 0 16)))
              (test-equal "urgent pending sets [URGENT] badge"
                          "[URGENT]"
                          (assoc-ref urg-bar 'badge))
              (test-equal "urgent badge role is warning"
                          'warning
                          (assoc-ref urg-bar 'badge-role))
              (test-equal "interrupt sets [INTERRUPT] badge"
                          "[INTERRUPT]"
                          (assoc-ref int-bar 'badge))
              (test-equal "interrupt badge role is error"
                          'error
                          (assoc-ref int-bar 'badge-role))
              (test-assert
                "narrow steering bar tail-clips without overflow"
                (<= (string-length (assoc-ref narrow-bar 'input-text)) 13)))
            ;; /subagents mid-run summary helper
            (let
                ((osc (format-osc-tab-title "REACT [3/15]" #:spinner-glyph "⠋" #:model "gpt-4o")))
              (test-assert "OSC tab title keeps spinner glyph" (string-contains osc "⠋ badb"))
              (test-assert
                "OSC tab title omits noisy REACT [n] status"
                (not (string-contains osc "REACT"))))
            (let ((reg (make-registry)))
              (test-assert
                "format-mid-run-subagents-summary returns string"
                (string? (format-mid-run-subagents-summary reg)))))

(test-group "integrated-ui"
            ;; WP1-WP5 re-exports available through (geasa surfaces-tui plugin)
            (for-each
              (lambda (sym-val)
                (test-assert
                  (format #f "integrated export ~a is bound" (car sym-val))
                  (cdr sym-val)))
              `((format-input-box-frame . ,(procedure? format-input-box-frame))
                (format-bottom-status-bar . ,(procedure? format-bottom-status-bar))
                (format-startup-banner-text . ,(procedure? format-startup-banner-text))
                (format-git-diff-view . ,(procedure? format-git-diff-view))
                (make-todo-list . ,(procedure? make-todo-list))
                (render-scheme-response-widget . ,(procedure? render-scheme-response-widget))
                (make-ui-server . ,(procedure? make-ui-server))
                (make-ui-client . ,(procedure? make-ui-client))
                (render-markdown . ,(procedure? render-markdown))
                (segment-input-line . ,(procedure? segment-input-line))
                (format-osc-tab-title . ,(procedure? format-osc-tab-title))
                (prompt-mode-on-char . ,(procedure? prompt-mode-on-char))
                (history-search-open . ,(procedure? history-search-open))
                (matching-at-candidates . ,(procedure? matching-at-candidates))
                (make-default-keymap . ,(procedure? make-default-keymap))
                (session-turns->transcript-messages .
                                                    ,(procedure? session-turns->transcript-messages))
                (menu-push . ,(procedure? menu-push))
                (make-theme-preview-menu . ,(procedure? make-theme-preview-menu))
                (provider-menu-items . ,(procedure? provider-menu-items))
                (synthesizer-config-menu-items . ,(procedure? synthesizer-config-menu-items))
                (session-resurrection-menu-items .
                                                 ,(procedure? session-resurrection-menu-items))
                (resolve-command-alias . ,(procedure? resolve-command-alias))
                (deduplicate-slash-commands . ,(procedure? deduplicate-slash-commands))
                (format-geis-bindings-graph . ,(procedure? format-geis-bindings-graph))
                (register-subagent-link! . ,(procedure? register-subagent-link!))
                (format-subagent-overview . ,(procedure? format-subagent-overview))
                (render-ncvisual-overlay! . ,(procedure? render-ncvisual-overlay!))
                (show-geis-bindings-uplot! . ,(procedure? show-geis-bindings-uplot!))
                (make-tui-semantic-summarizer . ,(procedure? make-tui-semantic-summarizer))
                (format-geis-help-text . ,(procedure? format-geis-help-text))
                (format-response-images-notice . ,(procedure? format-response-images-notice))
                (tui-theme-attr-constant . ,(procedure? tui-theme-attr-constant))
                (tui-theme-color->backend-value . ,(procedure? tui-theme-color->backend-value))))
            (test-assert
              "/geis help text mentions /geis bindings"
              (string-contains (format-geis-help-text) "/geis bindings"))
            (test-assert
              "render-ncvisual-overlay! returns #f when headless"
              (not (render-ncvisual-overlay! #f "/nonexistent.png" #f)))
            (test-assert
              "show-geis-bindings-uplot! returns #f when headless"
              (not (show-geis-bindings-uplot! #f #f #f)))
            (test-equal
              "tui-theme-color->backend-value parses hex color"
              #x112233
              (tui-theme-color->backend-value "#112233"
                                              (lambda (s)
                                                s)))
            ;; /todo controller helper round-trip
            (let ((tl0 (make-todo-list #:title "Tasks")))
              (call-with-values
                (lambda ()
                  (handle-todo-command! tl0 "add Verify WP6 integration"))
                (lambda (tl1 txt1)
                  (test-assert "/todo add includes new task text"
                               (string-contains txt1 "Verify WP6 integration"))
                  (call-with-values
                    (lambda ()
                      (handle-todo-command! tl1 "toggle 1"))
                    (lambda (tl2 txt2)
                      (test-assert "/todo toggle marks task done" (string-contains txt2 "[✓]"))
                      (call-with-values
                        (lambda ()
                          (handle-todo-command! tl2 "clear"))
                        (lambda (tl3 txt3)
                          (test-assert "/todo clear removes completed task"
                                       (not (string-contains txt3 "Verify WP6 integration"))))))))))
            ;; Response Scheme widget extraction & rendering
            (test-equal
              "plain response without widget returns #f"
              #f
              (format-response-widgets-notice "Just regular prose." 60))
            (let
                ((w-txt
                   (format-response-widgets-notice
                     "Here is status:\n```scheme-widget\n(pill \"PASS\" #:role 'success)\n```\n"
                     60)))
              (test-assert
                "fenced scheme-widget renders cleanly"
                (and (string? w-txt) (string-contains w-txt "PASS"))))
            ;; WP5 subagent overview integration via /subagents helper
            (let
                ((reg (make-registry)) (cid "wp6-spec-subagent-1"))
              (dynamic-wind
                (lambda ()
                  (register-subagent-link! cid
                                           (current-harness-id)
                                           #:kind
                                           'local
                                           #:status
                                           'running
                                           #:label
                                           "spec check"))
                (lambda ()
                  (let
                      ((summary (format-mid-run-subagents-summary reg)))
                    (test-assert
                      "subagents summary displays registered child id"
                      (string-contains summary cid))))
                (lambda ()
                  (unregister-subagent-link! cid))))
            ;; WP1 UI server/client subagent routing round-trip
            (let
                ((srv (make-ui-server)) (cli (make-ui-client #:id 'wp6-spec)))
              (ui-server-route-subagent-event! srv
                                               "sub-1"
                                               (current-harness-id)
                                               'tool-call
                                               '((tool . "read_file")))
              (pump-ui-pair! srv cli '())
              (test-assert
                "ui-client receives routed subagent event"
                (pair? (ui-client-subagent-events cli))))
            ;; WP4 command deduplication preserves canonical commands and drops aliases
            (let
                ((deduped (deduplicate-slash-commands %slash-commands)))
              (test-assert
                "deduplicated slash palette keeps context"
                (assoc "context" deduped))
              (test-assert
                "deduplicated slash palette drops ctx alias"
                (not (assoc "ctx" deduped)))
              (test-assert
                "deduplicated slash palette drops exit alias"
                (not (assoc "exit" deduped))))
            ;; WP1 + WP2 + WP3 integrated input box & live segmenter
            (let
                ((frame (format-input-box-frame '("(+ 1 2)") 60 #:style 'lines))
                 (segs (segment-input-line "(+ 1 2)" #:prompt-mode 'scheme)))
              (test-equal
                "lines input box height is 3 for 1 line"
                3
                (assoc-ref frame 'height))
              (test-equal
                "live segment-input-line preserves text verbatim"
                "(+ 1 2)"
                (string-concatenate (map car segs)))))

(test-group
  "Pluggable Overlay & TUI State Modularity"
  ;; Custom overlay protocol works without menus
  (let*
      ((rendered #f)
       (ov
         (make-overlay #:kind
                       'custom-picker
                       #:data
                       '("alpha" "beta")
                       #:render
                       (lambda (o _ctx _maxy _maxx _anchor)
                         (set! rendered (overlay-data o))
                         #t)
                       #:on-key
                       (lambda (_o ch _ctx)
                         (if (eqv? ch 27)
                           'close
                           'handled))
                       #:on-click
                       (lambda (_o target _ctx)
                         (eq? target 'pick)))))
    (test-assert "custom overlay? is #t" (overlay? ov))
    (test-equal "custom overlay kind" 'custom-picker (overlay-kind ov))
    (test-assert "custom overlay-render runs" ((overlay-render ov) ov '() 24 80 20))
    (test-equal "custom overlay-render captured data" '("alpha" "beta") rendered)
    (test-equal "custom overlay-on-key handles Esc"
                'close
                ((overlay-on-key ov) ov 27 '()))
    (test-assert
      "custom overlay-on-click handles target"
      ((overlay-on-click ov) ov 'pick '())))
  ;; Menu overlay adapter wraps <menu> and dispatches render/key/click
  (let*
      ((m
         (make-menu "Test Menu"
                    '((("First" . "Desc 1") . act-1) (("Second" . "Desc 2") . act-2))))
       (ov (make-menu-overlay m))
       (drawn-title #f)
       (clicks '())
       (selected #f)
       (draw-ctx
         `((draw-popup! .
                        ,(lambda (title _rows _sel _bw _sy _sx _ab _be)
                           (set! drawn-title title)))
           (register-click! .
                            ,(lambda (y target)
                               (set! clicks (cons (cons y target) clicks))))))
       (key-ctx
         `((key-up . 259) (key-down . 258)
           (key-left . 260)
           (key-enter . 343)
           (on-select! .
                       ,(lambda (item)
                          (set! selected (menu-item-action item))))
           (on-close! .
                      ,(lambda ()
                         #t)))))
    (test-assert "menu-overlay? is #t" (menu-overlay? ov))
    (test-assert "menu overlay renders via draw-ctx"
                 ((overlay-render ov) ov draw-ctx 24 80 20))
    (test-equal "menu overlay passes breadcrumb title" "Test Menu" drawn-title)
    (test-equal "menu overlay registers 2 click targets" 2 (length clicks))
    (test-equal
      "menu overlay key-down moves selection"
      'handled
      ((overlay-on-key ov) ov 258 key-ctx))
    (test-equal "menu selection moved to index 1"
                1
                (menu-selected-index (menu-overlay-menu ov)))
    (test-equal "menu overlay Enter selects item"
                'handled
                ((overlay-on-key ov) ov 10 key-ctx))
    (test-equal "menu overlay on-select! received act-2" 'act-2 selected)
    (test-equal "menu overlay Esc closes root menu"
                'close
                ((overlay-on-key ov) ov 27 key-ctx))
    (test-assert "menu overlay click selects item 0"
                 ((overlay-on-click ov) ov '(menu-item . 0) key-ctx))
    (test-equal "menu overlay click dispatched act-1" 'act-1 selected))
  ;; <tui-state> wraps active-menu via active-overlay
  (let
      ((st (make-tui-state)) (m (make-menu "Config" '((("A" . "B") . a)))))
    (test-assert "tui-state? is #t" (tui-state? st))
    (test-equal "initial active-menu is #f" #f (tui-active-menu st))
    (tui-set-active-menu! st m)
    (test-assert
      "tui-set-active-menu! sets menu-overlay"
      (menu-overlay? (tui-active-overlay st)))
    (test-equal "tui-active-menu unwraps <menu>"
                "Config"
                (menu-title (tui-active-menu st)))
    (tui-clear-overlay! st)
    (test-equal "tui-clear-overlay! clears active-menu" #f (tui-active-menu st)))
  (let
      ((st
         (make-tui-state #:nref
                         (lambda _
                           (lambda _
                             -1)))))
    (tui-handle-command! st '("geasa" . "") '())
    (test-assert "/geasa command opens modal overlay"
                 (modal-overlay? (tui-active-overlay st)))
    (tui-clear-overlay! st)))

(test-group "Menu Back Navigation"
            (let*
                ((root (make-menu "Root" '((("Item 1" . "Desc 1") . act-1))))
                 (sub (menu-push root "Child" '((("Sub 1" . "Sub desc") . sub-1))))
                 (ov (make-menu-overlay sub))
                 (selected #f)
                 (key-ctx
                   `((key-up . 259) (key-down . 258)
                     (key-left . 260)
                     (key-backspace . 263)
                     (key-enter . 343)
                     (on-select! .
                                 ,(lambda (item)
                                    (set! selected (menu-item-action item))))
                     (on-close! .
                                ,(lambda ()
                                   #t)))))
              (test-equal "root menu has no Back item" 1 (menu-count root))
              (test-equal "pushed submenu appends Back item" 2 (menu-count sub))
              (test-equal "last item of submenu is menu-back"
                          'menu-back
                          (menu-item-action (list-ref (menu-items sub) 1)))
              (test-equal
                "pushing existing menu does not duplicate Back item"
                2
                (menu-count (menu-push root sub)))
              ;; Move down to Back item (index 1) and press Enter
              ((overlay-on-key ov) ov 258 key-ctx)
              (test-equal "Enter on Back item returns handled"
                          'handled
                          ((overlay-on-key ov) ov 10 key-ctx))
              (test-equal
                "Enter on Back item pops back to root menu"
                "Root"
                (menu-title (menu-overlay-menu ov)))
              (test-equal "Enter on Back item does not invoke on-select!" #f selected)
              ;; Left, Backspace, and Esc all pop 1 level up from submenu
              (let ((ov-left (make-menu-overlay sub)))
                (test-equal "Left pops submenu"
                            'handled
                            ((overlay-on-key ov-left) ov-left 260 key-ctx))
                (test-equal "Left returns to root menu"
                            "Root"
                            (menu-title (menu-overlay-menu ov-left))))
              (let ((ov-bs (make-menu-overlay sub)))
                (test-equal "Backspace (127) pops submenu"
                            'handled
                            ((overlay-on-key ov-bs) ov-bs 127 key-ctx))
                (test-equal
                  "Backspace (127) returns to root menu"
                  "Root"
                  (menu-title (menu-overlay-menu ov-bs))))
              (let ((ov-esc (make-menu-overlay sub)))
                (test-equal "Esc pops submenu instead of closing"
                            'handled
                            ((overlay-on-key ov-esc) ov-esc 27 key-ctx))
                (test-equal "Esc returns to root menu"
                            "Root"
                            (menu-title (menu-overlay-menu ov-esc))))
              ;; Slash-command root menu with #:back-action 'back-to-slash
              (let*
                  ((slash-m (make-menu "Config" '((("A" . "B") . a)) #:back-action 'back-to-slash))
                   (ov-slash (make-menu-overlay slash-m))
                   (slash-act #f)
                   (s-ctx
                     `((key-up . 259) (key-down . 258)
                       (key-left . 260)
                       (key-backspace . 263)
                       (key-enter . 343)
                       (on-select! .
                                   ,(lambda (item)
                                      (set! slash-act (menu-item-action item))))
                       (on-close! .
                                  ,(lambda ()
                                     #t)))))
                (test-equal
                  "Backspace on slash-root menu returns close and triggers back-to-slash"
                  'close
                  ((overlay-on-key ov-slash) ov-slash 127 s-ctx))
                (test-equal "back-to-slash action delivered" 'back-to-slash slash-act))
              ;; Click on Back item on a fresh submenu overlay
              (let ((ov2 (make-menu-overlay sub)))
                (test-assert "click on Back item returns #t"
                             ((overlay-on-click ov2) ov2 '(menu-item . 1) key-ctx))
                (test-equal
                  "click on Back item pops back to root menu"
                  "Root"
                  (menu-title (menu-overlay-menu ov2))))))

(test-group
  "Standalone UI Server Daemon & Remote Client"
  (test-equal "parse-ui-listen-spec parses stdio"
              '((transport . stdio))
              (parse-ui-listen-spec "stdio"))
  (test-equal "parse-ui-listen-spec parses unix://"
              '((transport . unix) (socket-path . "/tmp/badb-ui.sock"))
              (parse-ui-listen-spec "unix:///tmp/badb-ui.sock"))
  (test-equal "parse-ui-listen-spec parses tcp://"
              '((transport . tcp) (host . "127.0.0.1") (port . 9100))
              (parse-ui-listen-spec "tcp://127.0.0.1:9100"))
  (test-equal
    "parse-ui-listen-spec rejects invalid spec"
    #f
    (parse-ui-listen-spec "http://localhost"))
  ;; TCP daemon + remote client round-trip (ephemeral port)
  (let*
      ((srv (make-ui-server #:initial-state '((status . "READY") (model . "test"))))
       (_ (wire-ui-server-handlers! srv))
       (daemon
         (make-ui-daemon #:server srv #:transport 'tcp #:host "127.0.0.1" #:port 0))
       (cli (make-ui-client #:id 'spec-tcp #:cols 90 #:rows 30))
       (got-frame? #f))
    (dynamic-wind
      (lambda ()
        (ui-daemon-start! daemon))
      (lambda ()
        (let
            ((conn
               (ui-client-connect-tcp! cli
                                       "127.0.0.1"
                                       (ui-daemon-port daemon)
                                       #:on-frame
                                       (lambda (_c f)
                                         (when (eq? (ui-message-type f) 'notify) (set! got-frame? #t))))))
          (dynamic-wind
            (lambda ()
              #t)
            (lambda ()
              (let wait-conn
                ((i 0))
                (when
                    (and (< i 40) (not (ui-client-connected? cli)))
                  (usleep 25000)
                  (wait-conn (+ i 1))))
              (ui-client-send-event cli 'submit '((text . "ping-over-tcp")))
              (ui-server-route-subagent-event! srv "sub-tcp" "root" 'tool-call "ok")
              (let wait
                ((i 0))
                (when
                    (and (< i 40) (or (not got-frame?) (null? (ui-client-subagent-events cli))))
                  (usleep 25000)
                  (wait (+ i 1))))
              (test-assert "remote TCP client connected" (ui-client-connected? cli))
              (test-assert "remote TCP client received notify" got-frame?)
              (test-assert
                "remote TCP client received subagent event"
                (pair? (ui-client-subagent-events cli))))
            (lambda ()
              (ui-remote-disconnect! conn)))))
      (lambda ()
        (ui-daemon-stop! daemon))))
  ;; Unix socket daemon + remote client round-trip
  (let*
      ((dir (mkdtemp "/tmp/badb-ui-spec-XXXXXX"))
       (sock-path (string-append dir "/ui.sock"))
       (srv (make-ui-server))
       (_ (wire-ui-server-handlers! srv))
       (daemon (make-ui-daemon #:server srv #:transport 'unix #:socket-path sock-path))
       (cli (make-ui-client #:id 'spec-unix #:cols 80 #:rows 24)))
    (dynamic-wind
      (lambda ()
        (ui-daemon-start! daemon))
      (lambda ()
        (let
            ((conn (ui-client-connect-unix! cli sock-path)))
          (dynamic-wind
            (lambda ()
              #t)
            (lambda ()
              (ui-client-send-event cli 'command '((command . "/help")))
              (let wait
                ((i 0))
                (when
                    (and (< i 40)
                         (or (not (ui-client-connected? cli)) (null? (ui-client-notifications cli))))
                  (usleep 25000)
                  (wait (+ i 1))))
              (test-assert "remote Unix client connected" (ui-client-connected? cli))
              (test-assert
                "remote Unix client received command notify"
                (pair? (ui-client-notifications cli))))
            (lambda ()
              (ui-remote-disconnect! conn)))))
      (lambda ()
        (ui-daemon-stop! daemon)
        (catch #t
          (lambda ()
            (rmdir dir))
          (lambda _
            #f))))))

;;;
;;; UX 1.4 (ui-bs3): OSC 52 Clipboard, Input Undo, Fold-All, Transcript Search & Jump-to-Bottom Pill
;;;
(test-group
  "ui-bs3-qol-polish"
  ;; 1. Pure-Scheme Base64 & OSC 52 clipboard
  (test-equal "base64-encode-string ASCII" "aGVsbG8=" (base64-encode-string "hello"))
  (test-equal "base64-encode-string empty" "" (base64-encode-string ""))
  (test-equal "osc52-copy-sequence format"
              "\x1b]52;c;aGVsbG8=\x07"
              (osc52-copy-sequence "hello"))
  (let ((captured #f))
    (test-assert "clipboard-copy! invokes write-osc!"
                 (clipboard-copy! "hello"
                                  #:write-osc! (lambda (s) (set! captured s))
                                  #:fallback? #f
                                  #:notify? #f))
    (test-equal "clipboard-copy! emitted OSC 52 sequence"
                "\x1b]52;c;aGVsbG8=\x07"
                captured))
  (let ((blocks (extract-fenced-code-blocks
                  "Intro\n```scheme\n(+ 1 2)\n```\nMid\n~~~bash\necho ok\n~~~\n")))
    (test-equal "extract-fenced-code-blocks extracts both blocks"
                '("(+ 1 2)" "echo ok")
                blocks))
  (let* ((hdr "╭─ scheme ──────────────────────────")
         (annotated (annotate-code-block-copy-pills
                      (list (cons hdr (list (list hdr 'dim #f #t))))))
         (new-plain (caar annotated)))
    (test-assert "annotate-code-block-copy-pills adds [copy] pill"
                 (and (string-contains new-plain "[copy]")
                      (= (string-length new-plain) (string-length hdr)))))

  ;; /copy command integration on <tui-state>
  (parameterize ((%clipboard-fallback-enabled? #f))
                (let ((st (make-tui-state)))
                  (tui-add-msg! st "assistant" "Here is code:\n```python\nprint(42)\n```\n")
                  (tui-handle-command! st (parse-command "/copy code") '())
                  (test-assert "/copy code updates status text"
                               (string-contains (tui-status-text st) "COPIED CODE"))))

  ;; 2. Input-buffer undo stack (bounded 20 entries) & kill helpers
  (let loop ((i 0) (stk (make-undo-stack)))
            (if (= i 25)
              (begin
                (test-equal "undo-stack capped at 20 entries" 20 (undo-stack-length stk))
                (call-with-values
                  (lambda () (undo-stack-pop stk))
                  (lambda (stk2 buf pos)
                    (test-equal "undo-stack-pop returns latest buffer" "buf-24" buf)
                    (test-equal "undo-stack-pop returns latest cursor" 6 pos)
                    (test-equal "undo-stack-pop decrements length" 19 (undo-stack-length stk2)))))
              (loop (+ i 1)
                    (undo-stack-push stk (format #f "buf-~a" i) i))))
  (let ((stk (undo-stack-push (undo-stack-push (make-undo-stack) "abc" 3) "abc" 3)))
    (test-equal "undo-stack-push skips consecutive duplicate" 1 (undo-stack-length stk)))
  (call-with-values
    (lambda () (kill-to-line-start "hello world" 6))
    (lambda (nb np)
      (test-equal "kill-to-line-start buffer" "world" nb)
      (test-equal "kill-to-line-start pos" 0 np)))
  (call-with-values
    (lambda () (kill-word-backward "hello world" 11))
    (lambda (nb np)
      (test-equal "kill-word-backward buffer" "hello " nb)
      (test-equal "kill-word-backward pos" 6 np)))
  (let ((km (make-default-keymap)))
    (test-equal "default keymap binds ctrl-z to undo" 'undo (keymap-lookup km 'ctrl-z))
    (test-equal "default keymap binds ctrl-f to transcript-search"
                'transcript-search
                (keymap-lookup km 'ctrl-f)))

  ;; 3. Fold/unfold-all tool & thinking cards
  (let* ((u-msg '((role . "user") (content . "hi")))
         (t-msg '((role . "tool") (content . "tool output")))
         (th-msg '((role . "thought") (content . "thinking...")))
         (msgs (list u-msg t-msg th-msg)))
    (test-assert "user message is not foldable card" (not (foldable-card-message? u-msg)))
    (test-assert "tool message is foldable card" (foldable-card-message? t-msg))
    (test-assert "thought message is foldable card" (foldable-card-message? th-msg))
    (call-with-values
      (lambda () (transcript-fold-all! msgs 'toggle))
      (lambda (folded collapsed? changed)
        (test-assert "transcript-fold-all! collapses when open" collapsed?)
        (test-equal "transcript-fold-all! changed 2 cards" 2 changed)
        (test-assert "tool card collapsed" (message-collapsed? (list-ref folded 1)))
        (test-assert "thought card collapsed" (message-collapsed? (list-ref folded 2)))
        (call-with-values
          (lambda () (transcript-fold-all! folded 'toggle))
          (lambda (unfolded collapsed2? changed2)
            (test-assert "second toggle unfolds all" (not collapsed2?))
            (test-equal "second toggle changed 2 cards" 2 changed2)
            (test-assert "tool card unfolded" (not (message-collapsed? (list-ref unfolded 1)))))))))

  ;; 4. In-transcript search & jump-to-bottom pill
  (let* ((msgs '(((role . "user") (content . "alpha beta"))
                 ((role . "assistant") (content . "gamma alpha delta"))))
         (ts0 (transcript-search-open (make-transcript-search)))
         (ts1 (transcript-search-update ts0 "alpha" msgs 60 #f)))
    (test-equal "transcript-search finds 2 matching rows"
                2
                (length (transcript-search-matches ts1)))
    (test-equal "transcript-search starts at last match"
                1
                (transcript-search-current-idx ts1))
    (let ((ts2 (transcript-search-step ts1 1)))
      (test-equal "transcript-search-step wraps to 0"
                  0
                  (transcript-search-current-idx ts2)))
    (let ((ts3 (transcript-search-step ts1 -1)))
      (test-equal "transcript-search-step -1 moves to 0"
                  0
                  (transcript-search-current-idx ts3)))
    (test-assert "transcript-search-scroll-offset returns integer"
                 (integer? (transcript-search-scroll-offset ts1 20 10)))
    (test-assert "transcript-search-close deactivates"
                 (not (transcript-search-active? (transcript-search-close ts1)))))

  (let ((st (make-tui-state)))
    (tui-update-scroll-tail! st 10)
    (test-assert "jump-to-bottom hidden when scroll-offset is 0"
                 (not (tui-jump-to-bottom-visible? st)))
    (set-tui-scroll-offset! st 4)
    (tui-update-scroll-tail! st 15)
    (test-assert "jump-to-bottom visible when scroll-offset > 0 and unseen rows arrive"
                 (tui-jump-to-bottom-visible? st))
    (set-tui-scroll-offset! st 0)
    (tui-update-scroll-tail! st 15)
    (test-assert "jump-to-bottom clears when snapped back to 0"
                 (not (tui-jump-to-bottom-visible? st)))))

;;;
;;; UX 4.1 (ui-3m6): Modular UX Suite Integration
;;;
(test-group "ui-3m6-modular-ux-wiring"
            (let ((st (make-tui-state)))
              (let ((stk (tui-overlay-stack st)))
                (test-assert
                  "overlay-stack initialized with floating notify overlay"
                  (and (overlay-stack? stk) (pair? (overlay-stack-floatings stk)))))
              (tui-open-notifications-modal! st)
              (test-assert "notifications modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (test-assert "popping restores #f" (not (tui-active-overlay st)))
              (tui-open-mcp-modal! st)
              (test-assert "mcp modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-session-browser-modal! st 'sessions)
              (test-assert "session browser modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-context-inspector-modal! st 'budget)
              (test-assert "context inspector modal pushed"
                           (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-agent-monitor-modal! st)
              (test-assert "agent monitor modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-command-palette! st '())
              (test-assert "command palette modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-config-modal! st)
              (test-assert "config modal pushed" (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-open-knowledge-browser-modal! st 'skills)
              (test-assert "knowledge browser modal pushed"
                           (overlay? (tui-active-overlay st)))
              (tui-pop-modal-overlay! st)
              (tui-toggle-drawer! st)
              (test-assert "drawer toggled open" (not (not (tui-drawer-state st)))))
            (let*
                ((bar
                   (format-bottom-status-bar 120
                                             #:model
                                             "gpt-4o"
                                             #:notify-count
                                             2
                                             #:nerd-fonts?
                                             #f))
                 (texts (map cadr bar))
                 (nerd-bar
                   (format-bottom-status-bar 120
                                             #:model
                                             "gpt-4o"
                                             #:notify-count
                                             2
                                             #:nerd-fonts?
                                             #t))
                 (nerd-texts (map cadr nerd-bar)))
              (test-assert "status bar includes notify bell count" (member "🔔 2" texts))
              (test-assert
                "status bar with nerd-fonts uses nerd bell icon"
                (member (format #f "~a 2" (nerd-icon 'bell #t)) nerd-texts)))
            (let*
                ((banner (format-startup-banner 100 #:model "gpt-4o"))
                 (last-row (apply string-append (map car (car (reverse banner))))))
              (test-assert
                "startup banner includes Ctrl+K quick-action strip"
                (string-contains last-row "Ctrl+K Palette"))))

(test-group "ui-xb3-scheme-eval-policy"
            (let*
                ((reg (make-registry))
                 (jrn
                   (make-journal
                     (string-append (mkdtemp "/tmp/badb-tui-spec-XXXXXX") "/xb3-jrn.jsonl")))
                 (rollback-mgr
                   (make-rollback-manager #:workspace-dir (getcwd) #:registry reg #:journal jrn))
                 (verifier (make-verifier))
                 (cfg (make-badb-config #:model-name "test-model"))
                 (mcp-mgr (make-mcp-manager cfg))
                 (policy
                   (make-guardrail-policy #:level
                                          'cautious
                                          #:rules
                                          (list (make-pattern-rule "bash" "rm -rf" 'deny "blocked by test policy")))))
              (register-builtin-tui-tools! reg
                                           rollback-mgr
                                           verifier
                                           mcp-mgr
                                           (lambda ()
                                             '())
                                           #:policy
                                           policy
                                           #:workspace
                                           (getcwd))
              (let
                  ((eval-fn (registry-lookup reg "scheme_eval")))
                (test-assert "scheme_eval is registered" (procedure? eval-fn))
                (when (procedure? eval-fn)
                  (let
                      ((denied-res
                         (eval-fn '((code . "(call-tool \"bash\" '((command . \"rm -rf /\")))")))))
                    (test-assert
                      "scheme_eval nested call-tool obeys guardrail deny policy"
                      (and (string? denied-res) (string-contains denied-res "guardrail-denied"))))))))

(test-group "running-modal-overlay-dismissal"
            (let
                ((st
                   (make-tui-state #:nref
                                   (lambda _
                                     (lambda _
                                       -1)))))
              (tui-open-agent-monitor-modal! st)
              (test-assert
                "agent monitor pushed onto modal stack"
                (modal-overlay? (overlay-stack-top-modal (tui-overlay-stack st))))
              (test-assert "agent monitor is active overlay"
                           (eq? (tui-active-overlay st) (overlay-stack-top-modal (tui-overlay-stack st))))
              ((@@ (geasa surfaces-tui events) handle-running-key!)
               st
               (char->integer #\q)
               '())
              (test-equal "q while running clears active overlay" #f (tui-active-overlay st))
              (test-equal "q while running pops modal stack"
                          #f
                          (overlay-stack-top-modal (tui-overlay-stack st)))
              (tui-open-agent-monitor-modal! st)
              ((@@ (geasa surfaces-tui events) handle-running-key!) st 3 '())
              (test-equal
                "Ctrl+C while running clears active overlay"
                #f
                (tui-active-overlay st))
              (test-equal
                "Ctrl+C while running pops modal stack"
                #f
                (overlay-stack-top-modal (tui-overlay-stack st)))))

(test-group "agent-monitor-get-events"
            (let*
                ((st
                   (make-tui-state #:nref
                                   (lambda _
                                     (lambda _
                                       -1))))
                 (cid "spec-monitor-sub-1")
                 (pub! (@@ (geasa agents-coordination plugin) harness-event-publish!))
                 (ms-user (@@ (geasa surfaces-overlay plugin) modal-state-user))
                 (get-ev-fn
                   (@@ (geasa surfaces-agent-monitor plugin) agent-monitor-get-events-fn)))
              (register-subagent-link! cid
                                       "spec-root"
                                       #:kind
                                       'local
                                       #:status
                                       'running
                                       #:label
                                       "test-sub")
              (pub! cid 'tool-call '((tool . "read_file")))
              (tui-open-agent-monitor-modal! st)
              (let*
                  ((ov (tui-active-overlay st))
                   (ms (overlay-data ov))
                   (st-mon (ms-user ms))
                   (get-ev (get-ev-fn st-mon))
                   (evts (and (procedure? get-ev) (get-ev cid))))
                (test-assert "agent monitor has get-events callback" (procedure? get-ev))
                (test-assert
                  "get-events returns published subagent event"
                  (and (pair? evts) (pair? (car evts))))
                (test-equal "event text includes tool name"
                            "read_file"
                            (assq-ref (car evts) 'text)))
              (tui-pop-modal-overlay! st)
              (unregister-subagent-link! cid)))

(test-group
  "agent-monitor-steer-and-stop-wiring"
  (let* ((st
           (make-tui-state #:nref
                           (lambda _
                             (lambda _
                               -1))))
         (ms-user (@@ (geasa surfaces-overlay plugin) modal-state-user))
         (steer-fn
           (@@ (geasa surfaces-agent-monitor plugin) agent-monitor-steer-agent-fn))
         (stop-fn
           (@@ (geasa surfaces-agent-monitor plugin) agent-monitor-stop-agent-fn)))
    (tui-open-agent-monitor-modal! st)
    (let* ((ov (tui-active-overlay st))
           (st-mon (ms-user (overlay-data ov)))
           (steer (steer-fn st-mon))
           (stop (stop-fn st-mon)))
      (test-assert "agent monitor has steer callback" (procedure? steer))
      (test-assert "agent monitor has stop callback" (procedure? stop))
      (test-equal "steer ignores ids that are not live"
                  #f
                  (steer "spec-monitor-missing-sub" "focus elsewhere"))
      (test-equal "stop ignores ids that are not live" #f (stop "spec-monitor-missing-sub")))
    (tui-pop-modal-overlay! st)))

(test-group "free-scroll-with-selected-message"
            (let*
                ((noop
                   (lambda _
                     0))
                 (st
                   (make-tui-state #:nref
                                   (lambda _
                                     noop)))
                 (render-t! (@@ (geasa surfaces-tui renderer) render-transcript!))
                 (prev! (@@ (geasa surfaces-tui events) handle-idle-msgsel-prev!))
                 (next! (@@ (geasa surfaces-tui events) handle-idle-msgsel-next!)))
              (let loop
                ((i 0))
                (when (< i 10)
                  (tui-add-msg! st "user" (format #f "message ~a\nline 2\nline 3" i))
                  (loop (+ i 1))))
              (set-tui-msgsel-index! st 0)
              (set-tui-scroll-offset! st 0)
              (render-t! st 1 11 10 60)
              (test-equal
                "free scroll keeps offset 0 even with msg 0 selected"
                0
                (tui-scroll-offset st))
              (prev! st)
              (test-assert
                "msgsel-prev sets scroll-pending flag"
                (tui-msgsel-scroll-pending? st))
              (next! st)
              (set-tui-msgsel-index! st 0)
              (set-tui-msgsel-scroll-pending! st #t)
              (render-t! st 1 11 10 60)
              (test-assert
                "scroll-pending flag clears after render"
                (not (tui-msgsel-scroll-pending? st)))
              (test-assert
                "selection navigation scrolls msg 0 into view"
                (> (tui-scroll-offset st) 0))))

(test-group "copy-selected-message"
            (let
                ((st
                   (make-tui-state #:nref
                                   (lambda _
                                     (lambda _
                                       -1))))
                 (action-key (@@ (geasa surfaces-tui events) handle-idle-action-key)))
              (tui-add-msg! st "user" "first user prompt")
              (tui-add-msg! st "assistant" "assistant answer")
              (set-tui-msgsel-index! st 0)
              (parameterize ((%clipboard-fallback-enabled? #f))
                            (action-key st
                                        25
                                        (lambda _
                                          -1)
                                        (lambda ()
                                          #f)
                                        (lambda ()
                                          '())
                                        '()))
              (test-equal "Ctrl+Y copies selected user message"
                          "COPIED (17 chars)"
                          (tui-status-text st))
              (set-tui-msgsel-index! st #f)
              (parameterize ((%clipboard-fallback-enabled? #f))
                            (tui-copy-selected-or-last-message! st))
              (test-equal
                "without selection, copies last assistant reply"
                "COPIED (16 chars)"
                (tui-status-text st))))

(test-group "tool-call-formatting"
            (test-equal "empty tool args format cleanly"
                        "▶ list_dir"
                        (format-tool-call-summary "list_dir" "{}"))
            (test-equal
              "single short arg formats on one line"
              "▶ read_file  path: src/main.scm"
              (format-tool-call-summary "read_file" '((path . "src/main.scm"))))
            (let
                ((multi
                   (format-tool-call-summary "read_file"
                                             "{\"Path\":\"/tmp/a.txt\",\"StartLine\":10}")))
              (test-assert
                "multi-arg JSON formats as structured lines without Lisp parens"
                (and (string-contains multi "▶ read_file\n")
                     (string-contains multi "  Path: /tmp/a.txt")
                     (string-contains multi "  StartLine: 10")
                     (not (string-contains multi "(("))))))

(test-group "thought-response-divider"
            (let*
                ((msg
                   `((role . "assistant")
                     (thoughts . "reasoning step")
                     (content . "final response")))
                 (exp-rows (format-message-entry msg 40))
                 (col-rows (format-message-entry (make-collapsed-message msg) 40)))
              (test-assert
                "expanded thought+response includes block-divider"
                (any
                  (lambda (e)
                    (string=? (car e) "block-divider"))
                  exp-rows))
              (test-assert
                "collapsed thought+response includes block-divider"
                (any
                  (lambda (e)
                    (string=? (car e) "block-divider"))
                  col-rows))))

(test-group "chat-naming-and-session-titles"
            (test-equal
              "derive-session-title collapses whitespace"
              "Fix the bug in auth"
              (derive-session-title "  Fix   the\nbug in\tauth  "))
            (test-assert
              "derive-session-title truncates long prompts to 42 chars"
              (<= (string-length (derive-session-title (make-string 80 #\a))) 42))
            (let*
                ((st
                   (make-tui-state #:nref
                                   (lambda _
                                     (lambda _
                                       -1))))
                 (resume! (@@ (geasa surfaces-tui actions) tui-resume-session-file!))
                 (tmp (mkdtemp "/tmp/badb-chat-name-XXXXXX"))
                 (sfile (string-append tmp "/session.jsonl")))
              (dynamic-wind
                (lambda ()
                  #t)
                (lambda ()
                  (set-tui-session-file! st sfile)
                  (tui-add-user-msg! st "Implement chat naming support")
                  (test-equal "first user message auto-names chat"
                              "Implement chat naming support"
                              (tui-chat-title st))
                  (tui-add-user-msg! st "Second message should not overwrite name")
                  (test-equal
                    "subsequent user messages preserve chat name"
                    "Implement chat naming support"
                    (tui-chat-title st))
                  (tui-handle-command! st (cons "rename" "Auth Refactor") '())
                  (test-equal "/rename updates chat title" "Auth Refactor" (tui-chat-title st))
                  (test-equal "/rename persists sidecar title"
                              "Auth Refactor"
                              (read-session-title sfile))
                  (persist-session-file! sfile '(((role . "user") (content . "hello"))))
                  (let ((meta (session-file-metadata sfile)))
                    (test-equal
                      "session-file-metadata exposes custom title"
                      "Auth Refactor"
                      (assoc-ref meta 'title))
                    (test-equal "session-file-metadata exposes id"
                                "session.jsonl"
                                (assoc-ref meta 'id))
                    (test-equal "session-file-metadata exposes turns" 1 (assoc-ref meta 'turns)))
                  (let
                      ((osc (format-osc-tab-title "READY" #:title "Auth Refactor")))
                    (test-assert "OSC tab title includes chat title"
                                 (string-contains osc "badb · Auth Refactor")))
                  (set-tui-chat-title! st #f)
                  (test-assert "clearing chat title resets to #f" (not (tui-chat-title st)))
                  (resume! st sfile)
                  (test-equal
                    "resuming session restores custom chat title"
                    "Auth Refactor"
                    (tui-chat-title st)))
                (lambda ()
                  (false-if-exception (delete-file (session-title-file sfile)))
                  (false-if-exception (delete-file sfile))
                  (false-if-exception (rmdir tmp))))))

(test-group "debug-state-api-key-redaction"
            (let
                ((redact (@@ (geasa surfaces-tui actions) redact-api-keys))
                 (cfg->alist (@@ (geasa surfaces-tui actions) tui-config->debug-alist)))
              (test-equal
                "redact-api-keys redacts nested list and dotted api-keys"
                '((providers
                   (mistral (api-key "***REDACTED***") (models ("a")))
                   (lmstudio (api-key "***REDACTED***"))))
                (redact
                  '((providers
                     (mistral (api-key "mstrl_secret") (models ("a")))
                     (lmstudio (api-key . "lm-studio"))))))
              (test-equal
                "redact-api-keys leaves empty, #f, and non-string values intact"
                '((empty (api-key "")) (disabled (api-key #f))
                  (num (api-key 42))
                  ("str-key" (api-key "***REDACTED***")))
                (redact
                  '((empty (api-key "")) (disabled (api-key #f))
                    (num (api-key 42))
                    ("str-key" (api-key "sk-123")))))
              (let*
                  ((cfg
                     (make-badb-config #:model-api-key
                                       "top-secret"
                                       #:options
                                       '((providers (mistral (api-key "nested-secret"))))))
                   (alist (cfg->alist cfg)))
                (test-equal
                  "tui-config->debug-alist redacts top-level model-api-key"
                  "***REDACTED***"
                  (assoc-ref alist 'model-api-key))
                (test-equal
                  "tui-config->debug-alist redacts nested provider api-key in options"
                  '((providers (mistral (api-key "***REDACTED***"))))
                  (assoc-ref alist 'options)))))

(spec-end)

(spec-exit)