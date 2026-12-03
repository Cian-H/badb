;;; test/e2e/tui-suite.scm — Guile SRFI-64 TUI E2E Test Suite
;;;
;;; Organizes interactive tui-test scenarios into independently runnable
;;; subgroups:
;;;   core          Startup, shell/scheme modes, palette, config, selection,
;;;                 scrollback, resize, exit, mouse
;;;   roundtrip     Chat ReAct round-trip against fake/live model endpoint
;;;   geis-manager  /geasa modal, local git fixture, policy cycle, toggle
;;;   ux            Modular UX overlays (Ctrl+K, /mcp, /sessions, /context,
;;;                 /notifications, Ctrl+F, /skills, /agents, /theme)
;;;   edge-cases    Slash command errors, empty inputs, failing shell, Scheme
;;;                 syntax/runtime errors and REPL state persistence
;;;
;;; Filter via env vars (set by scripts/test-e2e --group / --skip):
;;;   BADB_TUI_GROUPS=core,edge-cases
;;;   BADB_TUI_SKIP=roundtrip

(define-module (test e2e tui-suite) #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (test e2e tui-harness)
               #:use-module
               (test lib))

(define (parse-csv-env name)
        (let ((val (getenv name)))
          (if (and val (not (string-null? val)))
            (filter (lambda (s) (not (string-null? s)))
                    (map string-trim-both (string-split val #\,)))
            '())))

(define (find-text-row-index text-output needle)
        "Return 0-based row index of first line in TEXT-OUTPUT containing NEEDLE, or #f."
        (let loop ((lines (string-split text-output #\newline)) (idx 0))
                  (cond
                    ((null? lines) #f)
                    ((string-contains (car lines) needle) idx)
                    (else (loop (cdr lines) (+ idx 1))))))

;;;
;;; Group 1: core
;;;
(define (run-core-group)
        (test-group "01-startup"
                    (with-tui-session "01-startup"
                                      (lambda ()
                                        (expect-visible "badb" (scaled-timeout 20000))
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (expect-visible "^↑/^↓ select" 5000)
                                        (expect-visible "❯" 5000)
                                        (test-assert "chat mode uses a bar cursor"
                                                     (and (string-contains (tui-state) "\"shape\":\"bar\"") #t))
                                        (type-text "abc")
                                        (expect-visible "❯ abc" 5000)
                                        (press "Backspace" "Backspace" "Backspace")
                                        (expect-hidden "❯ abc" 3000)
                                        (submit-line "")
                                        (expect-visible "❯" 5000))))
        (test-group "02-shell-mode"
                    (with-tui-session "02-shell-mode"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (press "!")
                                        (expect-visible "enter:run · backspace:back to chat" 5000)
                                        (test-assert
                                          "shell mode uses an underline cursor"
                                          (and (string-contains (tui-state) "\"shape\":\"underline\"") #t))
                                        (submit-line "echo badb-e2e-shell-marker")
                                        (expect-visible "badb-e2e-shell-marker" 10000)
                                        (expect-visible "shell output" 5000)
                                        (press "Backspace")
                                        (expect-visible "^↑/^↓ select" 5000)
                                        (expect-hidden "enter:run · backspace:back to chat" 3000))))
        (test-group "03-scheme-mode"
                    (with-tui-session "03-scheme-mode"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (press "(")
                                        (expect-visible "enter:eval · backspace:back to chat" 5000)
                                        (submit-line "+ 40 2)")
                                        (expect-visible "=> 42" 10000)
                                        (press "Backspace")
                                        (expect-visible "^↑/^↓ select" 5000)
                                        (expect-hidden "enter:eval · backspace:back to chat" 3000))))
        (test-group "04-slash-palette"
                    (with-tui-session "04-slash-palette"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (type-text "/")
                                        (expect-visible "↑↓:choose · tab:complete · enter:run · esc:dismiss" 5000)
                                        (expect-visible "commands" 5000)
                                        (expect-visible "/help" 5000)
                                        (press "Escape")
                                        (expect-hidden "↑↓:choose · tab:complete · enter:run · esc:dismiss" 3000)
                                        (press "Backspace"))))
        (test-group "05-config-menu"
                    (with-tui-session "05-config-menu"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (type-text "/config")
                                        (expect-visible "↑↓:choose · tab:complete · enter:run · esc:dismiss" 5000)
                                        (submit-line "")
                                        (expect-visible "Configuration (/config)" 5000)
                                        (press "Escape")
                                        (expect-hidden "Configuration (/config)" 3000)
                                        (press "Backspace"
                                               "Backspace"
                                               "Backspace"
                                               "Backspace"
                                               "Backspace"
                                               "Backspace"
                                               "Backspace")
                                        (expect-visible "❯" 3000))))
        (test-group "06-selection-collapse"
                    (with-tui-session "06-selection-collapse"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (press "(")
                                        (expect-visible "enter:eval · backspace:back to chat" 5000)
                                        (submit-line "+ 40 2)")
                                        (expect-visible "=> 42" 10000)
                                        (press "ctrl+up")
                                        (press "ctrl+e")
                                        (expect-visible "scheme output (2 lines)" 5000)
                                        (test-assert "selection mode uses a block cursor"
                                                     (and (string-contains (tui-state) "\"shape\":\"block\"") #t))
                                        (expect-hidden "=> 42" 3000)
                                        (press "ctrl+e")
                                        (expect-visible "=> 42" 5000))))
        (test-group "07-scrollback"
                    (with-tui-session "07-scrollback"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (press "!")
                                        (expect-visible "enter:run · backspace:back to chat" 5000)
                                        (submit-line "seq 1 60")
                                        (expect-visible "60" 10000)
                                        (expect-hidden "badb microharness" 3000)
                                        (press "PageUp" "PageUp" "PageUp" "PageUp")
                                        (expect-visible "badb microharness" 5000)
                                        (press "PageDown" "PageDown" "PageDown" "PageDown")
                                        (expect-hidden "badb microharness" 3000))))
        (test-group "08-resize"
                    (with-tui-session "08-resize"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (tui-resize 100 30)
                                        (expect-visible "badb microharness" 8000)
                                        (expect-visible "! shell · ( scheme" 5000)
                                        (test-assert "terminal resized to 100 columns"
                                                     (and (string-contains (tui-state) "cols: 100") #t))
                                        (tui-resize 120 40)
                                        (expect-visible "badb microharness" 8000)
                                        (type-text "xyz")
                                        (expect-visible "❯ xyz" 5000)
                                        (press "Backspace" "Backspace" "Backspace"))))
        (test-group "09-exit"
                    (with-tui-session "09-exit"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (press "ctrl+d")
                                        (expect-exited))))
        (test-group "11-mouse"
                    (with-tui-session "11-mouse"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (tui-mouse-click 10 0)
                                        (sleep 1)
                                        (test-assert "non-card click keeps bar cursor"
                                                     (and (string-contains (tui-state) "\"shape\":\"bar\"") #t))
                                        (press "!")
                                        (expect-visible "enter:run · backspace:back to chat" 5000)
                                        (submit-line "seq 1 60")
                                        (expect-visible "60" 10000)
                                        (expect-hidden "badb microharness" 3000)
                                        (do ((i 0 (+ i 1)))
                                            ((= i 7))
                                          (tui-mouse-scroll "up"))
                                        (expect-visible "badb microharness" 5000)
                                        (do ((i 0 (+ i 1)))
                                            ((= i 7))
                                          (tui-mouse-scroll "down"))
                                        (expect-hidden "badb microharness" 3000)
                                        (press "Backspace")
                                        (expect-visible "^↑/^↓ select" 5000)
                                        ;; Pin a known theme first: the picker opens
                                        ;; scrolled to the current theme, and with the
                                        ;; 12-row visible window a last-item theme
                                        ;; (e.g. onedark) scrolls the tokyo-night row
                                        ;; out of view.
                                        (submit-line "/theme badb-dark")
                                        (expect-visible "UI theme set to" 5000)
                                        (submit-line "/theme")
                                        (expect-visible "tokyo-night" 5000)
                                        (let
                                            ((y (find-text-row-index (tui-text) "tokyo-night ")))
                                          (test-assert "found tokyo-night row" (number? y))
                                          (when (number? y)
                                            (tui-mouse-click 10 y)
                                            (sleep 1)
                                            (expect-visible "UI theme set to" 5000)))
                                        (press "Backspace")
                                        (type-text "/mo")
                                        (sleep 1)
                                        (let
                                            ((y (find-text-row-index (tui-text) "/model ")))
                                          (test-assert "found /model row" (number? y))
                                          (when (number? y)
                                            (tui-mouse-click 6 y)
                                            (sleep 1)
                                            (test-assert "palette click selects the row"
                                                         (and (string-contains (tui-text #:full? #t) "❯ /model") #t))))
                                        (press "Escape")))))

;;;
;;; Group 2: roundtrip
;;;
(define (run-roundtrip-group)
        (test-group "10-chat-roundtrip"
                    (let
                        ((fake-pid #f)
                         (fake-port (or (getenv "E2E_FAKE_PORT") (number->string (ephemeral-port))))
                         (live-ep (getenv "E2E_CHAT_ENDPOINT"))
                         (live-model (getenv "E2E_CHAT_MODEL")))
                      (with-tui-session "10-chat-roundtrip"
                                        (lambda ()
                                          (let
                                              ((expected
                                                 (if (and live-ep (not (string-null? live-ep)))
                                                   "assistant"
                                                   "e2e fake model ready.")))
                                            (expect-visible "badb microharness" (scaled-timeout 20000))
                                            (submit-line "Please reply.")
                                            (expect-visible "Please reply." 10000)
                                            (expect-visible expected (scaled-timeout 30000) "--after-text" "Please reply.")
                                            (submit-line "/usage")
                                            (expect-visible "Usage" 8000)))
                                        #:setup
                                        (lambda (_scratch)
                                          (if (and live-ep (not (string-null? live-ep)))
                                            (append
                                              (list (cons "BADB_MODEL_ENDPOINT" live-ep))
                                              (if
                                                  (and live-model (not (string-null? live-model)))
                                                (list (cons "BADB_MODEL_NAME" live-model))
                                                '()))
                                            (begin
                                              (unless (wait-port (string->number fake-port) 2)
                                                (let ((pid (primitive-fork)))
                                                  (if (zero? pid)
                                                    (begin (setenv "E2E_FAKE_PORT" fake-port)
                                                           (execlp "guile"
                                                                   "guile"
                                                                   "--no-auto-compile"
                                                                   (string-append (current-e2e-root) "/test/e2e/fake-endpoint.scm"))
                                                           ;; exec failed: do not fall through in the forked child
                                                           (primitive-exit 127))
                                                    (begin (set! fake-pid pid)
                                                           (test-assert "fake endpoint became ready"
                                                                        (wait-port (string->number fake-port) 20))))))
                                              (list
                                                (cons "BADB_MODEL_ENDPOINT" (format #f "http://127.0.0.1:~a/v1" fake-port))
                                                (cons "BADB_MODEL_NAME" "fake-model")))))
                                        #:teardown
                                        (lambda (_scratch)
                                          (when fake-pid
                                            (catch #t
                                              (lambda ()
                                                (kill fake-pid SIGTERM))
                                              (lambda _
                                                #f))))))))

;;;
;;; Group 3: geis-manager
;;;
(define (run-geis-manager-group)
        (test-group "12-geis-manager"
                    (let ((next-ver #f))
                      (with-tui-session "12-geis-manager"
                                        (lambda ()
                                          (expect-visible "badb microharness" (scaled-timeout 20000))
                                          (expect-visible "update(s) available" 10000)
                                          (type-text "/geis")
                                          (expect-visible "↑↓:choose · tab:complete · enter:run · esc:dismiss" 5000)
                                          (submit-line "")
                                          (expect-visible "Geis Manager" 5000)
                                          (expect-visible "Policy:" 5000)
                                          (expect-visible "Status" 5000)
                                          (expect-visible "Project" 5000)
                                          (press "Tab")
                                          (expect-visible "capabilities-demo" 5000)
                                          (when next-ver (expect-visible next-ver 5000))
                                          (tui-wait-idle 2000)
                                          (type-text "m")
                                          (expect-visible "Update policy: auto" 5000)
                                          (tui-wait-idle 2000)
                                          (press "Space")
                                          (expect-visible "Disabled capabilities-demo" 5000)
                                          (tui-wait-idle 2000)
                                          (type-text "q")
                                          (expect-hidden "Geis Manager" 3000))
                                        #:clean?
                                        #f
                                        #:setup
                                        (lambda (scratch)
                                          (let*
                                              ((root (current-e2e-root))
                                               (badb-bin (string-append root "/scripts/badb"))
                                               (remote-repo (string-append scratch "/remote-repo"))
                                               (bundle-rel "geasa/capabilities-demo")
                                               (bundle-dir (string-append remote-repo "/" bundle-rel))
                                               (repo-cache (string-append scratch "/repo-cache"))
                                               (user-geasa (string-append scratch "/user-geasa"))
                                               (xdg-cfg (string-append scratch "/xdg-config")))
                                            (mkdir-p bundle-dir)
                                            (mkdir-p repo-cache)
                                            (mkdir-p user-geasa)
                                            (mkdir-p xdg-cfg)
                                            (write-text-file
                                              (string-append bundle-dir "/plugin.scm")
                                              "(define-module (geasa capabilities-demo plugin)\n  #:export (demo-version))\n(define (demo-version) \"v0\")\n")
                                            (write-text-file
                                              (string-append bundle-dir "/spec.geis.scm")
                                              "(define-module (test capabilities-demo-spec)\n  #:use-module (srfi srfi-64)\n  #:use-module (badb spec))\n(spec-begin \"capabilities-demo\")\n(test-group \"demo\"\n  (test-assert \"ok\" #t))\n(spec-end)\n(spec-exit)\n")
                                            (write-text-file
                                              (string-append bundle-dir "/manifest.scm")
                                              (format #f
                                                      "((bundle-version . 1)\n (feature-id . \"capabilities-demo\")\n (version . \"2026.11.18.0\")\n (spec . \"spec.geis.scm\")\n (plugin (module geasa capabilities-demo plugin) (file . \"plugin.scm\"))\n (source (type . git)\n         (url . \"file://~a\")\n         (ref . \"main\")\n         (path . \"~a\")))\n"
                                                      remote-repo
                                                      bundle-rel))
                                            (system* badb-bin "geis" "pin" bundle-dir)
                                            (system* "git" "-C" remote-repo "init" "-q" "-b" "main")
                                            (system* "git" "-C" remote-repo "config" "user.email" "e2e@badb.local")
                                            (system* "git" "-C" remote-repo "config" "user.name" "badb e2e")
                                            (system* "git" "-C" remote-repo "add" "-A")
                                            (system* "git" "-C" remote-repo "commit" "-q" "-m" "initial demo geis")
                                            (let
                                                ((orig-cwd (getcwd)) (orig-glp (getenv "GUILE_LOAD_PATH")))
                                              (dynamic-wind
                                                (lambda ()
                                                  (chdir scratch))
                                                (lambda ()
                                                  (setenv "GUILE_LOAD_PATH"
                                                          (if (and orig-glp (not (string-null? orig-glp)))
                                                            (string-append root "/src:" orig-glp)
                                                            (string-append root "/src")))
                                                  (setenv "BADB_REPO_CACHE_DIR" repo-cache)
                                                  (setenv "BADB_USER_GEIS_DIR" user-geasa)
                                                  (setenv "XDG_CONFIG_HOME" xdg-cfg)
                                                  (system* badb-bin
                                                           "geis"
                                                           "--project"
                                                           "add"
                                                           (format #f "file://~a#~a@main" remote-repo bundle-rel)))
                                                (lambda ()
                                                  (if orig-glp
                                                    (setenv "GUILE_LOAD_PATH" orig-glp)
                                                    (unsetenv "GUILE_LOAD_PATH"))
                                                  (chdir orig-cwd))))
                                            (write-text-file
                                              (string-append bundle-dir "/plugin.scm")
                                              "(define-module (geasa capabilities-demo plugin)\n  #:export (demo-version))\n(define (demo-version) \"v1\")\n")
                                            (system* badb-bin "geis" "pin" bundle-dir)
                                            (set! next-ver
                                                  (assoc-ref
                                                    (call-with-input-file (string-append bundle-dir "/manifest.scm") read)
                                                    'version))
                                            (system* "git" "-C" remote-repo "add" "-A")
                                            (system* "git"
                                                     "-C"
                                                     remote-repo
                                                     "commit"
                                                     "-q"
                                                     "-m"
                                                     (string-append "bump demo geis to " (or next-ver "")))
                                            (list (cons "BADB_REPO_CACHE_DIR" repo-cache)
                                                  (cons "BADB_USER_GEIS_DIR" user-geasa)
                                                  (cons "XDG_CONFIG_HOME" xdg-cfg))))))))

;;;
;;; Group 4: ux
;;;
(define (run-ux-group)
        (test-group "13-modular-ux-suite"
                    (with-tui-session "13-modular-ux-suite"
                                      (lambda ()
                                        (expect-visible "badb microharness" (scaled-timeout 20000))
                                        (expect-visible "Ctrl+K Palette" 5000)
                                        (press "ctrl+k")
                                        (expect-visible "Command Palette" 5000)
                                        (press "Escape")
                                        (expect-hidden "Command Palette" 3000)
                                        (for-each
                                          (lambda (cmd+label)
                                            (type-text (car cmd+label))
                                            (submit-line "")
                                            (expect-visible (cdr cmd+label) 5000)
                                            (press "Escape"))
                                          '(("/mcp" . "MCP") ("/sessions" . "Sessions")
                                            ("/context" . "Context")
                                            ("/notifications" . "Notifications")))
                                        (press "ctrl+f")
                                        (expect-visible "Find:" 5000)
                                        (press "Escape")
                                        (expect-hidden "Find:" 3000))))
        (test-group "16-transcript-search-and-modals"
                    (with-tui-session
                      "16-transcript-search-and-modals"
                      (lambda ()
                        (expect-visible "badb microharness" (scaled-timeout 20000))
                        (press "!")
                        (submit-line "echo needle-e2e-marker")
                        (expect-visible "needle-e2e-marker" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)
                        (press "ctrl+f")
                        (expect-visible "Find:" 5000)
                        (submit-line "needle-e2e-marker")
                        (expect-visible "needle-e2e-marker" 5000)
                        (press "Escape")
                        (expect-hidden "Find:" 3000)
                        (submit-line "/theme badb-dark")
                        (expect-visible "UI theme set to" 5000)
                        (submit-line "/theme nonexistent-e2e-theme")
                        (expect-visible "Unknown theme" 5000)
                        (submit-line "/skills")
                        (expect-visible "Skills" 5000)
                        (press "Escape")
                        (expect-hidden "Knowledge Browser" 3000)
                        (submit-line "/agents")
                        (expect-visible "Agent" 5000)
                        (press "Escape")
                        (expect-hidden "Agent Monitor" 3000)))))

;;;
;;; Group 5: edge-cases
;;;
(define (run-edge-cases-group)
        (test-group "14-slash-commands-and-edge-cases"
                    (with-tui-session
                      "14-slash-commands-and-edge-cases"
                      (lambda ()
                        (expect-visible "badb microharness" (scaled-timeout 20000))
                        (submit-line "")
                        (submit-line "   ")
                        (expect-visible "❯" 3000)
                        (submit-line "/help")
                        (expect-visible "/quit" 5000)
                        (submit-line "/features")
                        (expect-visible "read_file" 5000)
                        (submit-line "/guardrail")
                        (expect-visible "cautious" 5000)
                        (submit-line "/guardrail strict")
                        (expect-visible "Guardrail policy level set to 'strict'" 5000)
                        (submit-line "/guardrail invalid-level-e2e")
                        (expect-visible "Valid levels:" 5000)
                        (submit-line "/zzunknowncmd")
                        (expect-visible "Unknown command" 5000)
                        (expect-visible "❯" 3000))))
        (test-group "15-shell-and-scheme-edge-cases"
                    (with-tui-session
                      "15-shell-and-scheme-edge-cases"
                      (lambda ()
                        (expect-visible "badb microharness" (scaled-timeout 20000))
                        (press "!")
                        (expect-visible "enter:run · backspace:back to chat" 5000)
                        (submit-line "echo badb-shell-fail && false")
                        (expect-visible "badb-shell-fail" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)
                        (press "(")
                        (expect-visible "enter:eval · backspace:back to chat" 5000)
                        (submit-line "/ 1 0)")
                        (expect-visible "Error" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)
                        (press "(")
                        (submit-line "car")
                        (expect-visible "Error" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)
                        (press "(")
                        (submit-line "define e2e-persist-val 21)")
                        (expect-visible "unspecified" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)
                        (press "(")
                        (submit-line "* e2e-persist-val 2)")
                        (expect-visible "=> 42" 10000)
                        (press "Backspace")
                        (expect-visible "^↑/^↓ select" 5000)))))

(define (main _args)
        (let* ((selected (parse-csv-env "BADB_TUI_GROUPS"))
               (skipped (parse-csv-env "BADB_TUI_SKIP"))
               (runner (test-runner-simple)))
          (let ((m (resolve-module '(srfi srfi-64))))
            (when (module-bound? m 'test-log-to-file)
              (module-set! m 'test-log-to-file #f)))
          (test-runner-current runner)
          (cleanup-all-tui-sessions!)
          (test-begin "tui-e2e")
          (with-tui-group "core" selected skipped run-core-group)
          (with-tui-group "roundtrip" selected skipped run-roundtrip-group)
          (with-tui-group "geis-manager" selected skipped run-geis-manager-group)
          (with-tui-group "ux" selected skipped run-ux-group)
          (with-tui-group "edge-cases" selected skipped run-edge-cases-group)
          (test-end "tui-e2e")
          (cleanup-all-tui-sessions!)
          (let ((fails (test-runner-fail-count runner)))
            (exit (if (zero? fails) 0 1)))))

(main (command-line))
