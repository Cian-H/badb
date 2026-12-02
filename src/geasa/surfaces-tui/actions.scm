;;; (geasa surfaces-tui actions) — TUI Command, Menu & Config Action Dispatch
;;;
;;; Implements slash-command handlers, interactive menu selection dispatch,
;;; endpoint/provider/theme/guardrail configuration mutations, shell/Scheme
;;; execution, and checkpoint/rollback/geis actions on <tui-state>.

(define-module (geasa surfaces-tui actions)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa foundation-log plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (badb geis bundle)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model openai)
               #:use-module
               (geasa capabilities-mcp plugin)
               #:use-module
               (geasa capabilities-skills plugin)
               #:use-module
               (geasa agents-lifecycle plugin)
               #:use-module
               (geasa agents-coordination plugin)
               #:use-module
               (geasa agents-subagent plugin)
               #:use-module
               (geasa policies-guardrail plugin)
               #:use-module
               (geasa runtimes-context plugin)
               #:use-module
               (geasa runtimes-react plugin)
               #:use-module
               (geasa runtimes-rollback plugin)
               #:use-module
               (geasa runtimes-verify plugin)
               #:use-module
               (geasa surfaces-theme plugin)
               #:use-module
               (geasa surfaces-geis-manager plugin)
               #:use-module
               (geasa surfaces-geis-updater plugin)
               #:use-module
               (geasa surfaces-notify plugin)
               #:use-module
               (geasa surfaces-mcp-manager plugin)
               #:use-module
               (geasa surfaces-session-browser plugin)
               #:use-module
               (geasa surfaces-context-inspector plugin)
               #:use-module
               (geasa surfaces-agent-monitor plugin)
               #:use-module
               (geasa surfaces-command-palette plugin)
               #:use-module
               (geasa surfaces-config-modal plugin)
               #:use-module
               (geasa surfaces-diff-review plugin)
               #:use-module
               ((geasa surfaces-crud plugin) #:prefix crud:)
               #:use-module
               (geasa surfaces-overlay plugin)
               #:use-module
               (geasa surfaces-widgets plugin)
               #:use-module
               (geasa surfaces-knowledge-browser plugin)
               #:use-module
               (geasa surfaces-debug plugin)
               #:use-module
               (geasa surfaces-tui editor)
               #:use-module
               (geasa surfaces-tui session)
               #:use-module
               (geasa surfaces-tui transcript)
               #:use-module
               (geasa surfaces-tui markdown)
               #:use-module
               (geasa surfaces-tui widgets)
               #:use-module
               (geasa surfaces-tui menus)
               #:use-module
               (geasa surfaces-tui commands)
               #:use-module
               (geasa surfaces-tui steering)
               #:use-module
               (geasa surfaces-tui tools)
               #:use-module
               (geasa surfaces-tui state)
               #:use-module
               (geasa surfaces-tui renderer)
               #:use-module
               (geasa surfaces-tui agent-loop)
               #:use-module
               (json)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 ftw)
               #:use-module
               (ice-9 popen)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (ice-9 threads)
               #:use-module
               (pfds hamts)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-19)
               #:export
               (tui-copy-selected-or-last-message!
                 tui-prompt-password-modal
                 tui-execute-shell!
                 tui-execute-scheme!
                 parse-default-flag-arg
                 tui-set-endpoint-url!
                 tui-switch-provider-preset!
                 tui-apply-provider-preset-session!
                 tui-apply-live-theme!
                 tui-open-theme-picker!
                 tui-apply-menu-selection!
                 tui-handle-command!
                 tui-open-notifications-modal!
                 tui-open-mcp-modal!
                 tui-open-session-browser-modal!
                 tui-open-context-inspector-modal!
                 tui-open-agent-monitor-modal!
                 tui-open-command-palette!
                 tui-open-config-modal!
                 tui-open-diff-review-modal!
                 tui-open-knowledge-browser-modal!))

(define (tui-prompt-password-modal st prompt-str)
        "Masked password prompt modal for safe sudo execution (never echoes or logs)."
        (let*
            ((nref (tui-nref st)) (stdscr (tui-stdscr st))
             (getmaxy (nref 'getmaxy))
             (getmaxx (nref 'getmaxx))
             (move (nref 'move))
             (refresh (nref 'refresh))
             (getch (nref 'getch))
             (KEY_ENTER (nref 'KEY_ENTER))
             (KEY_BACKSPACE (nref 'KEY_BACKSPACE))
             (nodelay-proc (tui-nodelay-proc st))
             (pw "")
             (maxy (getmaxy stdscr))
             (maxx (getmaxx stdscr)))
          (when nodelay-proc (nodelay-proc stdscr #f))
          (let pw-loop
            ()
            (let*
                ((y (max 2 (- maxy 3)))
                 (masked (make-string (string-length pw) #\*))
                 (line (format #f " [SUDO] ~a: ~a" (or prompt-str "Password") masked)))
              (tui-draw-role! st 'warning #t)
              (tui-safe-addstr st stdscr y 0 (make-string maxx #\space) maxx)
              (tui-safe-addstr st stdscr y 0 line maxx)
              (tui-draw-role! st 'warning #f)
              (move stdscr y (min (- maxx 1) (string-length line)))
              (refresh stdscr)
              (let ((ch (key->code (getch stdscr))))
                (cond
                  ((or (eqv? ch 27) (eqv? ch 3) (eqv? ch 4)) #f)
                  ((or (eqv? ch KEY_ENTER) (eqv? ch 10) (eqv? ch 13)) pw)
                  ((or (eqv? ch KEY_BACKSPACE) (eqv? ch 8) (eqv? ch 127))
                    (when (> (string-length pw) 0)
                      (set! pw (substring pw 0 (- (string-length pw) 1))))
                    (pw-loop))
                  ((and (integer? ch) (>= ch 32) (<= ch 126))
                    (set! pw (string-append pw (string (integer->char ch))))
                    (pw-loop))
                  (else (pw-loop))))))))

(define (tui-execute-shell! st cmd)
        "Execute shell CMD on ST and append output or error messages."
        (set-tui-status-text! st "EXEC...")
        (tui-render! st)
        (if (string-null? cmd)
          (tui-add-sys-msg! st "Usage: !<command> (e.g. !git status, !ls -la)")
          (call-with-values
            (lambda ()
              (execute-shell-command cmd
                                     #:password-provider
                                     (lambda (p)
                                       (tui-prompt-password-modal st p))))
            (lambda (out exit-val err)
              (cond
                (err (tui-add-err-msg! st err))
                ((= exit-val 0)
                  (tui-add-msg! st
                                "shell-out"
                                (if (string-null? out)
                                  "(process completed with exit status 0)"
                                  out)))
                (else
                  (tui-add-err-msg! st
                                    (if (string-null? out)
                                      (format #f "[process exited with status ~a]" exit-val)
                                      (format #f "[exit status ~a]\n~a" exit-val out))))))))
        (set-tui-status-text! st "READY")
        (tui-render! st))

(define (tui-execute-scheme! st code-str)
        "Evaluate Scheme CODE-STR in ST's repl-mod and append result or error."
        (set-tui-status-text! st "EVAL...")
        (tui-render! st)
        (if (string-null? code-str)
          (tui-add-sys-msg! st
                            "Usage: ,<expr> or (<expr>) (e.g. ,(+ 1 2) or (registry-list reg))")
          (call-with-values
            (lambda ()
              (eval-scheme-code code-str (tui-repl-mod st)))
            (lambda (res err)
              (if err
                (tui-add-err-msg! st err)
                (tui-add-msg! st "scheme-out" res)))))
        (set-tui-status-text! st "READY")
        (tui-render! st))

(define*
  (tui-set-endpoint-url! st raw-url success-fmt #:key (persist? #f))
  "Validate RAW-URL as an HTTP(S) URI and apply it to ST's session; with
#:persist? also write the endpoint (and matched api-key) to the
configuration and save."
  (let
      ((trimmed (string-trim-both raw-url)) (cfg (tui-cfg st)))
    (if (valid-endpoint-uri? trimmed)
      (let
          ((endpoint-changed? (not (equal? trimmed (tui-cur-endpoint st))))
           (matched-prov (badb-config-provider-for-endpoint cfg trimmed)))
        (set-tui-cur-endpoint! st trimmed)
        (set-tui-cur-model-override?! st (not persist?))
        (when endpoint-changed?
          (let
              ((new-key (and matched-prov (get-prop matched-prov 'api-key #f))))
            (set-tui-cur-api-key! st new-key)))
        (when persist?
          (badb-config-set-model-endpoint! cfg trimmed)
          (when endpoint-changed?
            (let
                ((new-key (and matched-prov (get-prop matched-prov 'api-key #f))))
              (badb-config-set-model-api-key! cfg new-key)))
          (tui-try-save-config! st))
        (tui-refresh-client! st)
        (tui-add-sys-msg! st (format #f success-fmt (tui-cur-endpoint st))))
      (if
          (find
            (lambda (p)
              (and (pair? p) (string=? (ensure-string (car p)) trimmed)))
            (badb-config-providers cfg))
        (tui-add-err-msg! st
                          (format #f
                                  "Invalid endpoint URL '~a' (expected http://... or https://...). '~a' is a provider preset — use '/provider ~a' to switch to it."
                                  trimmed
                                  trimmed
                                  trimmed))
        (tui-add-err-msg! st
                          (format #f
                                  "Invalid endpoint URL '~a' (expected http://... or https://...)."
                                  trimmed))))))

(define (tui-apply-provider-preset-session! st name)
        "Switch ST's SESSION model/endpoint/api-key to provider preset NAME
without touching the persisted configuration.  Returns #t on success."
        (let* ((cfg (tui-cfg st))
               (preset (badb-config-resolve-provider cfg name)))
          (if preset
            (let ((ep (assoc-ref preset 'endpoint))
                  (key (assoc-ref preset 'api-key))
                  (m (assoc-ref preset 'model)))
              (when ep (set-tui-cur-endpoint! st ep))
              (set-tui-cur-api-key! st key)
              (when m (set-tui-cur-model! st m))
              (set-tui-cur-model-override?! st #t)
              (tui-refresh-client! st)
              (tui-add-sys-msg! st
                                (format #f
                                        "Switched to provider '~a': model ~a at ~a (session only; 'Set default provider' persists)"
                                        name
                                        (tui-cur-model st)
                                        (tui-cur-endpoint st)))
              #t)
            (tui-add-err-msg! st
                              (format #f "Unknown provider preset '~a'. Use /provider to list presets." name)))))

(define (tui-switch-provider-preset! st name)
        "Switch ST's active model configuration to provider preset NAME and
persist it as the default."
        (let ((cfg (tui-cfg st)))
          (if (badb-config-switch-provider! cfg name)
            (begin
              (set-tui-cur-model! st (badb-config-model-name cfg))
              (set-tui-cur-endpoint! st (badb-config-model-endpoint cfg))
              (set-tui-cur-api-key! st (badb-config-model-api-key cfg))
              (set-tui-cur-model-override?! st #f)
              (tui-refresh-client! st)
              (tui-try-save-config! st)
              (tui-add-sys-msg! st
                                (format #f
                                        "Default provider set to '~a': model ~a at ~a (saved to config)"
                                        name
                                        (tui-cur-model st)
                                        (tui-cur-endpoint st))))
            (tui-add-err-msg! st
                              (format #f "Unknown provider preset '~a'. Use /provider to list presets." name)))))

(define (tui-apply-live-theme! st name)
        "Apply theme NAME to ST live without persisting."
        (let ((th (lookup-theme name)))
          (when th
            (set-tui-ui-theme! st th)
            #t)))

(define*
  (tui-open-theme-picker! st #:optional (parent-menu #f))
  "Open the live-preview theme picker menu on ST."
  (let
      ((cur-name
         (or (badb-config-ui-theme (tui-cfg st)) (theme-name (tui-ui-theme st)))))
    (tui-set-active-menu! st
                          (make-theme-preview-menu cur-name
                                                   (lambda (n)
                                                     (tui-apply-live-theme! st n))
                                                   #:parent
                                                   parent-menu
                                                   #:back-action
                                                   (and (not parent-menu) 'back-to-slash)))))

(define (handle-config-cmd! st arg)
        (let*
            ((cfg (tui-cfg st)) (tokens (split-words arg))
             (subcmd
               (if (null? tokens)
                 "show"
                 (car tokens)))
             (rest
               (if (null? tokens)
                 '()
                 (cdr tokens))))
          (string-case
            (if (string-null? arg)
              ""
              subcmd)
            (""
             (tui-set-active-menu! st
                                   (make-menu "Configuration"
                                              (config-menu-items-for-state cfg
                                                                           (tui-cur-model st)
                                                                           (tui-cur-endpoint st)
                                                                           (tui-policy st))
                                              #:back-action
                                              'back-to-slash)))
            ("show"
             (tui-add-sys-msg! st
                               (format-config-summary cfg
                                                      (tui-cur-model st)
                                                      (tui-cur-endpoint st)
                                                      (tui-cur-journal-path st)
                                                      #:policy
                                                      (tui-policy st))))
            ("reload"
             (catch #t
               (lambda ()
                 (let ((new-cfg (load-config)))
                   (set-tui-cfg! st new-cfg)
                   (unless (tui-cur-model-override? st)
                     (set-tui-cur-model! st (badb-config-model-name new-cfg))
                     (set-tui-cur-endpoint! st (badb-config-model-endpoint new-cfg)))
                   (set-tui-cur-api-key! st
                                         (or (tui-initial-api-key st)
                                             (getenv "BADB_API_KEY")
                                             (getenv "OPENAI_API_KEY")
                                             (badb-config-model-api-key new-cfg)))
                   (tui-refresh-client! st)
                   (let ((new-mcp (make-mcp-manager new-cfg)))
                     (set-tui-mcp-mgr! st new-mcp)
                     (module-define! (tui-repl-mod st) 'cfg new-cfg)
                     (module-define! (tui-repl-mod st) 'mcp-mgr new-mcp))
                   (tui-add-sys-msg! st "Configuration reloaded from disk successfully.")))
               (lambda (k . a)
                 (tui-add-err-msg! st (format #f "Failed to reload config: ~a ~s" k a)))))
            ("save"
             (catch #t
               (lambda ()
                 (save-local-config! cfg)
                 (tui-add-sys-msg! st
                                   (format #f "Configuration saved to ~a" (default-local-config-path))))
               (lambda (k . a)
                 (tui-add-err-msg! st (format #f "Failed to save config: ~a ~s" k a)))))
            ("set"
             (if (< (length rest) 2)
               (tui-add-err-msg! st "Usage: /config set <model|endpoint|temperature> <value>")
               (let ((prop (car rest)) (val (cadr rest)))
                 (string-case prop
                              ("model" (set-tui-cur-model! st val)
                               (set-tui-cur-model-override?! st #f)
                               (badb-config-set-model-name! cfg val)
                               (tui-refresh-client! st)
                               (tui-try-save-config! st)
                               (tui-add-sys-msg! st (format #f "Default model set to '~a' and saved." val)))
                              ("endpoint" (tui-set-endpoint-url! st val "Default endpoint set to '~a' and saved." #:persist? #t))
                              ("temperature"
                               (let ((temp (string->number val)))
                                 (if (and temp (number? temp))
                                   (begin
                                     (badb-config-set-model-temperature! cfg temp)
                                     (tui-try-save-config! st)
                                     (tui-add-sys-msg! st (format #f "Temperature set to ~a and saved." temp)))
                                   (tui-add-err-msg! st "Invalid temperature: must be a number."))))
                              (else (tui-add-err-msg! st (format #f "Unknown config property: ~a" prop)))))))
            (else
              (tui-add-err-msg! st
                                (format #f
                                        "Unknown /config subcommand '~a'. Valid: show, reload, save, set"
                                        subcmd))))))

(define (handle-guardrail-cmd! st arg)
        (let
            ((trimmed (string-trim-both arg)) (policy (tui-policy st)))
          (if (string-null? trimmed)
            (tui-add-sys-msg! st (format-guardrail-status policy))
            (let ((sym (string->symbol trimmed)))
              (if
                  (member sym '(disabled permissive cautious strict paranoid))
                (begin (set-guardrail-policy-level! policy sym)
                       (tui-add-sys-msg! st (format #f "Guardrail policy level set to '~a'." sym)))
                (tui-add-err-msg! st
                                  "Valid levels: disabled, permissive, cautious, strict, paranoid"))))))

(define (handle-provider-cmd! st arg)
        (let ((trimmed (string-trim-both arg)))
          (if (string-null? trimmed)
            (tui-add-sys-msg! st
                              (format-provider-presets
                                (badb-config-providers (tui-cfg st))
                                (tui-cur-endpoint st)))
            (tui-switch-provider-preset! st trimmed))))

(define (handle-models-cmd! st)
        (call-with-values
          (lambda ()
            (fetch-live-models (tui-client st)))
          (lambda (ids err)
            (if (pair? ids)
              (tui-add-sys-msg! st
                                (format #f
                                        "Models on ~a:\n~a"
                                        (tui-cur-endpoint st)
                                        (string-join
                                          (map
                                            (lambda (id)
                                              (if
                                                  (and (string? (tui-cur-model st)) (string=? id (tui-cur-model st)))
                                                (format #f "• ~a (active)" id)
                                                (format #f "• ~a" id)))
                                            ids)
                                          "\n")))
              (tui-add-err-msg! st (format #f "Failed to list models: ~a" err))))))

(define (handle-theme-cmd! st arg)
        (let ((name (string-trim-both arg)))
          (cond
            ((string-null? name) (tui-open-theme-picker! st))
            ((lookup-theme name) =>
                                 (lambda (th)
                                   (badb-config-set-ui-theme! (tui-cfg st) name)
                                   (set-tui-ui-theme! st th)
                                   (tui-try-save-config! st)
                                   (tui-add-sys-msg! st (format #f "UI theme set to '~a' and saved." name))))
            (else
              (tui-add-err-msg! st
                                (format #f
                                        "Unknown theme '~a'. /theme alone opens the picker with all ~a themes."
                                        name
                                        (length (all-theme-names))))))))

(define*
  (handle-resume-cmd! st _arg #:optional (parent-menu #f))
  (let
      ((items (session-resurrection-menu-items (default-sessions-dir))))
    (if (null? items)
      (tui-add-sys-msg! st
                        "No saved sessions found. A session file is written after every chat turn.")
      (tui-set-active-menu! st
                            (make-menu "Resume Session"
                                       items
                                       #:parent
                                       parent-menu
                                       #:back-action
                                       (and (not parent-menu) 'back-to-slash))))))

(define (handle-compact-cmd! st _arg)
        (let*
            ((orig-tokens (estimate-conversation-tokens (tui-llm-history st)))
             (orig-count (length (tui-llm-history st)))
             (compacted (compact-messages (tui-compactor st) (tui-llm-history st)))
             (new-tokens (estimate-conversation-tokens compacted))
             (new-count (length compacted)))
          (set-tui-llm-history! st compacted)
          (tui-add-sys-msg! st
                            (format #f
                                    "Conversation context compacted:\n• Messages: ~a -> ~a\n• Estimated tokens: ~a -> ~a"
                                    orig-count
                                    new-count
                                    orig-tokens
                                    new-tokens))))

(define
  (checkpoint-conversation-path st checkpoint)
  (format #f
          "~a/~a.conversation.jsonl"
          (rollback-manager-storage-dir (tui-rollback-mgr st))
          (checkpoint-id checkpoint)))

(define
  (save-checkpoint-conversation! st checkpoint)
  (persist-session-file!
    (checkpoint-conversation-path st checkpoint)
    (tui-llm-history st)))

(define
  (restore-checkpoint-conversation! st checkpoint-id)
  (let
      ((checkpoint (get-checkpoint (tui-rollback-mgr st) checkpoint-id)))
    (and checkpoint
         (let*
             ((path (checkpoint-conversation-path st checkpoint))
              (history (load-session-file path)))
           (and (file-exists? path)
                (pair? history)
                (equal? (assoc-ref (car history) 'role) "system")
                history)))))

(define (handle-replay-cmd! st arg)
        (let*
            ((checkpoint-id (string-trim-both arg))
             (history
               (and (not (string-null? checkpoint-id))
                    (restore-checkpoint-conversation! st checkpoint-id))))
          (if history
            (let
                ((result (rollback-to-checkpoint! (tui-rollback-mgr st) checkpoint-id)))
              (if
                  (equal? (assoc-ref result 'status) "rolled_back")
                (begin (set-tui-llm-history! st history)
                       (persist-session-file! (tui-session-file st) history)
                       (set-tui-ctx-cache-key! st #f)
                       (set-tui-messages! st '())
                       (tui-add-sys-msg! st
                                         (format #f
                                                 "Replayed checkpoint ~a (~a)."
                                                 checkpoint-id
                                                 (assoc-ref result 'description))))
                (tui-add-err-msg! st (format #f "Replay failed: ~a" (assoc-ref result 'error)))))
            (tui-add-err-msg! st
                              "Replay needs a saved checkpoint ID. Use /checkpoint first; /journal lists checkpoint IDs."))))

(define (handle-export-cmd! st arg)
        "Export the conversation transcript as pretty Markdown to PATH (ARG),
or a timestamped badb-conversation-*.md in the startup directory."
        (report-dump-result! st "Conversation"
                             (export-conversation-markdown! (tui-messages st) arg)))

(define (handle-fork-cmd! st arg)
        (let
            ((requested (string-trim-both arg)) (rb (tui-rollback-mgr st)))
          (if (string-null? requested)
            (let
                ((fork (create-checkpoint! rb "Conversation fork")))
              (if (save-checkpoint-conversation! st fork)
                (tui-add-sys-msg! st
                                  (format #f "Fork point saved as checkpoint ~a." (checkpoint-id fork)))
                (tui-add-err-msg! st
                                  "Fork point created, but its conversation snapshot could not be saved.")))
            (let
                ((restored (restore-checkpoint-conversation! st requested)))
              (if restored
                (let
                    ((result (rollback-to-checkpoint! rb requested)))
                  (if
                      (equal? (assoc-ref result 'status) "rolled_back")
                    (begin (set-tui-llm-history! st restored)
                           (set-tui-ctx-cache-key! st #f)
                           (set-tui-messages! st '())
                           (let
                               ((fork (create-checkpoint! rb (format #f "Fork of ~a" requested))))
                             (if (save-checkpoint-conversation! st fork)
                               (begin
                                 (persist-session-file! (tui-session-file st) restored)
                                 (tui-add-sys-msg! st
                                                   (format #f "Forked checkpoint ~a as ~a." requested (checkpoint-id fork))))
                               (tui-add-err-msg! st
                                                 "Fork checkpoint created, but its conversation snapshot could not be saved."))))
                    (tui-add-err-msg! st (format #f "Fork failed: ~a" (assoc-ref result 'error)))))
                (tui-add-err-msg! st
                                  "Fork checkpoint has no saved conversation. Use /checkpoint to create replayable checkpoints."))))))

(define (handle-checkpoint-cmd! st arg)
        (let*
            ((desc
               (if (string-null? (string-trim-both arg))
                 "User manual checkpoint"
                 (string-trim-both arg)))
             (chkpt (create-checkpoint! (tui-rollback-mgr st) desc)))
          (unless (save-checkpoint-conversation! st chkpt)
            (tui-add-err-msg! st
                              "Checkpoint created, but the conversation snapshot could not be saved."))
          (let* ((f-data (checkpoint-files chkpt))
                 (r-data (checkpoint-registry-state chkpt))
                 (f-cnt (if (hamt? f-data) (hamt-size f-data) (length f-data)))
                 (r-cnt (if (hamt? r-data) (hamt-size r-data) (length r-data))))
            (tui-add-sys-msg! st
                              (format #f
                                      "Created checkpoint '~a' (~a).\nFiles recorded: ~a, Registry entries: ~a."
                                      (checkpoint-id chkpt)
                                      (checkpoint-description chkpt)
                                      f-cnt
                                      r-cnt)))))

(define (handle-rollback-cmd! st arg)
        (let*
            ((trimmed (string-trim-both arg))
             (res
               (if (string-null? trimmed)
                 (rollback-latest! (tui-rollback-mgr st))
                 (rollback-to-checkpoint! (tui-rollback-mgr st) trimmed))))
          (if
              (equal? (assoc-ref res 'status) "rolled_back")
            (tui-add-sys-msg! st
                              (format #f
                                      "Successfully rolled back to checkpoint '~a' (~a).\nRestored ~a file(s), removed ~a new file(s)."
                                      (assoc-ref res 'checkpoint-id)
                                      (assoc-ref res 'description)
                                      (length (assoc-ref res 'restored-files))
                                      (length (assoc-ref res 'removed-files))))
            (tui-add-err-msg! st (format #f "Rollback failed: ~a" (assoc-ref res 'error))))))

(define (tui-state->debug-alist st)
        `((ui-theme . ,(tui-ui-theme st))
          (cur-endpoint . ,(tui-cur-endpoint st))
          (cur-model . ,(tui-cur-model st))
          (cur-api-key . ,(let ((k (tui-cur-api-key st)))
                            (if (and (string? k) (not (string-null? k)))
                              "***REDACTED***"
                              #f)))
          (cur-journal-path . ,(tui-cur-journal-path st))
          (session-file . ,(tui-session-file st))
          (session-prompt-tokens . ,(tui-session-prompt-tokens st))
          (session-completion-tokens . ,(tui-session-completion-tokens st))
          (session-estimated-tokens . ,(tui-session-estimated-tokens st))
          (session-turns . ,(tui-session-turns st))
          (prompt-mode . ,(tui-prompt-mode st))
          (input-buffer . ,(tui-input-buffer st))
          (cursor-pos . ,(tui-cursor-pos st))
          (scroll-offset . ,(tui-scroll-offset st))
          (max-scroll-seen . ,(tui-max-scroll-seen st))
          (status-text . ,(tui-status-text st))
          (msgsel-index . ,(tui-msgsel-index st))
          (active-todo-list . ,(tui-active-todo-list st))
          (agent-running? . ,(tui-agent-running? st))
          (interrupt-requested? . ,(tui-interrupt-requested? st))
          (force-stop-requested? . ,(tui-force-stop-requested? st))
          (context-limit-discovered? . ,(tui-context-limit-discovered? st))))

(define (redact-api-keys obj)
        "Return a copy of OBJ with every (api-key VALUE) entry whose value is
a non-empty string replaced by (api-key \"***REDACTED***\"). Walks alists
recursively so provider catalogs nested under options are covered. Handles
both dotted (api-key . \"v\") and list (api-key \"v\") value forms, mirroring
get-prop's single-entry unwrapping."
        (define (redactable? pair)
                (and (pair? pair)
                     (let ((k (car pair)))
                       (and (or (eq? k 'api-key) (equal? k "api-key"))
                            (let ((v (cdr pair)))
                              (let ((val (if (and (pair? v) (null? (cdr v))) (car v) v)))
                                (and (string? val) (not (string-null? val)))))))))
        (cond
          ((not (pair? obj)) obj)
          ((redactable? (car obj))
            (cons (list (caar obj) "***REDACTED***")
                  (redact-api-keys (cdr obj))))
          (else
            (cons (if (pair? (car obj))
                    (redact-api-keys (car obj))
                    (car obj))
                  (redact-api-keys (cdr obj))))))

(define (api-key-entry-value pair)
        "Return the non-empty string value carried by an (api-key ...)
entry PAIR, or #f. Handles both dotted (api-key . \"v\") and list
(api-key \"v\") forms, mirroring redact-api-keys' unwrapping."
        (and (pair? pair)
             (let ((k (car pair)))
               (and (or (eq? k 'api-key) (equal? k "api-key"))
                    (let*
                        ((v (cdr pair))
                         (val
                           (if (and (pair? v) (null? (cdr v)))
                             (car v)
                             v)))
                      (and (string? val) (not (string-null? val)) val))))))

(define (collect-api-key-secrets obj)
        "Return every non-empty api-key string value nested in alist OBJ."
        (cond
          ((not (pair? obj)) '())
          (else
            (let ((direct (api-key-entry-value (car obj))))
              (append
                (if direct
                  (list direct)
                  (collect-api-key-secrets (car obj)))
                (collect-api-key-secrets (cdr obj)))))))

(define (collect-config-secrets cfg)
        "Return the list of secret strings configured in CFG: the top-level
model api-key plus every provider api-key nested under options."
        (if (badb-config? cfg)
          (let
              ((model-key (badb-config-model-api-key cfg)))
            (append
              (if
                  (and (string? model-key) (not (string-null? model-key)))
                (list model-key)
                '())
              (collect-api-key-secrets (badb-config-options cfg))))
          '()))

(define (tui-config->debug-alist cfg)
        (if (badb-config? cfg)
          `((model-name . ,(badb-config-model-name cfg))
            (model-endpoint . ,(badb-config-model-endpoint cfg))
            (model-api-key . ,(let ((k (badb-config-model-api-key cfg)))
                                (if (and (string? k) (not (string-null? k)))
                                  "***REDACTED***"
                                  #f)))
            (model-temperature . ,(badb-config-model-temperature cfg))
            (model-max-tokens . ,(badb-config-model-max-tokens cfg))
            (journal-path . ,(badb-config-journal-path cfg))
            (ui-theme . ,(badb-config-ui-theme cfg))
            (synthesis-model . ,(badb-config-synthesis-model cfg))
            (source-path . ,(badb-config-source-path cfg))
            ;; Options can embed provider api-keys (e.g. (providers
            ;; (mistral (api-key ...)))); redact them before dumping.
            (options . ,(redact-api-keys (badb-config-options cfg))))
          #f))

(define (report-dump-result! st label res)
        (if (eq? (car res) 'ok)
          (tui-add-sys-msg! st (format #f "~a dumped to ~a" label (cdr res)))
          (tui-add-err-msg! st (cdr res))))

(define (handle-debug-cmd! st arg)
        (let*
            ((trimmed (string-trim-both (or arg "")))
             (space-pos (string-index trimmed #\space))
             (sub
               (if space-pos
                 (substring trimmed 0 space-pos)
                 trimmed))
             (rest-arg
               (if space-pos
                 (string-trim-both (substring trimmed (+ space-pos 1)))
                 ""))
             (secrets (collect-config-secrets (tui-cfg st))))
          (string-case sub
                       (""
                        (tui-set-active-menu! st
                                              (make-menu "Debug" (debug-menu-items) #:back-action 'back-to-slash)))
                       ("help" (tui-add-sys-msg! st (debug-help-text)))
                       ("dump-chat"
                        (report-dump-result! st
                                             "Conversation"
                                             (dump-chat-transcript! (tui-messages st)
                                                                    format-conversation-transcript
                                                                    rest-arg
                                                                    #:secrets
                                                                    secrets)))
                       ("dump-trajectory"
                        (report-dump-result! st
                                             "Trajectory"
                                             (dump-raw-trajectory! (tui-llm-history st)
                                                                   rest-arg
                                                                   #:metadata
                                                                   `((model . ,(tui-cur-model st))
                                                                     (endpoint . ,(tui-cur-endpoint st))
                                                                     (turns . ,(tui-session-turns st)))
                                                                   #:secrets
                                                                   secrets)))
                       ("dump-state"
                        (let
                            ((snap
                               (build-full-state-snapshot #:state-alist
                                                          (tui-state->debug-alist st)
                                                          #:config-alist
                                                          (tui-config->debug-alist (tui-cfg st))
                                                          #:registry
                                                          (tui-reg st)
                                                          #:journal
                                                          (tui-jrn st)
                                                          #:llm-history
                                                          (tui-llm-history st)
                                                          #:messages
                                                          (tui-messages st)
                                                          #:secrets
                                                          secrets)))
                          (report-dump-result! st "Full state" (dump-full-state! snap rest-arg))))
                       ("runtime-info" (tui-add-sys-msg! st (format-guile-runtime-info)))
                       ("gc" (tui-add-sys-msg! st (run-guile-gc!)))
                       ("toggle-log" (tui-add-sys-msg! st (cdr (toggle-debug-logging!))))
                       ("error-log"
                        (let
                            ((n (or (and (not (string-null? rest-arg)) (string->number rest-arg)) 25)))
                          (tui-add-sys-msg! st (read-error-log-tail (default-error-log-path) n))))
                       (else
                         (tui-add-err-msg! st
                                           (format #f "Unknown /debug subcommand: ~a\n~a" sub (debug-help-text)))))))

(define (handle-geis-cmd! st arg hooks)
        (let*
            ((cfg (tui-cfg st)) (jrn (tui-jrn st))
             (reg (tui-reg st))
             (nref (tui-nref st))
             (stdscr (tui-stdscr st))
             (getch (and nref (nref 'getch)))
             (beep (nref 'beep))
             (trimmed (string-trim-both arg))
             (space-pos (string-index trimmed #\space))
             (sub
               (if space-pos
                 (substring trimmed 0 space-pos)
                 trimmed))
             (rest-arg
               (if space-pos
                 (string-trim-both (substring trimmed (+ space-pos 1)))
                 ""))
             (format-geis-help-text (assq-ref hooks 'format-geis-help-text))
             (show-geis-bindings-uplot! (assq-ref hooks 'show-geis-bindings-uplot!))
             (add-sys!
               (lambda (m)
                 (tui-add-sys-msg! st m)))
             (add-err!
               (lambda (m)
                 (tui-add-err-msg! st m))))
          (cond
            ((or (string-null? trimmed)
                 (string=? sub "manager")
                 (string=? sub "user")
                 (string=? sub "project"))
              (handle-geasa-manager-cmd! st
                                         (if (string=? sub "project")
                                           "project"
                                           "user")))
            ((string=? sub "help")
              (tui-add-sys-msg! st
                                (if format-geis-help-text
                                  (format-geis-help-text)
                                  "")))
            ((string=? sub "bindings")
              (when show-geis-bindings-uplot!
                (show-geis-bindings-uplot! stdscr
                                           jrn
                                           (lambda ()
                                             (getch stdscr))))
              (tui-add-sys-msg! st (format-geis-bindings-graph jrn reg)))
            ((string=? sub "add")
              (if (string-null? rest-arg)
                (tui-add-sys-msg! st
                                  "Usage: /geis add <feature description>\nExample: /geis add retrieval for the numpy docs")
                (let
                    ((user-line (format #f "/geis add ~a" rest-arg)))
                  (tui-record-history! st user-line 'chat)
                  (tui-add-user-msg! st user-line)
                  (set-tui-status-text! st "SYNTHESIZING...")
                  (set-tui-current-run-id! st (+ (tui-current-run-id st) 1))
                  (set-tui-force-stop-requested?! st #f)
                  (set-tui-urgent-steer-requested?! st #f)
                  (tui-render! st)
                  (set-tui-agent-thread! st
                                         (call-with-new-thread
                                           (lambda ()
                                             (catch #t
                                               (lambda ()
                                                 (catch #t
                                                   (lambda ()
                                                     (geis-capture-pending-prompt! rest-arg (build-geis-add-prompt rest-arg)))
                                                   (lambda _
                                                     #f))
                                                 (tui-execute-chat-stream! st
                                                                           (build-geis-add-prompt rest-arg)
                                                                           (lambda (pair)
                                                                             (tui-handle-command! st pair hooks)))
                                                 (beep))
                                               (lambda (key . args)
                                                 (tui-add-err-msg! st (format #f "Geis synthesis error (~a): ~s" key args))
                                                 (set-tui-status-text! st "READY")
                                                 (tui-render! st)))))))))
            ((string=? sub "model")
              (call-with-values
                (lambda () (parse-default-flag-arg rest-arg))
                (lambda (persist? new-model)
                  (if (string-null? new-model)
                    (let
                        ((session-model (tui-cur-synthesis-model st))
                         (configured (badb-config-synthesis-model cfg #f)))
                      (tui-add-sys-msg! st
                                        (cond
                                          (session-model
                                            (format #f
                                                    "Geis synthesis model: ~a (session override; default ~a)\nUsage: /geis model [--default] [NAME]"
                                                    session-model
                                                    (or configured "auto")))
                                          (configured
                                            (format #f
                                                    "Geis synthesis model: ~a (configured in .badb/config.scm)\nUsage: /geis model [--default] [NAME]"
                                                    configured))
                                          (else
                                            (format #f
                                                    "Geis synthesis model: ~a (default)\nUsage: /geis model [--default] [NAME]"
                                                    (badb-config-synthesis-model cfg))))))
                    (if persist?
                      (begin
                        (badb-config-set-synthesis-model! cfg new-model)
                        (set-tui-cur-synthesis-model! st #f)
                        (tui-try-save-config! st)
                        (tui-add-sys-msg! st
                                          (format #f "Default Geis synthesis model set to: ~a (saved to config)" new-model)))
                      (begin
                        (set-tui-cur-synthesis-model! st new-model)
                        (tui-add-sys-msg! st
                                          (format #f
                                                  "Geis synthesis model set to: ~a (session only; /geis model --default NAME persists)"
                                                  new-model))))))))
            ((string=? sub "list") (tui-add-sys-msg! st (spec-tool-status)))
            ((string=? sub "status")
              (tui-add-sys-msg! st
                                (apply spec-tool-status
                                       (if (string-null? rest-arg)
                                         '()
                                         (list rest-arg)))))
            ((string=? sub "verify")
              (if (string-null? rest-arg)
                (tui-add-sys-msg! st "Usage: /geis verify <feature-id>")
                (tui-add-sys-msg! st (spec-tool-verify rest-arg))))
            ((string=? sub "bootstrap") (execute-geis-bootstrap! add-sys! add-err!))
            ((string=? sub "onboard") (execute-geis-onboard! reg add-sys! add-err!))
            ((string=? sub "distill") (execute-geis-distill! rest-arg add-sys! add-err!))
            ((string=? sub "synthesize")
              (if (string-null? rest-arg)
                (tui-add-sys-msg! st
                                  "Usage: /geis synthesize <feature-id> [target-path] [spec-path]")
                (let*
                    ((parts
                       (filter
                         (lambda (s)
                           (not (string-null? s)))
                         (string-split rest-arg #\space)))
                     (fid (car parts))
                     (target-p (and (pair? (cdr parts)) (cadr parts)))
                     (spec-p (and (pair? (cdr parts)) (pair? (cddr parts)) (caddr parts))))
                  (set-tui-status-text! st "SYNTHESIZING...")
                  (tui-render! st)
                  (catch #t
                    (lambda ()
                      (let*
                          ((synth-mod
                             (false-if-exception (resolve-module '(geasa runtimes-synthesis plugin))))
                           (synth-fn
                             (and synth-mod (module-ref synth-mod 'run-synthesis-workflow #f)))
                           (resolve-role
                             (and synth-mod (module-ref synth-mod 'resolve-synthesis-role #f)))
                           (env-alist
                             (and synth-mod (module-ref synth-mod 'synthesis-env-alist #f)))
                           (role
                             (and resolve-role
                                  (catch #t
                                    (lambda () (resolve-role cfg))
                                    (lambda _ #f))))
                           (eff-provider
                             (or (tui-cur-synthesis-provider st)
                                 (and role (assoc-ref role 'provider))))
                           (preset
                             (and eff-provider (badb-config-get-provider cfg eff-provider)))
                           (eff-model
                             (or (tui-cur-synthesis-model st)
                                 (and role (assoc-ref role 'model))))
                           (eff-endpoint
                             (or (and preset (get-prop preset 'endpoint #f))
                                 (and role (assoc-ref role 'endpoint))))
                           (eff-key
                             (or (and preset (get-prop preset 'api-key #f))
                                 (and role (assoc-ref role 'api-key))))
                           (eff-env
                             (if (and env-alist role)
                               (env-alist
                                 `((endpoint . ,eff-endpoint) (api-key . ,eff-key)))
                               '()))
                           (res (synth-fn fid
                                          #:target-path target-p
                                          #:spec-path spec-p
                                          #:model eff-model
                                          #:persona (and role (assoc-ref role 'persona-text))
                                          #:llm-endpoint eff-endpoint
                                          #:llm-api-key eff-key
                                          #:env eff-env))
                           (status (assoc-ref res 'status))
                           (wf-result (assoc-ref res 'result)))
                        (if (eq? status 'passed)
                          (tui-add-sys-msg! st
                                            (format #f
                                                    "Geis synthesis passed for '~a'!\n~a"
                                                    fid
                                                    (if wf-result
                                                      (scm->json-string wf-result)
                                                      (or (assoc-ref res 'stdout) ""))))
                          (tui-add-err-msg! st
                                            (format #f
                                                    "Geis synthesis ~a for '~a'.\n~a\n~a"
                                                    status
                                                    fid
                                                    (or (assoc-ref res 'error) "")
                                                    (or (assoc-ref res 'stderr) ""))))))
                    (lambda (k . a)
                      (tui-add-err-msg! st (format #f "Geis synthesis error (~a): ~s" k a))))
                  (set-tui-status-text! st "READY"))))
            (else
              (tui-add-err-msg! st
                                (format #f
                                        "Unknown /geis subcommand '~a'. Type /geis help for available commands."
                                        sub))))))

(define (tui-resume-session-file! st path)
        "Load persisted session JSONL PATH and restore ST's history and transcript."
        (let*
            ((loaded (load-session-file path))
             (turn-count
               (length
                 (filter
                   (lambda (m)
                     (not (string=? (assoc-ref m 'role) "system")))
                   loaded))))
          (if (null? loaded)
            (tui-add-err-msg! st
                              (format #f "Session file ~a is empty or unreadable." (basename path)))
            (let*
                ((meta (session-file-metadata path))
                 (title (or (read-session-title path) (assoc-ref meta 'title))))
              (set-tui-llm-history! st loaded)
              (set-tui-messages! st (session-turns->transcript-messages loaded))
              (set-tui-chat-title! st title)
              (set-tui-ctx-cache-key! st #f)
              (set-tui-scroll-offset! st 0)
              (tui-add-sys-msg! st
                                (format #f
                                        "Resumed chat ~a (~a turns)"
                                        (or title (truncate-string (basename path) %session-filename-max-length))
                                        turn-count))))))

(define (tui-apply-menu-selection! st item hooks)
        "Apply the action data carried by menu ITEM on ST."
        (let
            ((prev-menu (tui-active-menu st))
             (action (menu-item-action item))
             (cfg (tui-cfg st)))
          (define (push-sub! title items)
                  (tui-set-active-menu! st
                                        (if prev-menu
                                          (menu-push prev-menu title items)
                                          (make-menu title items))))
          (tui-clear-overlay! st)
          (cond
            ((symbol? action)
              (case action
                ((menu-back)
                  (let
                      ((parent (and prev-menu (menu-pop prev-menu))))
                    (when parent
                      (tui-set-active-menu! st parent)
                      (menu-trigger-highlight! parent))))
                ((back-to-slash) (tui-clear-overlay! st)
                                 (set-tui-prompt-mode! st 'slash)
                                 (set-tui-input-buffer! st "")
                                 (set-tui-cursor-pos! st 0)
                                 (set-tui-selector-index! st 0))
                ((open-config-menu)
                  (push-sub! "Configuration"
                             (config-menu-items-for-state cfg
                                                          (tui-cur-model st)
                                                          (tui-cur-endpoint st)
                                                          (tui-policy st))))
                ((open-debug-menu)
                  (push-sub! "Debug" (debug-menu-items)))
                ((open-model-menu)
                  (push-sub! "Model"
                             (build-live-or-recorded-model-menu-items (tui-client st) cfg (tui-cur-model st))))
                ((open-default-model-menu)
                  (push-sub! "Default Model"
                             (append
                               (build-default-model-menu-items
                                 (delete-duplicates
                                   (cons (tui-cur-model st) (config-recorded-models cfg))
                                   equal?)
                                 (badb-config-model-name cfg))
                               (list (cons (cons "Type a model name manually"
                                                 "Enter the default model name")
                                           'prefill-default-model)))))
                ((open-default-provider-menu)
                  (push-sub! "Default Provider" (default-provider-menu-items cfg)))
                ((open-endpoint-menu)
                  (push-sub! "Endpoint" (endpoint-menu-items-for-config cfg)))
                ((open-provider-menu)
                  (push-sub! "Provider" (provider-menu-items cfg (tui-cur-endpoint st))))
                ((open-synthesizer-menu)
                  (push-sub! "Synthesiser" (synthesizer-config-menu-items cfg)))
                ((open-synth-provider-menu)
                  (push-sub! "Synthesis Provider" (synthesizer-provider-menu-items cfg)))
                ((open-synth-model-menu)
                  (push-sub! "Synthesis Model"
                             (synthesizer-model-menu-items
                               cfg
                               #f
                               (or (tui-cur-synthesis-model st)
                                   (badb-config-synthesis-model cfg)))))
                ((open-default-synth-model-menu)
                  (push-sub! "Default Synthesis Model" (default-synth-model-menu-items cfg)))
                ((open-default-synth-provider-menu)
                  (push-sub! "Default Synthesis Provider" (default-synth-provider-menu-items cfg)))
                ((open-theme-menu) (tui-open-theme-picker! st prev-menu))
                ((open-guardrail-menu) (push-sub! "Guardrail" (guardrail-menu-items)))
                ((open-keymap-menu)
                  (push-sub! "Keybindings" (keymap->menu-items (tui-active-keymap st))))
                ((open-resume-menu) (handle-resume-cmd! st "" prev-menu))
                ((prefill-model) (tui-prefill-input! st "/model "))
                ((prefill-default-model) (tui-prefill-input! st "/model --default "))
                ((prefill-endpoint) (tui-prefill-input! st "/endpoint "))
                ((prefill-temperature) (tui-prefill-input! st "/config set temperature "))
                ((prefill-synth-model) (tui-prefill-input! st "/geis model "))
                ((config-reload) (handle-config-cmd! st "reload"))
                ((config-save) (handle-config-cmd! st "save"))
                (else (tui-add-err-msg! st (format #f "Unknown menu action: ~a" action)))))
            ((and (pair? action) (eq? (car action) 'set-model))
              (let ((m (cdr action)))
                (set-tui-cur-model! st m)
                (set-tui-cur-model-override?! st #t)
                (tui-refresh-client! st)
                (tui-add-sys-msg! st
                                  (format #f
                                          "Model switched to: ~a (session only; use 'Set default model' to persist)"
                                          m))))
            ((and (pair? action) (eq? (car action) 'set-default-model))
              (let ((m (cdr action)))
                (set-tui-cur-model! st m)
                (set-tui-cur-model-override?! st #f)
                (badb-config-set-model-name! cfg m)
                (tui-refresh-client! st)
                (tui-try-save-config! st)
                (tui-add-sys-msg! st (format #f "Default model set to: ~a (saved to config)" m))))
            ((and (pair? action) (eq? (car action) 'switch-provider))
              (tui-apply-provider-preset-session! st (cdr action)))
            ((and (pair? action) (eq? (car action) 'set-default-provider))
              (tui-switch-provider-preset! st (cdr action)))
            ((and (pair? action) (eq? (car action) 'set-synth-provider))
              (let ((prov (cdr action)))
                (set-tui-cur-synthesis-provider! st prov)
                (tui-add-sys-msg! st
                                  (if prov
                                    (format #f "Synthesis provider set to '~a' (session only; 'Set default synthesis provider' persists)." prov)
                                    "Synthesis provider reset to inherit chat provider (session only)."))))
            ((and (pair? action) (eq? (car action) 'set-default-synth-provider))
              (let ((prov (cdr action)))
                (apply-synthesis-provider-config! cfg prov)
                (set-tui-cur-synthesis-provider! st #f)
                (tui-try-save-config! st)
                (tui-add-sys-msg! st
                                  (if prov
                                    (format #f "Default synthesis provider set to '~a' (saved to config)." prov)
                                    "Default synthesis provider reset to inherit chat provider (saved to config)."))))
            ((and (pair? action) (eq? (car action) 'set-synth-model))
              (let ((m (cdr action)))
                (set-tui-cur-synthesis-model! st m)
                (tui-add-sys-msg! st
                                  (format #f "Geis synthesis model set to: ~a (session only; 'Set default synthesis model' persists)" m))))
            ((and (pair? action) (eq? (car action) 'set-default-synth-model))
              (let ((m (cdr action)))
                (badb-config-set-synthesis-model! cfg m)
                (set-tui-cur-synthesis-model! st #f)
                (tui-try-save-config! st)
                (tui-add-sys-msg! st (format #f "Default Geis synthesis model set to: ~a (saved to config)" m))))
            ((and (pair? action) (eq? (car action) 'set-theme))
              (let ((name (cdr action)))
                (badb-config-set-ui-theme! cfg name)
                (tui-apply-live-theme! st name)
                (tui-try-save-config! st)
                (tui-add-sys-msg! st (format #f "UI theme set to '~a' and saved." name))))
            ((and (pair? action) (eq? (car action) 'set-guardrail))
              (handle-guardrail-cmd! st (symbol->string (cdr action))))
            ((and (pair? action) (eq? (car action) 'open-command-category))
              (tui-set-active-menu! st
                                    (open-command-category-menu
                                      (or prev-menu (make-commands-root-menu))
                                      (cdr action))))
            ((and (pair? action) (eq? (car action) 'run-command))
              (tui-handle-command! st (cons (cdr action) "") hooks))
            ((and (pair? action) (eq? (car action) 'debug-action))
              (handle-debug-cmd! st (cdr action)))
            ((and (pair? action) (eq? (car action) 'prefill-command))
              (tui-prefill-input! st (cdr action)))
            ((and (pair? action) (eq? (car action) 'keymap-bind))
              (tui-add-sys-msg! st
                                (format #f
                                        "Keybinding ~a in ~a mode (customize via keymap-bind!)."
                                        (cdr action)
                                        (car action))))
            ((and (pair? action) (eq? (car action) 'resume-session))
              (tui-resume-session-file! st (cdr action)))
            (else (tui-add-err-msg! st "Unsupported menu action.")))))

(define (handle-geasa-manager-cmd! st arg)
        "Open the /geasa manager modal overlay (optionally targeting user or project scope)."
        (let*
            ((trimmed (string-trim-both (or arg "")))
             (scope
               (if (string=? trimmed "project")
                 'project
                 'user)))
          (register-geis-updater-extensions!)
          (tui-push-modal-overlay! st
                                   (make-geis-manager-overlay #:scope scope #:workspace (getcwd)))))

(define (tui-open-notifications-modal! st)
        "Open the /notifications modal overlay."
        (tui-push-modal-overlay! st (make-notifications-modal-overlay)))

(define (tui-open-mcp-modal! st)
        "Open the /mcp manager modal overlay."
        (let ((mgr (tui-mcp-mgr st)))
          (tui-push-modal-overlay!
            st
            (make-mcp-manager-overlay
              #:list-servers (lambda (_scope _ws) (if mgr (mcp-manager-list-servers mgr) '()))
              #:reconnect-server! (lambda (_scope name _ws)
                                    (when mgr
                                      (mcp-manager-stop-server! mgr name)
                                      (mcp-manager-start-server! mgr name)))))))

(define*
  (tui-open-session-browser-modal! st #:optional (active-tab 'sessions))
  "Open the /sessions & /journal modal overlay."
  (tui-push-modal-overlay! st
                           (make-session-browser-overlay #:active-tab
                                                         active-tab
                                                         #:sessions-provider
                                                         (lambda ()
                                                           (recent-session-summaries))
                                                         #:journal
                                                         (tui-jrn st)
                                                         #:rollback-manager
                                                         (tui-rollback-mgr st)
                                                         #:on-resume
                                                         (lambda (sess)
                                                           (let ((p (assoc-ref sess 'path)))
                                                             (when (and (string? p) (file-exists? p)) (tui-resume-session-file! st p)))))))

(define (collect-memory-entries)
        "Scan project (.badb/memories/) and user (~/.config/badb/memories/) markdown files."
        (let* ((clean? (equal? (getenv "BADB_CLEAN") "1"))
               (home (or (getenv "HOME") ""))
               (xdg (getenv "XDG_CONFIG_HOME"))
               (user-dir (if (and xdg (not (string-null? xdg)))
                           (string-append xdg "/badb/memories")
                           (string-append home "/.config/badb/memories")))
               (dirs (if clean?
                       '()
                       (list (cons "project" (string-append (getcwd) "/.badb/memories"))
                             (cons "user" user-dir))))
               (read-dir
                 (lambda (scope dir)
                   (if (not (file-exists? dir))
                     '()
                     (let ((files (sort (or (scandir dir (lambda (f) (string-suffix? ".md" f))) '()) string<?)))
                       (filter-map
                         (lambda (f)
                           (let ((p (string-append dir "/" f)))
                             (catch #t
                               (lambda ()
                                 `((name . ,(if (string-suffix? ".md" f)
                                              (substring f 0 (- (string-length f) 3))
                                              f))
                                   (scope . ,scope)
                                   (path . ,p)
                                   (content . ,(file->string p))))
                               (lambda _ #f))))
                         files))))))
          (append-map (lambda (pair) (read-dir (car pair) (cdr pair))) dirs)))

(define (collect-skill-entries reg)
        "Convert <skill> records in REG to knowledge-browser/context-inspector alists."
        (if (not reg)
          '()
          (let ((active-ids (map skill-id (skill-registry-active-skills reg))))
            (map (lambda (sk)
                   (let ((sid (skill-id sk)))
                     `((id . ,sid)
                       (name . ,(or (skill-name sk) sid))
                       (description . ,(or (skill-description sk) ""))
                       (content . ,(or (skill-body sk) (skill-description sk) ""))
                       (path . ,(or (skill-path sk) ""))
                       (enabled? . ,(and (member sid active-ids) #t)))))
                 (skill-registry-list reg)))))

(define*
  (tui-open-context-inspector-modal! st #:optional (active-tab 'budget))
  "Open the /context & /usage modal overlay."
  (let*
      ((comp (tui-compactor st))
       (hist (tui-llm-history st))
       (used (estimate-conversation-tokens hist))
       (total
         (if comp
           (context-compactor-effective-ceiling comp)
           128000))
       (skill-items
         (map
           (lambda (sk)
             `((kind . skill) (name . ,(assoc-ref sk 'name))
               (tokens . ,(quotient (string-length (or (assoc-ref sk 'content) "")) 4))
               (detail . ,(or (assoc-ref sk 'description) (assoc-ref sk 'path) ""))))
           (collect-skill-entries (tui-skill-reg st))))
       (mem-items
         (map
           (lambda (m)
             `((kind . memory) (name . ,(assoc-ref m 'name))
               (tokens . ,(quotient (string-length (or (assoc-ref m 'content) "")) 4))
               (detail . ,(or (assoc-ref m 'content) ""))))
           (collect-memory-entries))))
    (tui-push-modal-overlay! st
                             (make-context-inspector-overlay #:active-tab
                                                             active-tab
                                                             #:budget
                                                             `((total . ,total) (used . ,used) (breakdown . (("history" . ,used))))
                                                             #:items
                                                             (append skill-items mem-items)
                                                             #:usage
                                                             `((prompt-tokens . ,(tui-session-prompt-tokens st))
                                                               (completion-tokens . ,(tui-session-completion-tokens st))
                                                               (cached-tokens . 0)
                                                               (turns . ,(tui-session-turns st)))
                                                             #:on-compact
                                                             (lambda _
                                                               (handle-compact-cmd! st ""))))))

(define (tui-open-agent-monitor-modal! st)
        "Open the /agents live subagent mission control overlay."
        (tui-push-modal-overlay! st
                                 (make-agent-monitor-overlay #:steer-agent!
                                                             subagent-steer-by-id!
                                                             #:stop-agent!
                                                             subagent-cancel-by-id!
                                                             #:list-agents
                                                             (lambda ()
                                                               (map
                                                                 (lambda (lnk)
                                                                   (let ((turns (subagent-link-turn-count lnk)))
                                                                     `((id . ,(subagent-link-child-id lnk))
                                                                       (role . ,(or (subagent-link-label lnk) "subagent"))
                                                                       (status . ,(subagent-link-status lnk))
                                                                       (iteration . ,turns)
                                                                       (iterations . ,turns))))
                                                                 (all-subagent-links)))
                                                             #:get-events
                                                             (lambda (id)
                                                               (map
                                                                 (lambda (ev)
                                                                   (let*
                                                                       ((k (harness-event-kind ev))
                                                                        (p (harness-event-payload ev))
                                                                        (txt
                                                                          (or
                                                                            (and (pair? p)
                                                                                 (or (assq-ref p 'text)
                                                                                     (assq-ref p 'tool)
                                                                                     (assq-ref p 'status)
                                                                                     (assq-ref p 'error)))
                                                                            (format #f "~s" p))))
                                                                     `((kind . ,k)
                                                                       (text .
                                                                             ,(if (string? txt)
                                                                                txt
                                                                                (format #f "~a" txt))))))
                                                                 (harness-event-poll #:source-id id #:limit 16))))))

(define*
  (tui-open-command-palette! st #:optional (hooks '()) (active-tab 'commands))
  "Open the Ctrl+K / /keys fuzzy command palette overlay."
  (let ((km (tui-active-keymap st)))
    (tui-push-modal-overlay! st
                             (make-command-palette-overlay #:active-tab
                                                           active-tab
                                                           #:commands
                                                           (map
                                                             (lambda (p)
                                                               `((label . ,(string-append "/" (car p)))
                                                                 (description . ,(cdr p))
                                                                 (command . ,(car p))))
                                                             %slash-commands)
                                                           #:keybindings
                                                           (map
                                                             (lambda (b)
                                                               (let
                                                                   ((act (symbol->string (assoc-ref b 'action)))
                                                                    (ctx (symbol->string (assoc-ref b 'context))))
                                                                 `((id . ,(string-append ctx ":" act))
                                                                   (key . ,(format-key-spec (assoc-ref b 'key)))
                                                                   (label . ,(format #f "~a (~a)" act ctx))
                                                                   (action . ,act)
                                                                   (context . ,ctx)
                                                                   (description . ,(assoc-ref b 'description)))))
                                                             (keymap-bindings km))
                                                           #:on-execute
                                                           (lambda (cmd-entry)
                                                             (let
                                                                 ((c (or (assoc-ref cmd-entry 'command) (assoc-ref cmd-entry 'label))))
                                                               (when (string? c)
                                                                 (tui-pop-modal-overlay! st)
                                                                 (tui-handle-command! st
                                                                                      (parse-command
                                                                                        (if (string-prefix? "/" c)
                                                                                          c
                                                                                          (string-append "/" c)))
                                                                                      hooks))))
                                                           #:on-rebind
                                                           (lambda (old-b new-key)
                                                             (let*
                                                                 ((colon (and (string? old-b) (string-index old-b #\:)))
                                                                  (ctx-str
                                                                    (cond
                                                                      (colon (substring old-b 0 colon))
                                                                      ((list? old-b) (assoc-ref old-b 'context))
                                                                      (else #f)))
                                                                  (act-str
                                                                    (cond
                                                                      (colon (substring old-b (+ colon 1)))
                                                                      ((list? old-b) (assoc-ref old-b 'action))
                                                                      ((string? old-b) old-b)
                                                                      (else #f)))
                                                                  (act (string->symbol (or act-str "noop")))
                                                                  (ctx (string->symbol (or ctx-str "global"))))
                                                               (keymap-bind! km (parse-key-spec new-key) act #:context ctx)))))))

(define (config-modal-provider-entries cfg)
        "Build Providers & Models tab entries for the /config modal (infrastructure
management only: providers, endpoints, and associated models)."
        (let*
            ((raw-provs
               (if cfg
                 (badb-config-providers cfg)
                 '()))
             (create-entry
               `((key . "create-provider")
                 (label . "+ Create Provider")
                 (action . config-create-provider)
                 (value . "")
                 (description .
                              "Add a new provider preset (endpoint, API key, associated models)")))
             (preset-entries
               (map
                 (lambda (p)
                   (let*
                       ((pname (ensure-string (car p)))
                        (plist
                          (if (list? (cdr p))
                            (cdr p)
                            '()))
                        (ep (ensure-string (or (get-prop plist 'endpoint "") "")))
                        (models
                          (or (get-prop plist 'models #f)
                              (let ((m (get-prop plist 'model #f)))
                                (if m
                                  (list m)
                                  '()))))
                        (mcount
                          (if (list? models)
                            (length models)
                            0)))
                     `((key . ,pname) (label . ,pname)
                       (provider-name . ,pname)
                       (action . config-provider-actions)
                       (value .
                              ,(format #f
                                       "~a (~a model~a)"
                                       ep
                                       mcount
                                       (if (= mcount 1)
                                         ""
                                         "s")))
                       (description .
                                    ,(format #f
                                             "Provider '~a' | Endpoint: ~a | Models: ~a (Space/Enter to manage)"
                                             pname
                                             ep
                                             (if (pair? models)
                                               (string-join (map ensure-string models) ", ")
                                               "none"))))))
                 raw-provs)))
          (cons create-entry preset-entries)))

(define
  (config-modal-guardrail-entries pol allow-missing?)
  "Build guardrail tab entries for the /config modal."
  (list
    `((key . "level") (label . "Guardrail level")
      (value .
             ,(if pol
                (symbol->string (guardrail-policy-level pol))
                "cautious"))
      (choices . ("strict" "cautious" "permissive"))
      (description . "Space/Enter to cycle: strict / cautious / permissive"))
    `((key . "allow-missing-thinking")
      (label . "Allow missing thinking")
      (type . boolean)
      (value . ,(and allow-missing? #t))
      (description . "Space/Enter to toggle whether thinking field may be omitted"))))

(define (config-modal-theme-entries cur-theme)
        "Build theme tab entries for the /config modal."
        (map
          (lambda (tname)
            (let ((tstr (ensure-string tname)))
              `((key . ,tstr) (label . ,tstr)
                (value .
                       ,(if (string-ci=? tstr (ensure-string cur-theme))
                          "active"
                          ""))
                (description .
                             ,(format #f "Highlight to preview ~a; Space/Enter to apply" tstr)))))
          (all-theme-names)))

(define (config-available-geasa)
        "Return sorted list of geis feature-ids available in the environment."
        (let ((seen '()))
          (for-each
            (lambda (root)
              (when (file-exists? root)
                (let
                    ((d
                       (catch #t
                         (lambda ()
                           (opendir root))
                         (lambda _
                           #f))))
                  (when d
                    (let loop
                      ()
                      (let
                          ((entry
                             (catch #t
                               (lambda ()
                                 (readdir d))
                               (lambda _
                                 #f))))
                        (when (and entry (not (eof-object? entry)))
                          (unless (member entry '("." ".."))
                            (let
                                ((manifest (string-append root "/" entry "/manifest.scm")))
                              (when
                                  (and (file-exists? manifest) (not (member entry seen)))
                                (set! seen (cons entry seen)))))
                          (loop))))
                    (closedir d)))))
            (append (geis-bundle-search-path) '(".badb/geasa")))
          (sort seen string<?)))

(define (config-parent-enabled-geasa workspace)
        "Return list of geis feature-ids currently enabled in the parent harness."
        (filter
          (lambda (fid)
            (geis-tui-enabled? fid workspace))
          (config-available-geasa)))

(define (config-available-personas cfg)
        "Return sorted list of available persona IDs (custom + built-in persona-* bundles)."
        (let
            ((custom
               (if cfg
                 (map
                   (lambda (p)
                     (ensure-string (car p)))
                   (badb-config-personas cfg))
                 '()))
             (builtins
               (filter
                 (lambda (fid)
                   (and (string-prefix? "persona-" fid) (not (string=? fid "persona-base"))))
                 (config-available-geasa))))
          (delete-duplicates (append custom builtins) string=?)))

(define (agent-external-command cfg aname)
        "Return the external command string for agent ANAME in CFG when ANAME
is configured as a non-badb agent, or #f when it uses badb."
        (let*
            ((entry (and cfg aname (badb-config-resolve-agent cfg aname)))
             (cmd (and entry (get-prop entry 'command #f))))
          (and (string? cmd)
               (let ((trimmed (string-trim-both cmd)))
                 (and (not (string-null? trimmed)) (not (string=? trimmed "badb")) trimmed)))))

(define %default-agent-names
        '("subagent" "synthesis" "investigate" "verify_tests" "code_review"
          "extract_chunks" "verified_lookup"))

(define
  (config-modal-agent-entries cfg cur-ep cur-model)
  "Build Agents tab entries for the /config modal (including the parent
harness agent, defaulting to 'badb', pinned at the top with a ★ active indicator)."
  (let*
      ((harness-name
         (if cfg
           (badb-config-harness-agent cfg)
           "badb"))
       (raw-agents
         (if cfg
           (badb-config-agents cfg)
           '()))
       (names
         (delete-duplicates
           (cons harness-name
                 (cons "badb"
                       (append %default-agent-names
                               (map
                                 (lambda (a)
                                   (ensure-string (car a)))
                                 raw-agents))))
           string=?))
       (tools
         (if cfg
           (badb-config-agentic-tools cfg)
           '()))
       (create-entry
         `((key . "create-agent")
           (label . "+ Create Agent")
           (action . config-create-agent)
           (value . "")
           (description . "Create a new named agent bound to a provider and model"))))
    (cons create-entry
          (map
            (lambda (aname)
              (let*
                  ((raw-entry (and cfg (badb-config-get-agent cfg aname)))
                   (entry (and cfg (badb-config-resolve-agent cfg aname)))
                   (ext-base
                     (let ((raw-e (and raw-entry (get-prop raw-entry 'extends #f))))
                       (cond
                         ((and raw-e (not (equal? raw-e "none"))) (ensure-string raw-e))
                         ((and (not raw-entry) (member aname %default-subagent-names)) "subagent")
                         (else #f))))
                   (ext-tag (if ext-base (format #f " (extends ~a)" ext-base) ""))
                   (parent? (string=? aname harness-name))
                   (ext-cmd (and cfg (agent-external-command cfg aname)))
                   (prov (or (and entry (get-prop entry 'provider #f)) "inherit"))
                   (mdl
                     (or (and entry (get-prop entry 'model #f))
                         (if parent?
                           (if (string-null? cur-model)
                             "auto"
                             cur-model)
                           "auto")))
                   (used-by
                     (filter-map
                       (lambda (t)
                         (and
                           (equal? (ensure-string (get-prop (cdr t) 'agent "")) aname)
                           (ensure-string (car t))))
                       tools))
                   (used-str
                     (if (pair? used-by)
                       (format #f " | Used by: ~a" (string-join used-by ", "))
                       "")))
                `((key . ,aname)
                  (label .
                         ,(if parent?
                            (format #f "★ ~a (active)" aname)
                            aname))
                  (active? . ,parent?)
                  (agent-name . ,aname)
                  (action . config-agent-actions)
                  (value .
                         ,(if ext-cmd
                            (format #f "external: ~a" ext-cmd)
                            (format #f "~a / ~a" prov mdl)))
                  (description .
                               ,(if ext-cmd
                                  (format #f
                                          "External agent '~a'~a | Command: ~a (geis disabled)~a (Space/Enter to manage)"
                                          aname
                                          ext-tag
                                          ext-cmd
                                          used-str)
                                  (format #f
                                          "Agent '~a'~a~a | Provider: ~a | Model: ~a~a (Space/Enter to manage)"
                                          aname
                                          ext-tag
                                          (if parent?
                                            " [active parent harness]"
                                            "")
                                          prov
                                          mdl
                                          used-str))))))
            names))))

(define (config-modal-persona-entries cfg)
        "Build Personas tab entries for the /config modal."
        (let*
            ((custom
               (if cfg
                 (badb-config-personas cfg)
                 '()))
             (custom-names
               (map
                 (lambda (p)
                   (ensure-string (car p)))
                 custom))
             (builtins
               (filter
                 (lambda (fid)
                   (and (string-prefix? "persona-" fid)
                        (not (string=? fid "persona-base"))
                        (not (member fid custom-names))))
                 (config-available-geasa)))
             (create-entry
               `((key . "create-persona")
                 (label . "+ Create Persona")
                 (action . config-create-persona)
                 (value . "")
                 (description . "Create a new custom persona with identity and directives"))))
          (append (list create-entry)
                  (map
                    (lambda (pname)
                      (let*
                          ((entry (badb-config-get-persona cfg pname))
                           (dirs (or (and entry (get-prop entry 'directives #f)) '()))
                           (ident (or (and entry (get-prop entry 'identity #f)) "")))
                        `((key . ,pname) (label . ,pname)
                          (persona-name . ,pname)
                          (persona-kind . custom)
                          (action . config-persona-actions)
                          (value .
                                 ,(format #f
                                          "custom (~a directives)"
                                          (if (list? dirs)
                                            (length dirs)
                                            0)))
                          (description .
                                       ,(format #f
                                                "Custom persona '~a': ~a (Space/Enter to manage)"
                                                pname
                                                (if (> (string-length ident) 80)
                                                  (string-append (substring ident 0 77) "...")
                                                  ident))))))
                    custom-names)
                  (map
                    (lambda (pname)
                      `((key . ,pname) (label . ,pname)
                        (persona-name . ,pname)
                        (persona-kind . builtin)
                        (action . config-persona-actions)
                        (value . "built-in")
                        (description .
                                     ,(format #f "Built-in geis bundle '~a' (Space/Enter to fork to custom)" pname))))
                    builtins))))

(define (config-modal-agentic-tool-entries cfg)
        "Build Agentic Tools tab entries for the /config modal."
        (let*
            ((raw-tools
               (if cfg
                 (badb-config-agentic-tools cfg)
                 '()))
             (defaults
               '(("investigate" (agent "investigate") (persona "persona-investigator"))
                 ("investigate_parallel" (agent "investigate") (persona "persona-investigator"))
                 ("verify_tests" (agent "verify_tests") (persona "persona-test-runner"))
                 ("code_review" (agent "code_review") (persona "persona-reviewer"))
                 ("extract_chunks" (agent "extract_chunks") (persona "persona-extractor"))
                 ("verified_lookup" (agent "verified_lookup") (persona "persona-fact-checker"))
                 ("spec.synthesize" (agent "synthesis") (persona "persona-synthesizer"))))
             (names
               (delete-duplicates
                 (append
                   (map
                     (lambda (t)
                       (ensure-string (car t)))
                     raw-tools)
                   (map car defaults))
                 string=?))
             (create-entry
               `((key . "create-agentic-tool")
                 (label . "+ Create Agentic Tool")
                 (action . config-create-agentic-tool)
                 (value . "")
                 (description .
                              "Create a new agentic tool linking an agent, persona, and optional geasa"))))
          (cons create-entry
                (map
                  (lambda (tname)
                    (let*
                        ((cfg-entry (and cfg (badb-config-get-agentic-tool cfg tname)))
                         (def-entry (assoc-ref defaults tname))
                         (entry (or cfg-entry def-entry '()))
                         (ag (or (get-prop entry 'agent #f) "badb"))
                         (pers (or (get-prop entry 'persona #f) "none"))
                         (geasa (get-prop entry 'geasa #f))
                         (ext-cmd (and cfg (agent-external-command cfg ag)))
                         (enabled? (not (eq? (get-prop entry 'enabled #t) #f)))
                         (geasa-str
                           (cond
                             (ext-cmd "geis disabled (external)")
                             ((list? geasa) (format #f "~a geasa" (length geasa)))
                             (else "inherit parent"))))
                      `((key . ,tname)
                        (label .
                               ,(if enabled?
                                  tname
                                  (format #f "~a (disabled)" tname)))
                        (tool-name . ,tname)
                        (action . config-agentic-tool-actions)
                        (value . ,(format #f "~a + ~a [~a]" ag pers geasa-str))
                        (description .
                                     ,(format #f
                                              "Tool '~a' -> Agent: ~a | Persona: ~a | Geasa: ~a (Space/Enter to manage)"
                                              tname
                                              ag
                                              pers
                                              geasa-str)))))
                  names))))

(define*
  (tui-open-picker-modal! st title items on-select #:optional (back-tab #f))
  "Open a single-select modal picker delegating to surfaces-crud."
  (crud:tui-open-picker-modal!
    (lambda (ov)
      (tui-push-modal-overlay! st ov))
    (lambda ()
      (tui-pop-modal-overlay! st))
    title
    items
    on-select
    (and back-tab
         (lambda ()
           (tui-open-config-modal! st back-tab)))))

(define
  (tui-open-geasa-toggle-modal! st tool-name cfg)
  "Open a multi-toggle modal of all available geasa for TOOL-NAME,
defaulting to the parent harness's enabled geasa."
  (let*
      ((all-geasa (config-available-geasa))
       (parent-geasa (config-parent-enabled-geasa (getcwd)))
       (entry (and cfg (badb-config-get-agentic-tool cfg tool-name)))
       (explicit (and entry (get-prop entry 'geasa #f)))
       (active-set
         (if (list? explicit)
           explicit
           parent-geasa))
       (items
         (map
           (lambda (fid)
             `((key . ,fid) (label . ,fid) (value . ,(and (member fid active-set) #t))))
           all-geasa))
       (subtitle
         (if (list? explicit)
           "Custom geasa override active (press 'r' to reset to inherit parent)"
           "Inheriting parent geasa by default (toggle any geis to customize)"))
       (save-geasa!
         (lambda (chosen-or-#f)
           (let*
               ((cur (or (badb-config-get-agentic-tool cfg tool-name) '()))
                (cleaned
                  (filter
                    (lambda (p)
                      (not (and (pair? p) (eq? (car p) 'geasa))))
                    cur))
                (next
                  (if chosen-or-#f
                    (cons (list 'geasa chosen-or-#f) cleaned)
                    cleaned)))
             (badb-config-set-agentic-tool! cfg tool-name next)
             (tui-try-save-config! st)
             (tui-open-config-modal! st 'agentic-tools)))))
    (crud:tui-open-toggle-list-modal!
      (lambda (ov)
        (tui-push-modal-overlay! st ov))
      (lambda ()
        (tui-pop-modal-overlay! st))
      (format #f "Geasa for '~a'" tool-name)
      subtitle
      items
      save-geasa!
      #:on-reset
      (lambda ()
        (save-geasa! #f))
      #:on-cancel
      (lambda ()
        (tui-open-config-modal! st 'agentic-tools)))))

(define (%set-prop-in-alist props key val)
        (cons (list key val)
              (filter
                (lambda (p)
                  (not (and (pair? p) (eq? (car p) key))))
                (or props '()))))

(define
  (config-provider-models cfg prov-name fallback-client)
  "Collect available model names for PROV-NAME (live /models when reachable,
plus models recorded on the provider preset in CFG)."
  (let*
      ((preset (and prov-name cfg (badb-config-get-provider cfg prov-name)))
       (recorded
         (if preset
           (let
               ((raw
                  (or (get-prop preset 'models #f)
                      (let ((m (get-prop preset 'model #f))) (and m (list m))))))
             (if (list? raw)
               (filter-map
                 (lambda (m)
                   (and (string? m) (not (string-null? m)) m))
                 raw)
               '()))
           (if cfg
             (config-recorded-models cfg)
             '())))
       (client
         (cond
           (preset
             (let
                 ((ep (get-prop preset 'endpoint #f)) (ak (get-prop preset 'api-key #f)))
               (and (string? ep)
                    (not (string-null? ep))
                    (make-model-client #:endpoint ep #:api-key ak))))
           (else fallback-client)))
       (live
         (if client
           (call-with-values
             (lambda ()
               (fetch-live-models client))
             (lambda (ids _err)
               (or ids '())))
           '())))
    (delete-duplicates (append live recorded) string=?)))

(define (agent-seed-entry cfg aname)
        "Return ANAME's config alist, seeding (extends \"subagent\") when ANAME
is an unconfigured default subagent."
        (or (and cfg (badb-config-get-agent cfg aname))
            (if (member aname %default-subagent-names)
              '((extends "subagent"))
              '())))

(define (agent-available-bases cfg exclude-name)
        "Return picker items for base agents to extend, excluding EXCLUDE-NAME."
        (let* ((harness-name (if cfg (badb-config-harness-agent cfg) "badb"))
               (raw (if cfg (badb-config-agents cfg) '()))
               (names (delete-duplicates
                        (filter (lambda (n) (not (string=? n exclude-name)))
                                (cons harness-name
                                      (append %default-agent-names
                                              (map (lambda (a) (ensure-string (car a))) raw))))
                        string=?)))
          (cons '((key . #f) (label . "none (standalone)") (value . "Do not inherit from another agent"))
                (map (lambda (n) `((key . ,n) (label . ,n) (value . "Extend this agent")))
                     names))))

(define
  (config-pick-agent-model! st cfg aname prov-name)
  "Open a model selector for agent ANAME using PROV-NAME's available models
with an optional manual write-in entry."
  (let*
      ((harness-name (badb-config-harness-agent cfg))
       (cur-entry (agent-seed-entry cfg aname))
       (cur-mdl (or (get-prop cur-entry 'model #f) ""))
       (models (config-provider-models cfg prov-name (tui-client st)))
       (apply-model!
         (lambda (mdl)
           (let
               ((fresh (agent-seed-entry cfg aname)))
             (badb-config-set-agent! cfg aname (%set-prop-in-alist fresh 'model mdl))
             (when (string=? aname harness-name)
               (badb-config-set-model-name! cfg mdl)
               (set-tui-cur-model! st mdl)
               (tui-refresh-client! st))
             (tui-try-save-config! st)
             (tui-open-config-modal! st 'agents))))
       (items
         (append
           (map
             (lambda (m)
               `((key . ,m) (label . ,m)
                 (value .
                        ,(cond
                           ((string=? m cur-mdl) "current")
                           (prov-name (ensure-string prov-name))
                           (else "recorded")))))
             models)
           '(((key . __custom__)
              (label . "Type a model name manually...")
              (value . "write-in"))))))
    (tui-open-picker-modal! st
                            (format #f "Model for '~a' (~a)" aname (or prov-name "inherit"))
                            items
                            (lambda (sel)
                              (if (eq? (assq-ref sel 'key) '__custom__)
                                (tui-open-text-prompt-modal! st
                                                             (format #f "Model for '~a'" aname)
                                                             cur-mdl
                                                             apply-model!)
                                (apply-model! (assq-ref sel 'key))))
                            'agents)))

(define (config-agent-action! st cfg item)
        "Handle CRUD actions for an agent in the /config Agents tab."
        (let*
            ((aname (or (assq-ref item 'agent-name) (assq-ref item 'key)))
             (harness-name (badb-config-harness-agent cfg))
             (prov-items
               (cons
                 '((key . #f) (label . "inherit") (value . "Use active provider"))
                 (map
                   (lambda (p)
                     (let ((pn (ensure-string (car p))))
                       `((key . ,pn) (label . ,pn) (value . ,(or (get-prop (cdr p) 'endpoint #f) "")))))
                   (badb-config-providers cfg))))
             (save-provider!
               (lambda (p)
                 (let*
                     ((fresh (agent-seed-entry cfg aname))
                      (upd
                        (if p
                          (%set-prop-in-alist fresh 'provider p)
                          (filter
                            (lambda (x)
                              (not (and (pair? x) (eq? (car x) 'provider))))
                            fresh))))
                   (badb-config-set-agent! cfg aname upd)
                   (when (string=? aname harness-name)
                     (let*
                         ((preset (and p (badb-config-get-provider cfg p)))
                          (ep (and preset (get-prop preset 'endpoint #f)))
                          (ak (and preset (get-prop preset 'api-key #f))))
                       (when (and (string? ep) (not (string-null? ep)))
                         (badb-config-set-model-endpoint! cfg ep)
                         (set-tui-cur-endpoint! st ep))
                       (when (and (string? ak) (not (string-null? ak)))
                         (badb-config-set-model-api-key! cfg ak)
                         (set-tui-cur-api-key! st ak))
                       (tui-refresh-client! st)))
                   (tui-try-save-config! st))))
             (actions
               (append
                 '(((key . set-provider-and-model) (label . "Set Provider & Model") (value . ""))
                   ((key . set-model) (label . "Set Model") (value . ""))
                   ((key . set-provider) (label . "Set Provider") (value . "")))
                 (if (string=? aname harness-name)
                   '()
                   '(((key . set-command) (label . "Set Agent Command / Type") (value . ""))
                     ((key . set-extends) (label . "Set Base Agent (extends)") (value . ""))
                     ((key . delete) (label . "Delete Agent") (value . "")))))))
          (tui-open-picker-modal! st
                                  (format #f "Agent: ~a" aname)
                                  actions
                                  (lambda (act)
                                    (let
                                        ((fresh (agent-seed-entry cfg aname)))
                                      (case (assq-ref act 'key)
                                        ((set-provider-and-model)
                                          (tui-open-picker-modal! st
                                                                  (format #f "Provider for '~a'" aname)
                                                                  prov-items
                                                                  (lambda (sel)
                                                                    (let ((p (assq-ref sel 'key)))
                                                                      (save-provider! p)
                                                                      (config-pick-agent-model! st cfg aname p)))
                                                                  'agents))
                                        ((set-provider)
                                          (tui-open-picker-modal! st
                                                                  (format #f "Provider for '~a'" aname)
                                                                  prov-items
                                                                  (lambda (sel)
                                                                    (save-provider! (assq-ref sel 'key))
                                                                    (tui-open-config-modal! st 'agents))
                                                                  'agents))
                                        ((set-model)
                                          (config-pick-agent-model! st cfg aname (get-prop fresh 'provider #f)))
                                        ((set-command)
                                          (tui-open-text-prompt-modal! st
                                                                       (format #f "Command for '~a' (empty or 'badb' = badb)" aname)
                                                                       (or (agent-external-command cfg aname) "")
                                                                       (lambda (txt)
                                                                         (let*
                                                                             ((trimmed (string-trim-both (or txt "")))
                                                                              (upd
                                                                                (if
                                                                                    (or (string-null? trimmed) (string=? trimmed "badb"))
                                                                                  (filter
                                                                                    (lambda (x)
                                                                                      (not (and (pair? x) (eq? (car x) 'command))))
                                                                                    fresh)
                                                                                  (%set-prop-in-alist fresh 'command trimmed))))
                                                                           (badb-config-set-agent! cfg aname upd)
                                                                           (tui-try-save-config! st)
                                                                           (tui-open-config-modal! st 'agents)))))
                                        ((set-extends)
                                          (tui-open-picker-modal! st
                                                                  (format #f "Base agent for '~a'" aname)
                                                                  (agent-available-bases cfg aname)
                                                                  (lambda (sel)
                                                                    (let* ((base (assq-ref sel 'key))
                                                                           (cleaned (filter
                                                                                      (lambda (x)
                                                                                        (not (and (pair? x) (eq? (car x) 'extends))))
                                                                                      fresh))
                                                                           (upd (cond
                                                                                  (base (%set-prop-in-alist cleaned 'extends base))
                                                                                  ((member aname %default-subagent-names)
                                                                                    (%set-prop-in-alist cleaned 'extends "none"))
                                                                                  (else cleaned))))
                                                                      (badb-config-set-agent! cfg aname upd)
                                                                      (tui-try-save-config! st)
                                                                      (tui-open-config-modal! st 'agents)))
                                                                  'agents))
                                        ((delete) (badb-config-delete-agent! cfg aname)
                                                  (tui-try-save-config! st)
                                                  (tui-open-config-modal! st 'agents)))))
                                  'agents)))

(define (config-persona-action! st cfg item)
        "Handle CRUD actions for a persona in the /config Personas tab."
        (let*
            ((pname (or (assq-ref item 'persona-name) (assq-ref item 'key)))
             (kind (assq-ref item 'persona-kind))
             (actions
               (if (eq? kind 'custom)
                 '(((key . edit-identity) (label . "Edit Identity") (value . ""))
                   ((key . toggle-directive)
                    (label . "Toggle structural-editing directive")
                    (value . ""))
                   ((key . delete) (label . "Delete Persona") (value . "")))
                 '(((key . fork) (label . "Fork to Custom Persona") (value . ""))))))
          (tui-open-picker-modal! st
                                  (format #f "Persona: ~a" pname)
                                  actions
                                  (lambda (act)
                                    (case (assq-ref act 'key)
                                      ((edit-identity)
                                        (let
                                            ((cur (or (badb-config-get-persona cfg pname) '())))
                                          (tui-open-text-prompt-modal! st
                                                                       (format #f "Identity for '~a'" pname)
                                                                       (or (get-prop cur 'identity #f) "")
                                                                       (lambda (txt)
                                                                         (badb-config-set-persona! cfg pname (%set-prop-in-alist cur 'identity txt))
                                                                         (tui-try-save-config! st)
                                                                         (tui-open-config-modal! st 'personas)))))
                                      ((toggle-directive)
                                        (let*
                                            ((cur (or (badb-config-get-persona cfg pname) '()))
                                             (dirs (or (get-prop cur 'directives #f) '()))
                                             (d "scheme-structural-editing")
                                             (next
                                               (if (member d dirs)
                                                 (delete d dirs)
                                                 (cons d dirs))))
                                          (badb-config-set-persona! cfg pname (%set-prop-in-alist cur 'directives next))
                                          (tui-try-save-config! st)
                                          (tui-open-config-modal! st 'personas)))
                                      ((fork)
                                        (tui-open-text-prompt-modal! st
                                                                     (format #f "Custom persona name (fork of ~a)" pname)
                                                                     (string-append pname "-custom")
                                                                     (lambda (new-name)
                                                                       (badb-config-set-persona! cfg
                                                                                                 new-name
                                                                                                 `((identity ,(format #f "Custom persona forked from ~a." pname)) (directives ())))
                                                                       (tui-try-save-config! st)
                                                                       (tui-open-config-modal! st 'personas))))
                                      ((delete) (badb-config-delete-persona! cfg pname)
                                                (tui-try-save-config! st)
                                                (tui-open-config-modal! st 'personas))))
                                  'personas)))

(define (config-agentic-tool-action! st cfg item)
        "Handle CRUD actions for an agentic tool in the /config Agentic Tools tab."
        (let*
            ((tname (or (assq-ref item 'tool-name) (assq-ref item 'key)))
             (cur0 (or (badb-config-get-agentic-tool cfg tname) '()))
             (ag0 (or (get-prop cur0 'agent #f) "badb"))
             (ext-cmd (and cfg (agent-external-command cfg ag0)))
             (actions
               `(((key . link-agent) (label . "Link Agent") (value . ""))
                 ((key . link-persona) (label . "Link Persona") (value . ""))
                 ,(if ext-cmd
                    `((key . geasa-disabled)
                      (label . "Geasa: disabled (external agent)")
                      (value . ,ext-cmd))
                    '((key . configure-geasa) (label . "Configure Geasa") (value . "")))
                 ((key . toggle-enabled) (label . "Toggle Enabled") (value . ""))
                 ((key . delete) (label . "Delete Agentic Tool") (value . "")))))
          (tui-open-picker-modal! st
                                  (format #f "Agentic Tool: ~a" tname)
                                  actions
                                  (lambda (act)
                                    (let
                                        ((cur (or (badb-config-get-agentic-tool cfg tname) '())))
                                      (case (assq-ref act 'key)
                                        ((link-agent)
                                          (let*
                                              ((harness-name (badb-config-harness-agent cfg))
                                               (names
                                                 (delete-duplicates
                                                   (cons harness-name
                                                         (append %default-agent-names
                                                                 (map
                                                                   (lambda (a)
                                                                     (ensure-string (car a)))
                                                                   (badb-config-agents cfg))))
                                                   string=?))
                                               (items
                                                 (map
                                                   (lambda (n)
                                                     `((key . ,n) (label . ,n) (value . "")))
                                                   names)))
                                            (tui-open-picker-modal! st
                                                                    (format #f "Agent for '~a'" tname)
                                                                    items
                                                                    (lambda (sel)
                                                                      (badb-config-set-agentic-tool! cfg
                                                                                                     tname
                                                                                                     (%set-prop-in-alist cur 'agent (assq-ref sel 'key)))
                                                                      (tui-try-save-config! st)
                                                                      (tui-open-config-modal! st 'agentic-tools))
                                                                    'agentic-tools)))
                                        ((link-persona)
                                          (let
                                              ((items
                                                 (map
                                                   (lambda (p)
                                                     `((key . ,p) (label . ,p) (value . "")))
                                                   (config-available-personas cfg))))
                                            (tui-open-picker-modal! st
                                                                    (format #f "Persona for '~a'" tname)
                                                                    items
                                                                    (lambda (sel)
                                                                      (badb-config-set-agentic-tool! cfg
                                                                                                     tname
                                                                                                     (%set-prop-in-alist cur 'persona (assq-ref sel 'key)))
                                                                      (tui-try-save-config! st)
                                                                      (tui-open-config-modal! st 'agentic-tools))
                                                                    'agentic-tools)))
                                        ((configure-geasa) (tui-open-geasa-toggle-modal! st tname cfg))
                                        ((geasa-disabled) (tui-open-config-modal! st 'agentic-tools))
                                        ((toggle-enabled)
                                          (let
                                              ((en? (not (eq? (get-prop cur 'enabled #t) #f))))
                                            (badb-config-set-agentic-tool! cfg
                                                                           tname
                                                                           (%set-prop-in-alist cur 'enabled (not en?)))
                                            (tui-try-save-config! st)
                                            (tui-open-config-modal! st 'agentic-tools)))
                                        ((delete)
                                          (badb-config-delete-agentic-tool! cfg tname)
                                          (tui-try-save-config! st)
                                          (tui-open-config-modal! st 'agentic-tools)))))
                                  'agentic-tools)))

(define (config-provider-action! st cfg item)
        "Handle CRUD actions for a provider in the /config Providers & Models tab."
        (let*
            ((pname (or (assq-ref item 'provider-name) (assq-ref item 'key)))
             (actions
               '(((key . set-endpoint) (label . "Set Endpoint URL") (value . ""))
                 ((key . add-model) (label . "Add Associated Model") (value . ""))
                 ((key . remove-model) (label . "Remove Associated Model") (value . ""))
                 ((key . delete) (label . "Delete Provider") (value . "")))))
          (tui-open-picker-modal! st
                                  (format #f "Provider: ~a" pname)
                                  actions
                                  (lambda (act)
                                    (let
                                        ((cur (or (badb-config-get-provider cfg pname) '())))
                                      (case (assq-ref act 'key)
                                        ((set-endpoint)
                                          (tui-open-text-prompt-modal! st
                                                                       (format #f "Endpoint URL for '~a'" pname)
                                                                       (or (get-prop cur 'endpoint #f) "http://127.0.0.1:1234/v1")
                                                                       (lambda (ep)
                                                                         (badb-config-set-provider! cfg pname (%set-prop-in-alist cur 'endpoint ep))
                                                                         (tui-try-save-config! st)
                                                                         (tui-open-config-modal! st 'providers))))
                                        ((add-model)
                                          (tui-open-text-prompt-modal! st
                                                                       (format #f "Add model to '~a'" pname)
                                                                       ""
                                                                       (lambda (mdl)
                                                                         (let*
                                                                             ((ms (or (get-prop cur 'models #f) '()))
                                                                              (next
                                                                                (delete-duplicates
                                                                                  (cons mdl
                                                                                        (if (list? ms)
                                                                                          ms
                                                                                          '()))
                                                                                  string=?)))
                                                                           (badb-config-set-provider! cfg pname (%set-prop-in-alist cur 'models next))
                                                                           (tui-try-save-config! st)
                                                                           (tui-open-config-modal! st 'providers)))))
                                        ((remove-model)
                                          (let*
                                              ((ms (or (get-prop cur 'models #f) '()))
                                               (items
                                                 (map
                                                   (lambda (m)
                                                     `((key . ,m) (label . ,m) (value . "")))
                                                   (if (list? ms)
                                                     ms
                                                     '()))))
                                            (tui-open-picker-modal! st
                                                                    (format #f "Remove model from '~a'" pname)
                                                                    items
                                                                    (lambda (sel)
                                                                      (let
                                                                          ((next
                                                                             (delete (assq-ref sel 'key)
                                                                                     (if (list? ms)
                                                                                       ms
                                                                                       '()))))
                                                                        (badb-config-set-provider! cfg pname (%set-prop-in-alist cur 'models next))
                                                                        (tui-try-save-config! st)
                                                                        (tui-open-config-modal! st 'providers)))
                                                                    'providers)))
                                        ((delete)
                                          (badb-config-delete-provider! cfg pname)
                                          (tui-try-save-config! st)
                                          (tui-open-config-modal! st 'providers)))))
                                  'providers)))

(define
  (config-modal-dispatch-action! st cfg item)
  "Dispatch an action item activated inside the /config modal."
  (let ((act (assq-ref item 'action)))
    (case act
      ((config-create-agent)
        (tui-open-text-prompt-modal! st
                                     "New Agent Name"
                                     ""
                                     (lambda (aname)
                                       (tui-open-picker-modal! st
                                                               (format #f "Extend agent for '~a'?" aname)
                                                               (agent-available-bases cfg aname)
                                                               (lambda (sel)
                                                                 (let ((base (assq-ref sel 'key)))
                                                                   (badb-config-set-agent!
                                                                     cfg
                                                                     aname
                                                                     (if base `((extends ,base)) '()))
                                                                   (tui-try-save-config! st)
                                                                   (tui-open-config-modal! st 'agents)))
                                                               'agents))))
      ((config-agent-actions) (config-agent-action! st cfg item))
      ((config-create-persona)
        (tui-open-text-prompt-modal! st
                                     "New Persona Name"
                                     ""
                                     (lambda (pname)
                                       (tui-open-text-prompt-modal! st
                                                                    (format #f "Identity for '~a'" pname)
                                                                    ""
                                                                    (lambda (ident)
                                                                      (badb-config-set-persona! cfg pname `((identity ,ident) (directives ())))
                                                                      (tui-try-save-config! st)
                                                                      (tui-open-config-modal! st 'personas))))))
      ((config-persona-actions) (config-persona-action! st cfg item))
      ((config-create-agentic-tool)
        (tui-open-text-prompt-modal! st
                                     "New Agentic Tool Name"
                                     ""
                                     (lambda (tname)
                                       (badb-config-set-agentic-tool! cfg
                                                                      tname
                                                                      `((agent ,(badb-config-harness-agent cfg))))
                                       (tui-try-save-config! st)
                                       (tui-open-config-modal! st 'agentic-tools))))
      ((config-agentic-tool-actions) (config-agentic-tool-action! st cfg item))
      ((config-create-provider)
        (tui-open-text-prompt-modal! st
                                     "New Provider Name"
                                     ""
                                     (lambda (pname)
                                       (tui-open-text-prompt-modal! st
                                                                    (format #f "Endpoint URL for '~a'" pname)
                                                                    "http://127.0.0.1:1234/v1"
                                                                    (lambda (ep)
                                                                      (badb-config-set-provider! cfg pname `((endpoint ,ep) (models ())))
                                                                      (tui-try-save-config! st)
                                                                      (tui-open-config-modal! st 'providers))))))
      ((config-provider-actions) (config-provider-action! st cfg item))
      (else
        (when (symbol? act) (tui-apply-menu-selection! st (cons (cons "" "") act) #f))))))

(define (config-modal-on-highlight st item)
        "Handle highlight/activation callbacks from the /config modal."
        (when (pair? item)
          (cond
            ((eq? (assq-ref item 'tab) 'action)
              (tui-pop-modal-overlay! st)
              (config-modal-dispatch-action! st (tui-cfg st) item))
            (else
              (let ((tname (assq-ref item 'key)))
                (when (string? tname)
                  (tui-apply-live-theme! st tname)
                  (set-tui-render-dirty?! st #t)))))))

(define
  (config-modal-on-save st cfg pol scope snapshot)
  "Persist /config modal selections from SNAPSHOT into ST, CFG, and POL."
  (let*
      ((themes-list (or (assq-ref snapshot 'theme) '()))
       (active-th
         (find
           (lambda (it)
             (equal? (assq-ref it 'value) "active"))
           themes-list))
       (guard-list (or (assq-ref snapshot 'guardrails) '()))
       (lvl-entry
         (find
           (lambda (it)
             (equal? (assq-ref it 'key) "level"))
           guard-list))
       (lvl-str (and lvl-entry (assq-ref lvl-entry 'value)))
       (harness-name (and cfg (badb-config-harness-agent cfg)))
       (harness-entry (and cfg harness-name (badb-config-get-agent cfg harness-name)))
       (harness-model (and harness-entry (get-prop harness-entry 'model #f)))
       (harness-prov (and harness-entry (get-prop harness-entry 'provider #f)))
       (harness-ep
         (and harness-prov
              cfg
              (let
                  ((p (badb-config-get-provider cfg harness-prov)))
                (and p (get-prop p 'endpoint #f))))))
    (when active-th
      (let ((tname (assq-ref active-th 'key)))
        (tui-apply-live-theme! st tname)
        (when cfg (badb-config-set-ui-theme! cfg tname))))
    (when (and pol (string? lvl-str))
      (set-guardrail-policy-level! pol (string->symbol lvl-str)))
    (when
        (and (not (tui-cur-model-override? st))
             (string? harness-model)
             (not (string-null? harness-model)))
      (set-tui-cur-model! st harness-model))
    (when
        (and (string? harness-ep) (not (string-null? harness-ep)))
      (set-tui-cur-endpoint! st harness-ep))
    (tui-refresh-client! st)
    (unless (equal? (getenv "BADB_CLEAN") "1")
      (if (eq? scope 'user)
        (catch #t
          (lambda ()
            (save-global-config! cfg))
          (lambda _
            #f))
        (tui-try-save-config! st)))))

(define*
  (tui-open-config-modal! st #:optional (active-tab 'agents))
  "Open the /config tabbed workbench overlay."
  (let*
      ((cfg (tui-cfg st)) (pol (tui-policy st))
       (cur-theme
         (or
           (and (tui-ui-theme st) (theme-name (tui-ui-theme st)))
           (and cfg (badb-config-ui-theme cfg))
           "badb-dark"))
       (cur-ep (tui-cur-endpoint st))
       (cur-model (ensure-string (or (tui-cur-model st) "")))
       (allow-missing? (and cfg (badb-config-allow-missing-thinking? cfg cur-ep))))
    (tui-push-modal-overlay! st
                             (make-config-modal-overlay #:active-tab
                                                        active-tab
                                                        #:agents
                                                        (config-modal-agent-entries cfg cur-ep cur-model)
                                                        #:personas
                                                        (config-modal-persona-entries cfg)
                                                        #:agentic-tools
                                                        (config-modal-agentic-tool-entries cfg)
                                                        #:guardrails
                                                        (config-modal-guardrail-entries pol allow-missing?)
                                                        #:themes
                                                        (config-modal-theme-entries cur-theme)
                                                        #:providers
                                                        (config-modal-provider-entries cfg)
                                                        #:on-highlight
                                                        (lambda (item)
                                                          (config-modal-on-highlight st item))
                                                        #:on-save
                                                        (lambda (scope snapshot)
                                                          (config-modal-on-save st cfg pol scope snapshot))))))

(define (%run-git-capture args)
        (catch #t
          (lambda ()
            (let* ((p (apply open-pipe* OPEN_READ "git" args))
                   (out (let loop ((acc '()))
                                  (let ((ln (read-line p)))
                                    (if (eof-object? ln)
                                      (string-join (reverse acc) "\n")
                                      (loop (cons ln acc)))))))
              (close-pipe p)
              out))
          (lambda _ "")))

(define
  (tui-open-text-prompt-modal! st title initial on-submit)
  "Open a modal text-input prompt delegating to surfaces-crud."
  (crud:tui-open-text-prompt-modal!
    (lambda (ov)
      (tui-push-modal-overlay! st ov))
    (lambda ()
      (tui-pop-modal-overlay! st))
    title
    initial
    on-submit))

(define (tui-open-diff-review-modal! st)
        "Open the /diff workspace hunk browser overlay."
        (let* ((status-out (%run-git-capture '("status" "--porcelain")))
               (files (filter-map
                        (lambda (ln)
                          (and (> (string-length ln) 3)
                               `((path . ,(string-trim-both (substring ln 3)))
                                 (status . ,(string-trim-both (substring ln 0 2))))))
                        (string-split status-out #\newline))))
          (tui-push-modal-overlay!
            st
            (make-diff-review-overlay
              #:files files
              #:diff-fn (lambda (entry)
                          (let ((p (and (pair? entry) (assoc-ref entry 'path))))
                            (if (string? p)
                              (%run-git-capture (list "diff" "--" p))
                              "")))))))

(define* (tui-open-knowledge-browser-modal! st #:optional (active-tab 'skills))
         "Open the /skills & /memories tabbed browser overlay."
         (let ((sreg (tui-skill-reg st)))
           (tui-push-modal-overlay!
             st
             (make-knowledge-browser-overlay
               #:active-tab active-tab
               #:skills (collect-skill-entries sreg)
               #:memories (collect-memory-entries)
               #:on-toggle-skill (lambda (sk new-val)
                                   (when sreg
                                     (let ((sid (or (assq-ref sk 'id) (assq-ref sk 'name))))
                                       (when sid
                                         (if new-val
                                           (skill-registry-enable! sreg sid)
                                           (skill-registry-disable! sreg sid))))))
               #:on-delete-memory (lambda (mem)
                                    (let ((p (assq-ref mem 'path)))
                                      (when (and (string? p) (file-exists? p))
                                        (catch #t (lambda () (delete-file p)) (lambda _ #f)))))))))

(define (handle-edit-cmd! st arg)
        (let*
            ((parts (split-words arg))
             (path (and (pair? parts) (car parts)))
             (line-num (and (pair? parts) (pair? (cdr parts)) (string->number (cadr parts)))))
          (if path
            (call-with-values
              (lambda ()
                (open-in-external-editor path
                                         #:line
                                         line-num
                                         #:suspend-tty!
                                         (lambda ()
                                           (tui-suspend-tty! st))
                                         #:resume-tty!
                                         (lambda ()
                                           (tui-resume-tty! st))))
              (lambda (ok? res)
                (unless ok? (tui-add-err-msg! st (format #f "Editor error: ~a" res)))))
            (tui-add-sys-msg! st "Usage: /edit <file> [line]"))))

(define (message-copy-text msg)
        "Return the copyable text of MSG (content, falling back to thoughts)."
        (let
            ((ct (ensure-string (or (prop-ref msg 'content) ""))))
          (if (not (string-null? (string-trim-both ct)))
            ct
            (ensure-string (or (extract-msg-thoughts msg) "")))))

(define*
  (tui-copy-selected-or-last-message! st #:optional (mode 'default))
  "Copy the currently selected message (or the last assistant reply if none is
selected) to the clipboard. When MODE is 'code, copy the last fenced code block."
  (let*
      ((msgs (tui-messages st))
       (sel (tui-msgsel-index st))
       (has-sel? (and (integer? sel) (>= sel 0) (< sel (length msgs))))
       (candidates
         (if has-sel?
           (list (list-ref msgs sel))
           (reverse
             (filter
               (lambda (m)
                 (let ((r (prop-ref m 'role ""))) (and (string? r) (string=? r "assistant"))))
               msgs)))))
    (cond
      ((null? candidates)
        (tui-add-sys-msg! st "Nothing to copy — no assistant reply yet."))
      ((eq? mode 'code)
        (let loop
          ((rest candidates))
          (if (null? rest)
            (tui-add-sys-msg! st "Nothing to copy — no fenced code block found.")
            (let
                ((blocks (extract-fenced-code-blocks (or (prop-ref (car rest) 'content) ""))))
              (if (pair? blocks)
                (let ((code (car (reverse blocks))))
                  (clipboard-copy! code)
                  (set-tui-status-text! st
                                        (format #f "COPIED CODE (~a chars)" (string-length code)))
                  (tui-add-sys-msg! st
                                    (format #f "Copied code block to clipboard (~a chars)." (string-length code))))
                (loop (cdr rest)))))))
      (else
        (let ((txt (message-copy-text (car candidates))))
          (if (string-null? txt)
            (tui-add-sys-msg! st "Nothing to copy — message is empty.")
            (begin (clipboard-copy! txt)
                   (set-tui-status-text! st (format #f "COPIED (~a chars)" (string-length txt)))
                   (tui-add-sys-msg! st
                                     (format #f
                                             "Copied ~a to clipboard (~a chars)."
                                             (if has-sel?
                                               "selected message"
                                               "last reply")
                                             (string-length txt))))))))))

(define (handle-copy-cmd! st arg)
        (let
            ((sub (string-downcase (string-trim-both (or arg "")))))
          (tui-copy-selected-or-last-message! st
                                              (if
                                                  (or (string=? sub "code") (string=? sub "block"))
                                                'code
                                                'default))))

(define (handle-fold-cmd! st arg)
        (let*
            ((sub (string-downcase (string-trim-both (or arg ""))))
             (target
               (cond
                 ((member sub '("collapse" "on" "all" "close")) #t)
                 ((member sub '("expand" "off" "open" "unfold")) #f)
                 (else 'toggle))))
          (call-with-values
            (lambda ()
              (transcript-fold-all! (tui-messages st) target))
            (lambda (next-msgs collapsed? changed)
              (set-tui-messages! st next-msgs)
              (row-cache-clear! (tui-row-cache st))
              (let
                  ((verb
                     (if collapsed?
                       "Folded"
                       "Unfolded")))
                (set-tui-status-text! st
                                      (format #f
                                              "~a ~a card~a"
                                              verb
                                              changed
                                              (if (= changed 1)
                                                ""
                                                "s")))
                (tui-add-sys-msg! st
                                  (format #f
                                          "~a ~a tool/thinking card~a."
                                          verb
                                          changed
                                          (if (= changed 1)
                                            ""
                                            "s"))))))))

(define (handle-find-cmd! st arg)
        (let*
            ((q (string-trim-both (or arg "")))
             (ts0 (transcript-search-open (tui-transcript-search st)))
             (ts1
               (if (string-null? q)
                 ts0
                 (transcript-search-with-input-active
                   (transcript-search-update ts0
                                             q
                                             (tui-messages st)
                                             (tui-last-content-width st)
                                             (tui-row-cache st))
                   #f))))
          (set-tui-transcript-search! st ts1)
          (let
              ((scroll
                 (transcript-search-scroll-offset ts1
                                                  (tui-asm-total st)
                                                  (tui-last-view-height st))))
            (when scroll (set-tui-scroll-offset! st scroll)))))

(define
  (handle-context-cmd! st arg add-sys! add-err! jrn reg)
  (if (string-null? (string-trim-both (or arg "")))
    (tui-open-context-inspector-modal! st 'budget)
    (begin
      (unless (tui-agent-running? st) (tui-sync-context-limit! st))
      (execute-context-subcommand! (tui-compactor st)
                                   (tui-llm-history st)
                                   (tui-messages st)
                                   (tui-ctx-idx st)
                                   arg
                                   add-sys!
                                   add-err!
                                   #:jrn
                                   jrn
                                   #:reg
                                   reg))))

(define (handle-usage-cmd! st arg)
        (if (string-null? (string-trim-both (or arg "")))
          (tui-open-context-inspector-modal! st 'usage)
          (begin
            (unless (tui-agent-running? st) (tui-sync-context-limit! st))
            (tui-add-sys-msg! st
                              (format-usage-report (tui-compactor st)
                                                   (tui-llm-history st)
                                                   (tui-session-prompt-tokens st)
                                                   (tui-session-completion-tokens st)
                                                   (tui-session-estimated-tokens st)
                                                   (tui-session-turns st)
                                                   #:ctx-idx
                                                   (tui-ctx-idx st))))))

(define (parse-default-flag-arg arg)
        "Split an optional leading --default flag off ARG: (values persist?
rest).  Pure helper shared by /model, /endpoint and /geis model."
        (let ((trimmed (string-trim-both (or arg ""))))
          (if (string-prefix? "--default " trimmed)
            (values #t (string-trim-both (substring trimmed 10)))
            (values #f trimmed))))

(define (handle-model-cmd! st arg cfg)
        (if (string-null? arg)
          (tui-set-active-menu! st
                                (make-menu "Model"
                                           (build-live-or-recorded-model-menu-items (tui-client st) cfg (tui-cur-model st))
                                           #:back-action
                                           'back-to-slash))
          (call-with-values
            (lambda () (parse-default-flag-arg arg))
            (lambda (persist? name)
              (set-tui-cur-model! st name)
              (set-tui-cur-model-override?! st (not persist?))
              (tui-refresh-client! st)
              (if persist?
                (begin
                  (badb-config-set-model-name! cfg name)
                  (tui-try-save-config! st)
                  (tui-add-sys-msg! st (format #f "Default model set to: ~a (saved to config)" name)))
                (tui-add-sys-msg! st
                                  (format #f
                                          "Model switched to: ~a (session only; /model --default NAME persists)"
                                          name)))))))

(define (handle-steer-cmd! st arg)
        (call-with-values
          (lambda ()
            (parse-steer-argument arg))
          (lambda (urgent? text)
            (if (string-null? text)
              (tui-add-sys-msg! st
                                "Usage: /steer [--urgent|!] <message> (queued or pushed urgently)")
              (if urgent?
                (tui-trigger-urgent-steering! st text)
                (tui-queue-steering! st
                                     text
                                     (or (tui-agent-running? st) (agent-run-active? (tui-status-text st)))))))))

(define
  (handle-image-cmd! st arg render-ncvisual-overlay! stdscr getch)
  (let ((p (string-trim-both arg)))
    (cond
      ((string-null? p) (tui-add-sys-msg! st "Usage: /image <path>"))
      ((not (file-exists? p))
        (tui-add-err-msg! st (format #f "Image file not found: ~a" p)))
      (else
        (let
            ((info
               (and render-ncvisual-overlay!
                    (render-ncvisual-overlay! stdscr
                                              p
                                              (lambda ()
                                                (getch stdscr))))))
          (if info
            (tui-add-sys-msg! st
                              (format #f
                                      "Rendered image ~a (~a, ~ax~a cells)"
                                      p
                                      (or (assoc-ref info 'blitter) 'ncvisual)
                                      (or (assoc-ref info 'cols) "?")
                                      (or (assoc-ref info 'rows) "?")))
            (tui-add-sys-msg! st (format-image-placeholder p))))))))

(define (handle-test-cmd! st arg)
        (begin (set-tui-status-text! st "TESTING...")
               (tui-render! st)
               (catch #t
                 (lambda ()
                   (let*
                       ((test-cmd
                          (if (string-null? (string-trim-both arg))
                            "./scripts/test"
                            (string-trim-both arg)))
                        (res (verify-test-suite #:command test-cmd))
                        (passed? (assoc-ref res 'passed?))
                        (exit-code (assoc-ref res 'exit-code))
                        (out (or (assoc-ref res 'output) "")))
                     (if passed?
                       (tui-add-sys-msg! st
                                         (format #f
                                                 "Test suite PASSED (exit ~a).\n~a"
                                                 exit-code
                                                 (truncate-string (string-trim-both out) 600)))
                       (tui-add-err-msg! st
                                         (format #f
                                                 "Test suite FAILED (exit ~a):\n~a"
                                                 exit-code
                                                 (truncate-string (string-trim-both out) 600))))))
                 (lambda (k . a)
                   (tui-add-err-msg! st (format #f "Test error: ~a ~s" k a))))
               (set-tui-status-text! st "READY")))

(define %tui-command-dispatch-table
        `(("help" .
           ,(lambda (st _arg _hooks)
              (tui-add-sys-msg! st %tui-help-message)))
          ("commands" .
           ,(lambda (st _arg _hooks)
              (tui-set-active-menu! st (make-commands-root-menu))))
          ("menu" .
           ,(lambda (st _arg _hooks)
              (tui-set-active-menu! st (make-commands-root-menu))))
          ("keys" .
           ,(lambda (st _arg hooks)
              (tui-open-command-palette! st hooks 'keybindings)))
          ("notifications" .
           ,(lambda (st _arg _hooks)
              (tui-open-notifications-modal! st)))
          ("sessions" .
           ,(lambda (st _arg _hooks)
              (tui-open-session-browser-modal! st 'sessions)))
          ("agents" .
           ,(lambda (st _arg _hooks)
              (tui-open-agent-monitor-modal! st)))
          ("drawer" .
           ,(lambda (st arg _hooks)
              (let
                  ((sub (string-downcase (string-trim-both (or arg "")))))
                (if (member sub '("next" "cycle"))
                  (tui-cycle-drawer-panel! st)
                  (tui-toggle-drawer! st)))))
          ("todo" .
           ,(lambda (st arg _hooks)
              (call-with-values
                (lambda ()
                  (handle-todo-command! (tui-active-todo-list st) arg))
                (lambda (updated txt)
                  (set-tui-active-todo-list! st updated)
                  (tui-add-sys-msg! st txt)))))
          ("diff" .
           ,(lambda (st arg hooks)
              (let
                  ((fmt (assq-ref hooks 'format-git-diff-output)))
                (if (string-null? (string-trim-both (or arg "")))
                  (tui-open-diff-review-modal! st)
                  (tui-add-sys-msg! st
                                    (if fmt
                                      (fmt arg)
                                      ""))))))
          ("edit" .
           ,(lambda (st arg _hooks)
              (handle-edit-cmd! st arg)))
          ("guardrail" .
           ,(lambda (st arg _hooks)
              (handle-guardrail-cmd! st arg)))
          ("copy" .
           ,(lambda (st arg _hooks)
              (handle-copy-cmd! st arg)))
          ("fold" .
           ,(lambda (st arg _hooks)
              (handle-fold-cmd! st arg)))
          ("find" .
           ,(lambda (st arg _hooks)
              (handle-find-cmd! st arg)))
          ("compact" .
           ,(lambda (st arg _hooks)
              (handle-compact-cmd! st arg)))
          ("resume" .
           ,(lambda (st arg _hooks)
              (handle-resume-cmd! st arg)))
          ("checkpoint" .
           ,(lambda (st arg _hooks)
              (handle-checkpoint-cmd! st arg)))
          ("rollback" .
           ,(lambda (st arg _hooks)
              (handle-rollback-cmd! st arg)))
          ("fork" .
           ,(lambda (st arg _hooks)
              (handle-fork-cmd! st arg)))
          ("replay" .
           ,(lambda (st arg _hooks)
              (handle-replay-cmd! st arg)))
          ("export" .
           ,(lambda (st arg _hooks)
              (handle-export-cmd! st arg)))
          ("rules" .
           ,(lambda (st _arg _hooks)
              (tui-add-sys-msg! st (format-rules-and-tree (getcwd)))))
          ("geis" .
           ,(lambda (st arg hooks)
              (handle-geis-cmd! st arg hooks)))
          ("context" .
           ,(lambda (st arg _hooks)
              (handle-context-cmd! st
                                   arg
                                   (lambda (m)
                                     (tui-add-sys-msg! st m))
                                   (lambda (m)
                                     (tui-add-err-msg! st m))
                                   (tui-jrn st)
                                   (tui-reg st))))
          ("skills" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-knowledge-browser-modal! st 'skills)
                (execute-skills-subcommand! (tui-skill-reg st)
                                            arg
                                            (lambda (m)
                                              (tui-add-sys-msg! st m))
                                            (lambda (m)
                                              (tui-add-err-msg! st m))))))
          ("memories" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-knowledge-browser-modal! st 'memories)
                (execute-memories-subcommand! arg
                                              (lambda (m)
                                                (tui-add-sys-msg! st m))
                                              (lambda (m)
                                                (tui-add-err-msg! st m))))))
          ("usage" .
           ,(lambda (st arg _hooks)
              (handle-usage-cmd! st arg)))
          ("models" .
           ,(lambda (st _arg _hooks)
              (handle-models-cmd! st)))
          ("model" .
           ,(lambda (st arg _hooks)
              (handle-model-cmd! st arg (tui-cfg st))))
          ("endpoint" .
           ,(lambda (st arg _hooks)
              (if (string-null? arg)
                (tui-set-active-menu! st
                                      (make-menu "Endpoint"
                                                 (endpoint-menu-items-for-config (tui-cfg st))
                                                 #:back-action
                                                 'back-to-slash))
                (call-with-values
                  (lambda ()
                    (parse-default-flag-arg arg))
                  (lambda (persist? url)
                    (if persist?
                      (tui-set-endpoint-url! st
                                             url
                                             "Default endpoint set to: ~a (saved to config)"
                                             #:persist?
                                             #t)
                      (tui-set-endpoint-url! st
                                             url
                                             "Endpoint set to: ~a (session only; /endpoint --default URL persists)")))))))
          ("provider" .
           ,(lambda (st arg _hooks)
              (handle-provider-cmd! st arg)))
          ("mcp" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-mcp-modal! st)
                (execute-mcp-subcommand! (tui-mcp-mgr st)
                                         arg
                                         (lambda (m)
                                           (tui-add-sys-msg! st m))
                                         (lambda (m)
                                           (tui-add-err-msg! st m))))))
          ("config" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-config-modal! st)
                (handle-config-cmd! st arg))))
          ("theme" .
           ,(lambda (st arg _hooks)
              (handle-theme-cmd! st arg)))
          ("sh" .
           ,(lambda (st arg _hooks)
              (if (string-null? arg)
                (tui-add-sys-msg! st "Usage: /sh <command> (or !<command>)")
                (begin (tui-add-cmd-msg! st arg) (tui-execute-shell! st arg)))))
          ("eval" .
           ,(lambda (st arg _hooks)
              (if (string-null? arg)
                (tui-add-sys-msg! st
                                  "Usage: /eval <scheme-code> (or ,<scheme-code> or (<scheme-code>))")
                (begin (tui-add-scm-msg! st arg) (tui-execute-scheme! st arg)))))
          ("features" .
           ,(lambda (st _arg _hooks)
              (tui-add-sys-msg! st (format-features-list (tui-reg st)))))
          ("journal" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-session-browser-modal! st 'checkpoints)
                (tui-add-sys-msg! st (format-journal-recent (tui-jrn st))))))
          ("test" .
           ,(lambda (st arg _hooks)
              (handle-test-cmd! st arg)))
          ("subagents" .
           ,(lambda (st arg _hooks)
              (if (string-null? (string-trim-both (or arg "")))
                (tui-open-agent-monitor-modal! st)
                (tui-add-sys-msg! st (format-mid-run-subagents-summary (tui-reg st))))))
          ("stop" .
           ,(lambda (st _arg _hooks)
              (if (tui-agent-running? st)
                (tui-force-stop-run! st)
                (tui-add-sys-msg! st "No agent run is currently active."))))
          ("steer" .
           ,(lambda (st arg _hooks)
              (handle-steer-cmd! st arg)))
          ("interrupt" .
           ,(lambda (st _arg _hooks)
              (tui-queue-interrupt! st
                                    (or (tui-agent-running? st) (agent-run-active? (tui-status-text st))))))
          ("clear" .
           ,(lambda (st _arg _hooks)
              (set-tui-messages! st '())
              (set-tui-llm-history! st (list (tui-make-system-turn st)))
              (set-tui-chat-title! st #f)
              (set-tui-scroll-offset! st 0)
              (set-tui-msgsel-index! st #f)))
          ("rename" .
           ,(lambda (st arg _hooks)
              (let ((clean (string-trim-both (or arg ""))))
                (if (string-null? clean)
                  (tui-add-sys-msg! st
                                    (format #f
                                            "Current chat name: ~a. Usage: /rename <name>"
                                            (or (tui-chat-title st) "Untitled chat")))
                  (begin (set-tui-chat-title! st clean)
                         (when (string? (tui-session-file st))
                           (write-session-title! (tui-session-file st) clean))
                         (tui-add-sys-msg! st (format #f "Renamed chat to: ~a" clean)))))))
          ("debug" .
           ,(lambda (st arg _hooks)
              (handle-debug-cmd! st arg)))
          ("image" .
           ,(lambda (st arg hooks)
              (let ((nref (tui-nref st)))
                (handle-image-cmd! st
                                   arg
                                   (assq-ref hooks 'render-ncvisual-overlay!)
                                   (tui-stdscr st)
                                   (and nref (nref 'getch))))))
          ("quit" .
           ,(lambda (_st _arg _hooks)
              'exit))))

(define (tui-handle-command! st cmd-pair hooks)
        "Dispatch parsed slash command CMD-PAIR on ST via %tui-command-dispatch-table."
        (let*
            ((cmd (resolve-command-alias (car cmd-pair)))
             (arg (cdr cmd-pair))
             (handler (assoc-ref %tui-command-dispatch-table cmd)))
          (if handler
            (handler st arg hooks)
            (tui-add-err-msg! st
                              (format #f "Unknown command: /~a (type /help for commands)" cmd)))))