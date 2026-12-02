(define-module (test surfaces-debug-spec)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-64)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (badb kernel journal)
               #:use-module (geasa surfaces-debug plugin))

(spec-begin "surfaces-debug")

(define (with-temp-dir proc)
        (let ((dir (mkdtemp "/tmp/badb-debug-spec-XXXXXX")))
          (dynamic-wind
            (lambda () #t)
            (lambda () (proc dir))
            (lambda ()
              (catch #t
                (lambda ()
                  (system* "rm" "-rf" dir))
                (lambda _ #f))))))

(test-group "debug-menu-and-help"
            (let ((items (debug-menu-items)))
              (test-assert "debug menu has items" (pair? items))
              (test-assert "contains dump-chat action"
                           (any (lambda (it)
                                  (equal? (cdr it) '(debug-action . "dump-chat")))
                                items))
              (test-assert "contains dump-trajectory action"
                           (any (lambda (it)
                                  (equal? (cdr it) '(debug-action . "dump-trajectory")))
                                items))
              (test-assert "contains dump-state action"
                           (any (lambda (it)
                                  (equal? (cdr it) '(debug-action . "dump-state")))
                                items))
              (test-assert "contains runtime-info action"
                           (any (lambda (it)
                                  (equal? (cdr it) '(debug-action . "runtime-info")))
                                items))
              (test-assert "help text mentions all dump commands"
                           (let ((h (debug-help-text)))
                             (and (string-contains h "dump-chat")
                                  (string-contains h "dump-trajectory")
                                  (string-contains h "dump-state"))))))

(test-group "dump-chat-transcript"
            (with-temp-dir
              (lambda (dir)
                (let* ((out (string-append dir "/chat.txt"))
                       (msgs '(((role . "user") (content . "hi"))))
                       (res (dump-chat-transcript!
                              msgs
                              (lambda (ms)
                                (format #f "TRANSCRIPT:~a" (length ms)))
                              out)))
                  (test-equal "dump-chat succeeds" 'ok (car res))
                  (test-equal "dump-chat returns path" out (cdr res))
                  (test-assert "dump-chat file exists" (file-exists? out))))))

(test-group "dump-raw-trajectory"
            (with-temp-dir
              (lambda (dir)
                (let* ((out (string-append dir "/traj.scm"))
                       (hist '(((role . "system") (content . "sys"))
                               ((role . "user") (content . "hello"))
                               ((role . "assistant")
                                (content . #f)
                                (tool_calls . (((id . "c1") (type . "function")))))))
                       (res (dump-raw-trajectory! hist out
                                                  #:metadata '((model . "test-model")))))
                  (test-equal "dump-trajectory succeeds" 'ok (car res))
                  (test-assert "dump-trajectory file exists" (file-exists? out))
                  (let ((loaded (call-with-input-file out read)))
                    (test-equal "raw trajectory roundtrips via read" hist loaded))))))

(test-group "dump-full-state"
            (with-temp-dir
              (lambda (dir)
                (let* ((out (string-append dir "/state.scm"))
                       (reg (make-registry))
                       (jrn (make-journal (string-append dir "/journal.jsonl")))
                       (_ (registry-attach! reg 'test-feat (lambda () 'ok) '((version . "1.0"))))
                       (snap (build-full-state-snapshot
                               #:state-alist '((cur-model . "m1") (cur-api-key . "***REDACTED***"))
                               #:config-alist '((model . "m1"))
                               #:registry reg
                               #:journal jrn
                               #:llm-history '(((role . "user") (content . "ping")))
                               #:messages '(((role . "user") (content . "ping")))))
                       (res (dump-full-state! snap out)))
                  (test-equal "dump-state succeeds" 'ok (car res))
                  (test-assert "dump-state file exists" (file-exists? out))
                  (let ((loaded (call-with-input-file out read)))
                    (test-assert "state snapshot is alist" (list? loaded))
                    (test-equal "model in tui-state" "m1"
                                (assoc-ref (assoc-ref loaded 'tui-state) 'cur-model))
                    (test-equal "registry count recorded" 1
                                (assoc-ref (assoc-ref loaded 'registry) 'count))
                    (test-equal "llm-history-count recorded" 1
                                (assoc-ref loaded 'llm-history-count)))))))

(test-group "guile-runtime-hooks"
            (let ((info (format-guile-runtime-info)))
              (test-assert "runtime info includes Guile version"
                           (string-contains info (version)))
              (test-assert "runtime info includes heap size"
                           (string-contains info "heap size:")))
            (let ((gc-msg (run-guile-gc!)))
              (test-assert "gc report mentions GC complete"
                           (string-contains gc-msg "GC complete")))
            (let ((orig (getenv "BADB_DEBUG")))
              (dynamic-wind
                (lambda () #t)
                (lambda ()
                  (setenv "BADB_DEBUG" #f)
                  (let ((r1 (toggle-debug-logging!)))
                    (test-equal "first toggle enables" #t (car r1))
                    (test-equal "BADB_DEBUG is 1" "1" (getenv "BADB_DEBUG")))
                  (let ((r2 (toggle-debug-logging!)))
                    (test-equal "second toggle disables" #f (car r2))
                    (test-equal "BADB_DEBUG is unset" #f (getenv "BADB_DEBUG"))))
                (lambda ()
                  (setenv "BADB_DEBUG" orig))))
            (with-temp-dir
              (lambda (dir)
                (let ((missing (string-append dir "/missing.log"))
                      (present (string-append dir "/errors.log")))
                  (test-assert "missing log message"
                               (string-contains (read-error-log-tail missing) "No error log found"))
                  (call-with-output-file present
                                         (lambda (p)
                                           (display "line1\nline2\nline3\n" p)))
                  (let ((tail (read-error-log-tail present 2)))
                    (test-assert "tail has line2" (string-contains tail "line2"))
                    (test-assert "tail has line3" (string-contains tail "line3"))
                    (test-assert "tail omits line1" (not (string-contains tail "line1"))))))))

(test-group "secret-redaction"
            (let ((secret "mstrl_spec_secret_0123"))
              (test-equal "plain strings untouched"
                          "hello"
                          (redact-known-secrets "hello" (list secret)))
              (test-equal "secret replaced in strings"
                          "key=***REDACTED***"
                          (redact-known-secrets (string-append "key=" secret) (list secret)))
              (test-equal "vectors walked"
                          #("***REDACTED***")
                          (redact-known-secrets (vector secret) (list secret)))
              (test-equal "alist pairs walked"
                          '((api-key . "***REDACTED***"))
                          (redact-known-secrets `((api-key . ,secret)) (list secret)))
              (test-equal
                "empty and non-string secrets ignored"
                "keep"
                (redact-known-secrets "keep" '("" #f 42))))
            (with-temp-dir
              (lambda (dir)
                (let*
                    ((secret "mstrl_traj_secret_456")
                     (hist
                       `(((role . "system") (content . "sys"))
                         ((role . "tool") (tool_call_id . "c1")
                          (name . "read_file")
                          (content . ,(string-append "(api-key . \"" secret "\")")))))
                     (out (string-append dir "/traj.scm"))
                     (res (dump-raw-trajectory! hist out #:secrets (list secret))))
                  (test-equal "redacted trajectory dump succeeds" 'ok (car res))
                  (let
                      ((text
                         (call-with-output-string
                           (lambda (p)
                             (write (call-with-input-file out read) p)))))
                    (test-assert
                      "secret scrubbed from trajectory file"
                      (not (string-contains text secret)))
                    (test-assert "redaction marker written" (string-contains text "***REDACTED***"))))))
            (let*
                ((secret "mstrl_state_secret_789")
                 (hist `(((role . "user") (content . ,(string-append "k " secret)))))
                 (msgs `(((role . "user") (content . ,(string-append "k " secret)))))
                 (snap
                   (build-full-state-snapshot #:llm-history
                                              hist
                                              #:messages
                                              msgs
                                              #:secrets
                                              (list secret)))
                 (rendered
                   (call-with-output-string
                     (lambda (p)
                       (write snap p)))))
              (test-assert "secret scrubbed from llm-history"
                           (not (string-contains rendered secret)))
              (test-assert "secret scrubbed from messages"
                           (not (string-contains rendered "mstrl_state_secret")))
              (test-equal "llm-history count preserved" 1 (assoc-ref snap 'llm-history-count))))

(spec-end)
(spec-exit)
