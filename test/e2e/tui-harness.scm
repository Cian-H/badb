;;; (test e2e tui-harness) — Guile SRFI-64 harness over the tui-test CLI
;;;
;;; Provides isolated session lifecycle (with-tui-session), keyboard/mouse/resize
;;; drivers, screen assertions (expect-visible / expect-hidden / expect-exited),
;;; and subgroup filtering for TUI E2E scenarios.

(define-module (test e2e tui-harness)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (ice-9 ftw)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 popen)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (web client)
               #:use-module
               (web uri)
               #:use-module
               (test lib)
               #:export
               (current-tui-session current-e2e-root
                                    current-e2e-scratch
                                    tui-run
                                    tui-capture
                                    with-tui-session
                                    launch-tui
                                    press
                                    type-text
                                    submit-line
                                    expect-visible
                                    expect-hidden
                                    expect-exited
                                    tui-state
                                    tui-text
                                    tui-resize
                                    tui-mouse-click
                                    tui-mouse-scroll
                                    tui-wait-idle
                                    wait-port
                                    ephemeral-port
                                    scaled-timeout
                                    cleanup-all-tui-sessions!
                                    tui-group-enabled?
                                    with-tui-group))

(define current-tui-session (make-parameter #f))
(define current-e2e-root
        (make-parameter (canonicalize-path (getcwd))))
(define current-e2e-scratch (make-parameter #f))

(define (tui-capture . args)
        "Run `tui-test --session <cur> ARGS...`, returning (values exit-code stdout-str)."
        (let* ((sess (current-tui-session))
               (cmd-args (if sess
                           (append (list "tui-test" "--session" sess) args)
                           (cons "tui-test" args)))
               (port (apply open-pipe* OPEN_READ cmd-args))
               (out (let loop ((acc '()))
                              (let ((ln (read-line port)))
                                (if (eof-object? ln)
                                  (string-join (reverse acc) "\n")
                                  (loop (cons ln acc))))))
               (status (close-pipe port)))
          (values (or (status:exit-val status) 1) out)))

(define (tui-run . args)
        "Run `tui-test --session <cur> ARGS...` silently; return #t if exit code is 0."
        (call-with-values
          (lambda () (apply tui-capture args))
          (lambda (rc _out) (zero? rc))))

(define (cleanup-all-tui-sessions!)
        (catch #t
          (lambda ()
            (system* "tui-test" "close" "--all")
            (system* "tui-test" "daemon" "stop" "--all"))
          (lambda _ #f)))

(define*
  (launch-tui #:key (env '()) (clean? #t) (cols 120) (rows 40))
  "Launch badb TUI in the active session and scratch directory."
  (let*
      ((sess (current-tui-session))
       (root (current-e2e-root))
       (scratch (current-e2e-scratch))
       (env-args
         (append
           (list "--env" "GUILE_AUTO_COMPILE=0" "--env" "BADB_NERD_FONTS=0")
           (append-map
             (lambda (kv)
               (list "--env" (format #f "~a=~a" (car kv) (cdr kv))))
             env)))
       (badb-bin (string-append root "/scripts/badb"))
       (cmd
         (append
           (list "tui-test"
                 "run"
                 "--session"
                 sess
                 "--cols"
                 (number->string cols)
                 "--rows"
                 (number->string rows)
                 "--cwd"
                 scratch)
           env-args
           (list "--" badb-bin "tui")
           (if clean?
             '("--clean")
             '()))))
    (zero? (or (status:exit-val (apply system* cmd)) 1))))

(define*
  (with-tui-session name
                    thunk
                    #:key
                    (env '())
                    (clean? #t)
                    (setup #f)
                    (teardown #f))
  "Run THUNK inside an isolated tui-test session and scratch directory."
  (let*
      ((sess (string-append "badb-e2e-" name))
       (scratch (mkdtemp "/tmp/badb-e2e-XXXXXX")))
    (parameterize
      ((current-tui-session sess) (current-e2e-scratch scratch))
      (dynamic-wind
        (lambda ()
          #f)
        (lambda ()
          (let
              ((extra-env
                 (if setup
                   (setup scratch)
                   env)))
            (launch-tui #:env (or extra-env env) #:clean? clean?)
            ;; Fail fast per scenario: a failed screen assertion
            ;; throws 'tui-expect-failed and aborts the rest of
            ;; THUNK (teardown still runs via dynamic-wind).
            (catch 'tui-expect-failed
              (lambda ()
                (thunk))
              (lambda _
                #f))))
        (lambda ()
          (when teardown
            (catch #t
              (lambda ()
                (teardown scratch))
              (lambda _
                #f)))
          (catch #t
            (lambda ()
              (tui-run "key" "press" "ctrl+d"))
            (lambda _
              #f))
          (catch #t
            (lambda ()
              (tui-run "wait" "exit" "--timeout" "10000"))
            (lambda _
              #f))
          (catch #t
            (lambda ()
              (tui-run "close"))
            (lambda _
              #f))
          (rm-rf scratch))))))

(define (press . keys)
        (apply tui-run "key" "press" keys))

(define (type-text text)
        (tui-run "type" text))

(define (submit-line text)
        (tui-run "submit" text))

(define*
  (expect-visible text #:optional (timeout-ms 5000) . extra-args)
  "Assert TEXT is visible on the terminal screen within TIMEOUT-MS.
On failure throws 'tui-expect-failed so the scenario fails fast."
  (let
      ((ok
         (apply tui-run
                "expect"
                "text"
                text
                "--timeout"
                (number->string timeout-ms)
                extra-args)))
    (test-assert (format #f "visible: ~a" text) ok)
    (unless ok (throw 'tui-expect-failed))
    ok))

(define*
  (expect-hidden text #:optional (timeout-ms 2000) . extra-args)
  "Assert TEXT is hidden from the terminal screen within TIMEOUT-MS.
On failure throws 'tui-expect-failed so the scenario fails fast."
  (let
      ((ok
         (apply tui-run
                "expect"
                "text"
                text
                "--not"
                "--timeout"
                (number->string timeout-ms)
                extra-args)))
    (test-assert (format #f "hidden: ~a" text) ok)
    (unless ok (throw 'tui-expect-failed))
    ok))

(define (expect-exited)
        "Assert the TUI child exited cleanly with status 0.
On failure throws 'tui-expect-failed so the scenario fails fast."
        (let*
            ((waited? (tui-run "wait" "exit" "--timeout" "15000"))
             (state-out
               (call-with-values
                 (lambda ()
                   (tui-capture "state"))
                 (lambda (_rc out)
                   out)))
             (clean? (and waited? (string-contains state-out "exited: 0"))))
          (test-assert "tui exited cleanly" (and clean? #t))
          (unless clean? (throw 'tui-expect-failed))
          clean?))

(define (tui-state)
        (call-with-values (lambda () (tui-capture "state"))
                          (lambda (_rc out) out)))

(define* (tui-text #:key (full? #f))
         (call-with-values
           (lambda () (if full? (tui-capture "text" "--full") (tui-capture "text")))
           (lambda (_rc out) out)))

(define (tui-resize cols rows)
        (tui-run "resize" (number->string cols) (number->string rows)))

(define (tui-mouse-click x y)
        (tui-run "mouse" "click" (number->string x) (number->string y)))

(define (tui-mouse-scroll dir)
        (tui-run "mouse" "scroll" (if (symbol? dir) (symbol->string dir) dir)))

(define* (tui-wait-idle #:optional (timeout-ms 2000))
         (tui-run "wait" "idle" "--timeout" (number->string timeout-ms)))

(define* (wait-port port #:optional (tries 30))
         "Block until 127.0.0.1:PORT accepts HTTP /v1/models or TRIES elapses."
         (let loop ((i 0))
                   (if (>= i tries)
                     #f
                     (let ((ok (catch #t
                                 (lambda ()
                                   (http-get (string->uri (format #f "http://127.0.0.1:~a/v1/models" port)))
                                   #t)
                                 (lambda _ #f))))
                       (if ok
                         #t
                         (begin (sleep 1) (loop (+ i 1))))))))

(define (ephemeral-port)
        "Return a currently free loopback TCP port (bind port 0, read the assigned
port back, close the socket). Avoids hardcoding a port another process may
already occupy."
        (let ((sock (socket AF_INET SOCK_STREAM 0)))
          (bind sock AF_INET INADDR_LOOPBACK 0)
          (let ((port (sockaddr:port (getsockname sock))))
            (close sock)
            port)))

(define (scaled-timeout ms)
        "Scale MS by the BADB_E2E_TIMEOUT_SCALE env multiplier (default 1.0),
rounded to a positive integer. Use for the long e2e wait timeouts."
        (let
            ((scale (or (and=> (getenv "BADB_E2E_TIMEOUT_SCALE") string->number) 1.0)))
          (inexact->exact (max 1 (round (* ms scale))))))

(define (tui-group-enabled? group-name selected-groups skipped-groups)
        "Return #t when GROUP-NAME should run given SELECTED-GROUPS and SKIPPED-GROUPS."
        (and (or (null? selected-groups)
                 (member group-name selected-groups))
             (not (member group-name skipped-groups))))

(define (with-tui-group group-name selected-groups skipped-groups thunk)
        "Run THUNK inside SRFI-64 test-group GROUP-NAME if enabled."
        (when (tui-group-enabled? group-name selected-groups skipped-groups)
          (test-group group-name (thunk))))
