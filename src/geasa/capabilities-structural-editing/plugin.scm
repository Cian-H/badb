;;; (geasa capabilities-structural-editing plugin) — Structural AST Editing via semcp
;;;
;;; Integrates the `semcp` (structural-editing-mcp) binary as a first-class
;;; geis capability bundle.  Tool calls invoke `semcp --session <dir> call`
;;; directly via `open-pipe*' (no shell interpolation), keeping staged AST
;;; edits and branch workspaces persistent across turns, while hooking
;;; `commit_workspace` into `runtimes-rollback` checkpoints.

(define-module
  (geasa capabilities-structural-editing plugin)
  #:use-module
  (badb kernel registry)
  #:use-module
  (geasa runtimes-rollback plugin)
  #:use-module
  (json)
  #:use-module
  (ice-9 format)
  #:use-module
  (ice-9 regex)
  #:use-module
  (geasa foundation-util plugin)
  #:use-module
  (ice-9 textual-ports)
  #:use-module
  (srfi srfi-1)
  #:use-module
  (srfi srfi-13)
  #:export
  (semcp-binary semcp-available?
                semcp-init!
                semcp-call
                semcp-list-tools
                register-structural-editing-tools!
                make-semcp-lint-validator))

;; ---- binary discovery -----------------------------------------------------

(define semcp-binary (make-parameter #f))

(define (%resolve-semcp-binary)
        (or
          (let ((override (semcp-binary))) (and (executable-file? override) override))
          (let ((env-bin (getenv "BADB_SEMCP_BIN")))
            (and (executable-file? env-bin) env-bin))
          (find-in-path "semcp")))

(define (semcp-available?)
        "Return #t when the `semcp' binary is resolved and executable."
        (and (%resolve-semcp-binary) #t))

;; ---- subprocess execution -------------------------------------------------

(define (%run-semcp args)
        "Invoke `semcp' with ARGS (list of strings, no shell), capturing both stdout and stderr.
Returns (EXIT-OK? . OUTPUT-STRING)."
        (let ((bin (%resolve-semcp-binary)))
          (if bin
            (catch #t
              (lambda ()
                (let*
                    ((p (pipe)) (r-port (car p)) (w-port (cdr p)) (pid (primitive-fork)))
                  (if (= pid 0)
                    (begin (close-port r-port)
                           (dup2 (port->fdes w-port) 1)
                           (dup2 (port->fdes w-port) 2)
                           (close-port w-port)
                           (catch #t
                             (lambda ()
                               (apply execlp bin bin args))
                             (lambda _
                               (primitive-exit 127))))
                    (begin (close-port w-port)
                           (let*
                               ((out (get-string-all r-port))
                                (_ (close-port r-port))
                                (st (cdr (waitpid pid)))
                                (code (status:exit-val st))
                                (sig (status:term-sig st))
                                (clean
                                  (if (eof-object? out)
                                    ""
                                    (string-trim-both out))))
                             (cons (and code (zero? code))
                                   (if
                                       (and (not (and code (zero? code))) (string-null? clean))
                                     (format #f "semcp exited with status=~a signal=~a (no output)" code sig)
                                     clean)))))))
              (lambda (key . err-args)
                (cons #f (format #f "semcp subprocess error (~a): ~s" key err-args))))
            (cons #f "semcp unavailable: binary not found on PATH"))))

(define (%parse-json-safe str)
        (catch #t
          (lambda () (json-string->scm str))
          (lambda _ #f)))

(define (%extract-semcp-output ok? raw)
        (let ((parsed (%parse-json-safe raw)))
          (cond
            ((not (pair? parsed))
              (if ok?
                raw
                (string-append "semcp error: "
                               (if
                                   (and (string? raw) (not (string-null? (string-trim-both raw))))
                                 raw
                                 "subprocess failed with empty output"))))
            ((assoc-ref parsed "ok")
              (let ((res (assoc-ref parsed "result")))
                (cond
                  ((string? res) res)
                  (res (scm->json-string res))
                  (else raw))))
            (else
              (let
                  ((err (or (assoc-ref parsed "error") (assoc-ref parsed "result") raw)))
                (string-append "semcp error: "
                               (if (string? err)
                                 err
                                 (scm->json-string err))))))))

;; ---- session & tool API ---------------------------------------------------

(define (%default-session-dir workspace)
        (string-append (string-trim-right workspace #\/) "/.semcp"))

(define*
  (semcp-init! #:key (workspace (getcwd)) (session-dir #f) (paths '()))
  "Initialize a staged .semcp session for WORKSPACE."
  (if (semcp-available?)
    (let*
        ((sdir (or session-dir (%default-session-dir workspace)))
         (args (append (list "--session" sdir "init") paths (list "--json")))
         (res (%run-semcp args)))
      (%extract-semcp-output (car res) (cdr res)))
    "semcp unavailable: binary not found on PATH"))

(define (semcp-list-tools)
        "Query `semcp tools --json' and return a list of tool metadata alists
ready for `registry-attach!'."
        (if (semcp-available?)
          (let*
              ((res (%run-semcp '("tools" "--json")))
               (parsed (and (car res) (%parse-json-safe (cdr res))))
               (tools (and (pair? parsed) (assoc-ref parsed "tools"))))
            (if (vector? tools)
              (filter-map
                (lambda (entry)
                  (let
                      ((name (and (pair? entry) (assoc-ref entry "name")))
                       (desc (and (pair? entry) (assoc-ref entry "description")))
                       (schema (and (pair? entry) (assoc-ref entry "inputSchema"))))
                    (and (string? name)
                         `((name . ,name) (description . ,(or desc ""))
                           (parameters . ,(or schema '((type . "object"))))))))
                (vector->list tools))
              '()))
          '()))

(define (%encode-args args)
        (cond
          ((string? args) args)
          ((or (not args) (null? args)) "{}")
          (else (scm->json-string args))))

(define*
  (semcp-call tool-name
              args
              #:key
              (workspace (getcwd))
              (session-dir #f)
              (rollback-mgr #f))
  "Invoke `semcp' TOOL-NAME with ARGS alist/JSON string.
Creates a `runtimes-rollback' checkpoint before `commit_workspace'."
  (if (semcp-available?)
    (let*
        ((sdir (or session-dir (%default-session-dir workspace)))
         (state-file (string-append sdir "/state.json")))
      (unless (file-exists? state-file)
        (semcp-init! #:workspace workspace #:session-dir sdir))
      (when
          (and rollback-mgr (string=? tool-name "commit_workspace"))
        (create-checkpoint! rollback-mgr "pre-semcp-commit"))
      (let*
          ((json-args (%encode-args args))
           (res (%run-semcp (list "--session" sdir "call" tool-name json-args "--json"))))
        (%extract-semcp-output (car res) (cdr res))))
    "semcp unavailable: binary not found on PATH"))

;; ---- registry wiring ------------------------------------------------------

(define* (register-structural-editing-tools! reg
                                             #:key (workspace (getcwd))
                                             (session-dir #f)
                                             (rollback-mgr #f))
         "Register all `semcp' structural editing and analysis tools in REG.
Returns the number of registered tools, or 0 if `semcp' is unavailable."
         (let ((tools (semcp-list-tools)))
           (for-each
             (lambda (meta)
               (let ((name (assoc-ref meta 'name)))
                 (registry-attach!
                   reg
                   name
                   (lambda (args)
                     (semcp-call name args
                                 #:workspace workspace
                                 #:session-dir session-dir
                                 #:rollback-mgr rollback-mgr))
                   #:metadata meta)))
             tools)
           (length tools)))
(define (%with-temp-dir proc)
        (let
            ((dir (mkdtemp "/tmp/badb-semcp-lint-XXXXXX")))
          (dynamic-wind
            (lambda ()
              #t)
            (lambda ()
              (proc dir))
            (lambda ()
              (false-if-exception (system* "rm" "-rf" dir))))))

(define (%lint-single-file file)
        "Run `semcp lint` on FILE inside an isolated temp session directory so
unrelated workspace files are never loaded or linted."
        (%with-temp-dir
          (lambda (sdir)
            (%run-semcp (list "--session" sdir "lint" file "--fail-on" "error" "--json")))))

(define (%lint-result-text raw)
        "Extract the \"result\" string from `semcp lint --json` output, tolerating
leading warning lines before the JSON payload."
        (let*
            ((lines (string-split raw #\newline))
             (parsed
               (or (%parse-json-safe raw)
                   (any
                     (lambda (line)
                       (and (string-prefix? "{" (string-trim line)) (%parse-json-safe line)))
                     (reverse lines)))))
          (and (pair? parsed)
               (let ((res (assoc-ref parsed "result"))) (and (string? res) res)))))

(define %lint-header-rx
        (make-regexp "^[0-9]+\\. \\[([A-Z]+)\\] (\\[[^]]*\\] )?(.+)$"))

(define
  (%flush-finding cur-level cur-rule cur-body acc)
  (if
      (and cur-level (string=? cur-level "ERROR") cur-rule)
    (let*
        ((body-str (string-join (reverse cur-body) "\n"))
         (key
           (if (string-null? body-str)
             cur-rule
             (string-append cur-rule "\n" body-str)))
         (disp
           (if (string-null? body-str)
             (string-append "[ERROR] " cur-rule)
             (string-append "[ERROR] " cur-rule "\n" body-str))))
      (cons (cons key disp) acc))
    acc))

(define (%parse-error-findings result-text)
        "Parse `semcp lint` result text into a list of (KEY . DISPLAY) pairs for
[ERROR] findings only. KEY strips finding index and AST node path so
pre-existing findings shifted by edits elsewhere still match."
        (if (string? result-text)
          (let loop
            ((lines (string-split result-text #\newline))
             (cur-level #f)
             (cur-rule #f)
             (cur-body '())
             (acc '()))
            (if (null? lines)
              (reverse (%flush-finding cur-level cur-rule cur-body acc))
              (let*
                  ((line (car lines)) (m (regexp-exec %lint-header-rx line)))
                (cond
                  (m
                    (loop (cdr lines) (match:substring m 1) (match:substring m 3) '()
                          (%flush-finding cur-level cur-rule cur-body acc)))
                  ((and cur-level (string-prefix? "   " line))
                    (loop (cdr lines) cur-level cur-rule (cons line cur-body) acc))
                  (else
                    (loop (cdr lines) #f #f '() (%flush-finding cur-level cur-rule cur-body acc)))))))
          '()))

(define (%remove-one-key key keys)
        (cond
          ((null? keys) '())
          ((string=? key (car keys)) (cdr keys))
          (else (cons (car keys) (%remove-one-key key (cdr keys))))))

(define
  (%diff-error-findings base-errors cand-errors)
  "Return findings in CAND-ERRORS not already accounted for by BASE-ERRORS
(multiset subtraction by finding key)."
  (let loop
    ((rest cand-errors) (rem-base (map car base-errors)) (added '()))
    (if (null? rest)
      (reverse added)
      (let ((entry (car rest)))
        (if (member (car entry) rem-base)
          (loop (cdr rest) (%remove-one-key (car entry) rem-base) added)
          (loop (cdr rest) rem-base (cons entry added)))))))

(define (%validate-lint-candidate file code)
        (let
            ((cand-res
               (%with-temp-dir
                 (lambda (tmp)
                   (let
                       ((cand-file (string-append tmp "/candidate.scm")))
                     (string->file cand-file code)
                     (%lint-single-file cand-file))))))
          (if (car cand-res)
            '((passed? . #t))
            (let
                ((cand-errors (%parse-error-findings (%lint-result-text (cdr cand-res)))))
              (cond
                ((null? cand-errors)
                  `((passed? . #f)
                    (error . ,(%extract-semcp-output (car cand-res) (cdr cand-res)))))
                ((file-exists? file)
                  (let*
                      ((base-res (%lint-single-file file))
                       (base-errors
                         (if (car base-res)
                           '()
                           (%parse-error-findings (%lint-result-text (cdr base-res)))))
                       (new-errors (%diff-error-findings base-errors cand-errors)))
                    (if (null? new-errors)
                      '((passed? . #t))
                      `((passed? . #f) (error . ,(string-join (map cdr new-errors) "\n\n"))))))
                (else `((passed? . #f) (error . ,(string-join (map cdr cand-errors) "\n\n")))))))))

(define*
  (make-semcp-lint-validator #:key (session-dir #f))
  "Return a `runtimes-verify' validator procedure that runs `semcp lint' on `.scm'
files in an isolated session and only fails on newly introduced [ERROR] findings."
  (lambda (ctx)
    (let
        ((file (assoc-ref ctx 'file)) (code (assoc-ref ctx 'code)))
      (if
          (and (semcp-available?) (string? file) (string-suffix? ".scm" file))
        (if (string? code)
          (%validate-lint-candidate file code)
          (if (file-exists? file)
            (let ((res (%lint-single-file file)))
              (if (car res)
                '((passed? . #t))
                `((passed? . #f) (error . ,(%extract-semcp-output (car res) (cdr res))))))
            '((passed? . #t))))
        '((passed? . #t))))))