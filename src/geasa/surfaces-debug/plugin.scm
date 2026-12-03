;;; (geasa surfaces-debug plugin) — /debug Menu, State Dumps & Guile Runtime Hooks

(define-module (geasa surfaces-debug plugin)
               #:use-module
               (geasa foundation-log plugin)
               #:use-module
               (badb kernel registry)
               #:use-module
               (badb kernel journal)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 pretty-print)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (ice-9 threads)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-19)
               #:export
               (debug-menu-items debug-help-text
                                 default-debug-dump-path
                                 dump-chat-transcript!
                                 dump-raw-trajectory!
                                 build-full-state-snapshot
                                 dump-full-state!
                                 format-guile-runtime-info
                                 run-guile-gc!
                                 toggle-debug-logging!
                                 read-error-log-tail
                                 redact-known-secrets))

(define (debug-menu-items)
        "Return menu items for the interactive /debug menu."
        (list (cons (cons "Dump chat (transcript)"
                          "Export formatted conversation transcript (.txt)")
                    '(debug-action . "dump-chat"))
              (cons (cons "Dump trajectory (raw)"
                          "Export raw llm-history as stored in program (.scm)")
                    '(debug-action . "dump-trajectory"))
              (cons (cons "Dump full state"
                          "Export entire application & Guile state (.scm)")
                    '(debug-action . "dump-state"))
              (cons (cons "Guile runtime info"
                          "Show Guile version, GC heap, threads & debug status")
                    '(debug-action . "runtime-info"))
              (cons (cons "Run GC"
                          "Trigger Guile garbage collection & report heap delta")
                    '(debug-action . "gc"))
              (cons (cons "Toggle debug log"
                          "Toggle BADB_DEBUG (.badb/errors.log) at runtime")
                    '(debug-action . "toggle-log"))
              (cons (cons "View error log"
                          "Show recent lines from .badb/errors.log")
                    '(debug-action . "error-log"))))

(define (debug-help-text)
        "Return usage help for /debug subcommands."
        (string-append
          "Usage: /debug [SUBCOMMAND] [ARGS]\n"
          "Subcommands:\n"
          "  (no args)              Open interactive /debug menu\n"
          "  dump-chat [PATH]       Export formatted chat transcript\n"
          "  dump-trajectory [PATH] Export raw llm-history trajectory (.scm)\n"
          "  dump-state [PATH]      Export full application & runtime state (.scm)\n"
          "  runtime-info           Show Guile VM, GC heap & thread diagnostics\n"
          "  gc                     Run garbage collection & report heap stats\n"
          "  toggle-log             Toggle BADB_DEBUG (.badb/errors.log)\n"
          "  error-log [N]          Show last N lines of .badb/errors.log (default 25)"))

(define* (default-debug-dump-path kind #:optional (ext "scm"))
         "Return a timestamped dump path under .badb/ for KIND and EXT."
         (string-append ".badb/"
                        kind
                        "-"
                        (date->string (current-date 0) "~Y~m~dT~H~M~SZ")
                        "."
                        ext))

(define (resolve-dump-target path kind ext)
        (if (and (string? path)
                 (not (string-null? (string-trim-both path))))
          (string-trim-both path)
          (default-debug-dump-path kind ext)))

(define (safe-write-file path writer-fn)
        "Ensure parent directory for PATH exists and call WRITER-FN with output port.
Returns (ok . PATH) on success or (err . MESSAGE) on failure."
        (catch #t
          (lambda ()
            (ensure-directory! (dirname path))
            (call-with-output-file path writer-fn)
            (cons 'ok path))
          (lambda (key . args)
            (cons 'err (format #f "Dump failed (~a): ~s" key args)))))

(define (string-replace-all s needle replacement)
        "Return S with every occurrence of NEEDLE replaced by REPLACEMENT.
Single pass: scans S once with string-contains and joins the pieces, so
redaction over a whole transcript is linear instead of quadratic."
        (let ((nlen (string-length needle)))
          (if (or (not (string? s)) (zero? nlen))
            s
            (let loop
              ((i 0) (acc '()))
              (let ((idx (string-contains s needle i)))
                (if idx
                  (loop (+ idx nlen) (cons replacement (cons (substring s i idx) acc)))
                  (string-join (reverse (cons (substring s i) acc)) "")))))))

(define (redact-known-secrets obj secrets)
        "Return a copy of OBJ with every occurrence of each string in SECRETS
replaced by \"***REDACTED***\". Walks pairs and vectors recursively so message
histories embedding raw tool output (e.g. file reads containing api-keys)
are scrubbed before being written to disk. Non-string leaves (symbols,
numbers, booleans, records) are returned unchanged."
        (let
            ((active
               (filter
                 (lambda (s)
                   (and (string? s) (not (string-null? s))))
                 secrets)))
          (let scrub
            ((obj obj))
            (cond
              ((string? obj)
                (fold
                  (lambda (secret s)
                    (string-replace-all s secret "***REDACTED***"))
                  obj
                  active))
              ((pair? obj) (cons (scrub (car obj)) (scrub (cdr obj))))
              ((vector? obj) (list->vector (map scrub (vector->list obj))))
              (else obj)))))

(define*
  (dump-chat-transcript! messages format-fn #:optional path #:key (secrets '()))
  "Dump formatted conversation MESSAGES using FORMAT-FN to PATH.
Defaults to .badb/conversation-<timestamp>.txt. SECRETS are redacted from
MESSAGES before formatting, since rendered tool output can embed raw key
material."
  (safe-write-file
    (resolve-dump-target path "conversation" "txt")
    (lambda (port)
      (display (format-fn (redact-known-secrets messages secrets)) port))))

(define*
  (dump-raw-trajectory! llm-history
                        #:optional
                        path
                        #:key
                        (metadata '())
                        (secrets '()))
  "Dump raw LLM-HISTORY (as stored internally) to PATH using pretty-print.
Defaults to .badb/trajectory-<timestamp>.scm. SECRETS are redacted from the
history before it is written: tool results can embed raw key material (e.g.
api-keys read from config or state files)."
  (safe-write-file
    (resolve-dump-target path "trajectory" "scm")
    (lambda (port)
      (format port ";;; badb raw LLM trajectory dump~%")
      (format port ";;; timestamp: ~a~%" (current-iso8601-timestamp))
      (format port
              ";;; entries: ~a~%"
              (if (list? llm-history)
                (length llm-history)
                0))
      (for-each
        (lambda (kv)
          (when (pair? kv) (format port ";;; ~a: ~a~%" (car kv) (cdr kv))))
        metadata)
      (newline port)
      (pretty-print (redact-known-secrets llm-history secrets) port))))

(define (safe-registry-snapshot reg)
        (if (registry? reg)
          `((count . ,(registry-count reg))
            (features . ,(registry-list reg)))
          #f))

(define* (safe-journal-snapshot jrn #:optional (limit 50))
         (if (journal? jrn)
           (let* ((entries (catch #t
                             (lambda () (journal-entries jrn))
                             (lambda _ '())))
                  (total (length entries))
                  (recent (if (> total limit)
                            (drop entries (- total limit))
                            entries)))
             `((path . ,(journal-path jrn))
               (total-entries . ,total)
               (recent-entries . ,recent)))
           #f))

(define*
  (build-full-state-snapshot #:key
                             (state-alist '())
                             (config-alist '())
                             (registry #f)
                             (journal #f)
                             (llm-history '())
                             (messages '())
                             (secrets '()))
  "Build a serializable alist capturing the full application & Guile state.
SECRETS are redacted from LLM-HISTORY and MESSAGES, whose tool results can
embed raw key material (e.g. api-keys read from config files)."
  (let
      ((hist (redact-known-secrets llm-history secrets))
       (msgs (redact-known-secrets messages secrets)))
    `((timestamp . ,(current-iso8601-timestamp))
      (guile-version . ,(version))
      (pid . ,(getpid))
      (cwd . ,(getcwd))
      (debug-logging? .
                      ,(let ((v (getenv "BADB_DEBUG"))) (and (string? v) (not (string-null? v)))))
      (tui-state . ,state-alist)
      (config . ,config-alist)
      (registry . ,(safe-registry-snapshot registry))
      (journal . ,(safe-journal-snapshot journal))
      (llm-history-count .
                         ,(if (list? hist)
                            (length hist)
                            0))
      (llm-history . ,hist)
      (messages-count .
                      ,(if (list? msgs)
                         (length msgs)
                         0))
      (messages . ,msgs)
      (guile-runtime .
                     ((gc-stats . ,(gc-stats))
                      (thread-count . ,(length (all-threads)))
                      (load-path-count . ,(length %load-path)))))))

(define* (dump-full-state! snapshot #:optional path)
         "Write full application SNAPSHOT alist to PATH using pretty-print.
Defaults to .badb/state-<timestamp>.scm."
         (safe-write-file
           (resolve-dump-target path "state" "scm")
           (lambda (port)
             (format port ";;; badb full application state dump~%")
             (format port ";;; timestamp: ~a~%~%" (current-iso8601-timestamp))
             (pretty-print snapshot port))))

(define (format-bytes n)
        (cond
          ((not (number? n)) "n/a")
          ((>= n (* 1024 1024)) (format #f "~,2f MiB" (/ n (* 1024.0 1024.0))))
          ((>= n 1024) (format #f "~,1f KiB" (/ n 1024.0)))
          (else (format #f "~a B" n))))

(define (format-guile-runtime-info)
        "Return a human-readable summary of Guile VM, GC heap, and thread state."
        (let* ((stats (gc-stats))
               (heap (assq-ref stats 'heap-size))
               (free (assq-ref stats 'heap-free-size))
               (live (and (number? heap) (number? free) (- heap free)))
               (gc-times (assq-ref stats 'gc-times))
               (dbg (getenv "BADB_DEBUG"))
               (dbg-on? (and (string? dbg) (not (string-null? dbg)))))
          (format #f
                  (string-append
                    "Guile Runtime Info:\n"
                    "  version:    ~a\n"
                    "  pid:        ~a\n"
                    "  cwd:        ~a\n"
                    "  threads:    ~a\n"
                    "  heap size:  ~a (live: ~a, free: ~a)\n"
                    "  gc runs:    ~a\n"
                    "  load paths: ~a\n"
                    "  BADB_DEBUG: ~a (~a)")
                  (version)
                  (getpid)
                  (getcwd)
                  (length (all-threads))
                  (format-bytes heap)
                  (format-bytes live)
                  (format-bytes free)
                  (or gc-times "n/a")
                  (length %load-path)
                  (if dbg-on? "enabled" "disabled")
                  (default-error-log-path))))

(define (run-guile-gc!)
        "Run (gc) and return a summary of heap size before and after."
        (let* ((before (gc-stats))
               (b-heap (assq-ref before 'heap-size))
               (b-free (assq-ref before 'heap-free-size))
               (b-live (and (number? b-heap) (number? b-free) (- b-heap b-free))))
          (gc)
          (let* ((after (gc-stats))
                 (a-heap (assq-ref after 'heap-size))
                 (a-free (assq-ref after 'heap-free-size))
                 (a-live (and (number? a-heap) (number? a-free) (- a-heap a-free))))
            (format #f
                    "GC complete: live ~a -> ~a (heap ~a -> ~a, free ~a -> ~a)"
                    (format-bytes b-live)
                    (format-bytes a-live)
                    (format-bytes b-heap)
                    (format-bytes a-heap)
                    (format-bytes b-free)
                    (format-bytes a-free)))))

(define (toggle-debug-logging!)
        "Toggle BADB_DEBUG at runtime. Returns (ENABLED? . MESSAGE)."
        (let* ((cur (getenv "BADB_DEBUG"))
               (currently-on? (and (string? cur) (not (string-null? cur)))))
          (if currently-on?
            (begin
              (setenv "BADB_DEBUG" #f)
              (cons #f (format #f "Debug logging disabled (BADB_DEBUG unset).")))
            (begin
              (setenv "BADB_DEBUG" "1")
              (log-error! "Debug logging enabled via /debug toggle-log" "surfaces-debug")
              (cons #t (format #f "Debug logging enabled (BADB_DEBUG=1, log: ~a)."
                               (default-error-log-path)))))))

(define* (read-error-log-tail #:optional (path (default-error-log-path)) (max-lines 25))
         "Read up to MAX-LINES trailing lines from PATH and return a formatted string."
         (if (not (file-exists? path))
           (format #f "No error log found at ~a (enable with /debug toggle-log)." path)
           (catch #t
             (lambda ()
               (let ((lines
                       (call-with-input-file path
                                             (lambda (port)
                                               (let loop ((acc '()))
                                                         (let ((line (read-line port)))
                                                           (if (eof-object? line)
                                                             (reverse acc)
                                                             (loop (cons line acc)))))))))
                 (if (null? lines)
                   (format #f "Error log at ~a is empty." path)
                   (let* ((total (length lines))
                          (tail (if (> total max-lines)
                                  (drop lines (- total max-lines))
                                  lines)))
                     (format #f "Error log (~a, showing ~a/~a lines):\n~a"
                             path
                             (length tail)
                             total
                             (string-join tail "\n"))))))
             (lambda (key . args)
               (format #f "Failed to read error log ~a (~a): ~s" path key args)))))
