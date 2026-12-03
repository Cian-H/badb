;;; badb — HTTP Transport & Mock Provider Stubs
;;;
;;; Parameterized HTTP transport primitives, curl fallback pipelines,
;;; and mock test injection hooks.

(define-module (geasa providers-model mock)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (web client)
               #:use-module
               (web uri)
               #:use-module
               (web response)
               #:use-module
               (web http)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 popen)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (ice-9 optargs)
               #:use-module
               (rnrs bytevectors)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (ice-9 threads)
               #:export
               (%request-timeout-seconds
                 %request-connect-timeout-seconds
                 %stream-timeout-seconds
                 curl-timeout-args
                 curl-header-args
                 curl-collect-output!
                 curl-output->response
                 curl-http-post
                 gnutls-unavailable?
                 default-http-post
                 current-http-post
                 curl-http-get
                 default-http-get
                 register-stream-killer!
                 unregister-stream-killer!
                 kill-stream-subprocesses!
                 current-http-get))

;;;
;;; HTTP Request Execution & Timeout Management
;;;
(define %request-timeout-seconds
        (make-parameter (or (and=> (getenv "BADB_REQUEST_TIMEOUT") string->number) 300)))

(define %request-connect-timeout-seconds
        (make-parameter
          (or (and=> (getenv "BADB_REQUEST_CONNECT_TIMEOUT") string->number) 30)))

(define %stream-timeout-seconds
        ;; Stream-only overall deadline for streaming (SSE) requests, from
        ;; BADB_STREAM_TIMEOUT; 0 (the default) means unlimited, so long-lived
        ;; streams are not cut off by the shared request timeout.
        (make-parameter (or (and=> (getenv "BADB_STREAM_TIMEOUT") string->number) 0)))

(define* (curl-timeout-args #:key (total #f))
         "Build curl timeout flags: a bounded connect timeout plus an overall
request deadline (TOTAL when given, otherwise %request-timeout-seconds);
either flag is omitted when its value is 0 or negative."
         (let
             ((connect (%request-connect-timeout-seconds))
              (total (or total (%request-timeout-seconds))))
           (append
             (if (and (number? connect) (> connect 0))
               (list "--connect-timeout" (number->string (inexact->exact connect)))
               '())
             (if (and (number? total) (> total 0))
               (list "--max-time" (number->string (inexact->exact total)))
               '()))))

(define %stream-killers (make-weak-key-hash-table 7))

(define %stream-killers-lock (make-mutex))

(define (register-stream-killer! thread killer)
        "Register KILLER as the procedure that terminates THREAD's in-flight
streaming HTTP transport subprocess, so a read blocked on its output pipe
unblocks with EOF once KILLER runs."
        (with-mutex %stream-killers-lock (hash-set! %stream-killers thread killer)))

(define (unregister-stream-killer! thread)
        "Drop any streaming transport killer registered for THREAD."
        (with-mutex %stream-killers-lock (hash-remove! %stream-killers thread)))

(define (kill-stream-subprocesses! thread)
        "Invoke the streaming transport killer registered for THREAD, if any.
Returns #t when a killer ran, #f when THREAD has no in-flight stream."
        (let
            ((killer (with-mutex %stream-killers-lock (hash-ref %stream-killers thread #f))))
          (if (procedure? killer)
            (begin
              (catch #t
                (lambda ()
                  (killer))
                (lambda _
                  #f))
              #t)
            #f)))

(define (curl-header-args headers accept)
        "Build curl -H argument pairs from HEADERS, coercing header values and
substituting ACCEPT for the accept header."
        (append-map
          (lambda (h)
            (let* ((key (car h)) (val (cdr h))
                   (str-val
                     (cond
                       ((string? val) val)
                       ((and (eq? key 'authorization) (pair? val)) (format #f "Bearer ~a" (cadr val)))
                       ((eq? key 'content-type) "application/json; charset=utf-8")
                       ((eq? key 'accept) accept)
                       (else (format #f "~a" val)))))
              (list "-H" (format #f "~a: ~a" key str-val))))
          (or headers '())))

(define (delete-file-quietly path)
        "Delete file PATH if present, ignoring any error."
        (catch #t
          (lambda ()
            (delete-file path))
          (lambda _
            #f)))

(define (write-curl-header-file headers accept)
        "Render HEADERS (with ACCEPT substituted for the accept header) as curl
-H lines in a fresh 0600 temp file, returning (values argv path) where argv
is the fragment (list \"-H\" \"@<path>\"). Header values — including bearer
API keys — never appear in the curl process argv, where they would be
world-readable via ps and /proc. Requires curl >= 7.55 for -H @file."
        (let*
            ((pairs (curl-header-args headers accept))
             (lines
               (let loop
                 ((rest pairs) (acc '()))
                 (cond
                   ((null? rest) (reverse acc))
                   ((and (pair? (cdr rest)) (string=? (car rest) "-H"))
                     (loop (cddr rest) (cons (cadr rest) acc)))
                   (else (loop (cdr rest) acc)))))
             (port
               (mkstemp
                 (string-append (or (getenv "TMPDIR") "/tmp") "/badb-curl-headers-XXXXXX")))
             (path (port-filename port)))
          (for-each
            (lambda (line)
              (display line port)
              (newline port))
            lines)
          (force-output port)
          (close-port port)
          (values (list "-H" (string-append "@" path)) path)))

(define
  (call-with-curl-header-file headers accept thunk)
  "Write the curl header lines for HEADERS to a 0600 temp file, call
(THUNK argv path) with the -H @file argv fragment, and delete the temp file
when THUNK returns or raises. Use for one-shot (non-streaming) requests;
streaming requests keep the file until the response port closes and use
write-curl-header-file directly."
  (call-with-values
    (lambda ()
      (write-curl-header-file headers accept))
    (lambda (argv path)
      (dynamic-wind
        (lambda ()
          #f)
        (lambda ()
          (thunk argv path))
        (lambda ()
          (delete-file-quietly path))))))

(define (make-piped-stream-port in pids cleanup)
        "Wrap IN port so that closing the stream runs the no-argument CLEANUP
thunk (e.g. deleting the temp header file), reaps the child pipeline PIDS,
and unregisters the stream killer."
        (make-soft-port
          (vector
            (lambda (c)
              (write-char c in))
            (lambda (s)
              (display s in))
            (lambda ()
              (force-output in))
            (lambda ()
              (read-char in))
            (lambda ()
              (unregister-stream-killer! (current-thread))
              (catch #t
                (lambda ()
                  (cleanup))
                (lambda _
                  #f))
              (close-port-if-open in)
              (for-each
                (lambda (p)
                  (catch 'system-error
                    (lambda ()
                      (waitpid p))
                    (lambda _
                      #f)))
                pids)))
          "r"))

(define (curl-collect-output! in pids)
        "Read the remaining output of a curl pipeline from IN, close it, reap the
child PIDS, and return the captured output string."
        (let ((out-str (read-string in)))
          (close-port in)
          (for-each
            (lambda (p)
              (catch 'system-error
                (lambda () (waitpid p))
                (lambda _ #f)))
            pids)
          (or out-str "")))

(define (curl-output->response out-str)
        "Split the trailing status code appended by curl's -w option from OUT-STR
and return (values response body-text)."
        (let* ((trimmed (or out-str ""))
               (last-nl (string-rindex trimmed #\newline))
               (code-str
                 (if last-nl
                   (substring trimmed (+ last-nl 1))
                   "200"))
               (body-text
                 (if last-nl
                   (substring trimmed 0 last-nl)
                   trimmed))
               (status-code (or (string->number (string-trim-both code-str)) 200)))
          (values (build-response #:code status-code) body-text)))

(define (safe-parse-header name val)
        "Parse HTTP header NAME with string VAL using (web http), returning
(NAME . parsed-val) when valid or #f if parsing or validation fails."
        (catch #t
          (lambda ()
            (let ((parsed (parse-header name val)))
              (and (valid-header? name parsed) (cons name parsed))))
          (lambda _
            #f)))

(define (read-curl-stream-response-headers port)
        "Read HTTP status line and response headers from a curl -i stream PORT,
skipping any 100 Continue preamble. Returns (values status-code headers-alist)."
        (let read-block
          ()
          (let ((status-line (read-line port)))
            (if (eof-object? status-line)
              (values 502 '())
              (let*
                  ((trimmed (string-trim-right status-line #\return))
                   (parts (string-split trimmed #\space))
                   (code (or (and (>= (length parts) 2) (string->number (cadr parts))) 200)))
                (let loop
                  ((hdrs '()))
                  (let ((line (read-line port)))
                    (if
                        (or (eof-object? line) (string-null? (string-trim-right line #\return)))
                      (if (= code 100)
                        (read-block)
                        (values code
                                (filter-map
                                  (lambda (header)
                                    (safe-parse-header (car header) (cdr header)))
                                  (reverse hdrs))))
                      (let*
                          ((h (string-trim-right line #\return)) (colon (string-index h #\:)))
                        (if colon
                          (let
                              ((k (string->symbol (string-downcase (string-trim-both (substring h 0 colon)))))
                               (v (string-trim-both (substring h (+ colon 1)))))
                            (loop (cons (cons k v) hdrs)))
                          (loop hdrs)))))))))))

(define*
  (curl-http-post uri #:key body headers (streaming? #f))
  "Execute an HTTP POST using curl subprocess via stdin pipeline. Used as a transparent fallback
when Guile GnuTLS is not available for HTTPS requests.
Streams payload directly over standard input without temporary files, captures real HTTP status codes.
Header values (including the bearer API key) are passed via a 0600 temp file (-H @file), never as
process argv. The streaming branch bounds the stream with %stream-timeout-seconds
(BADB_STREAM_TIMEOUT, default 0 = unlimited) instead of the shared request deadline, so long-lived
SSE streams are not cut off mid-flight; the connect timeout applies to both branches."
  (let*
      ((url
         (if (string? uri)
           uri
           (uri->string uri)))
       (accept
         (if streaming?
           "text/event-stream"
           "application/json"))
       (body-str
         (cond
           ((string? body) body)
           ((bytevector? body) (utf8->string body))
           (else ""))))
    (if streaming?
      (call-with-values
        (lambda ()
          (write-curl-header-file headers accept))
        (lambda (header-args header-file)
          (let
              ((cmd
                 (append
                   (list "curl" "-s" "-i" "-N" "-X" "POST" url "--data-binary" "@-")
                   (curl-timeout-args #:total (%stream-timeout-seconds))
                   header-args)))
            (call-with-values
              (lambda ()
                (pipeline (list cmd)))
              (lambda (in out pids)
                (display body-str out)
                (close-port out)
                (let
                    ((drop-header-file!
                       (lambda ()
                         (delete-file-quietly header-file))))
                  (register-stream-killer! (current-thread)
                                           (lambda ()
                                             (for-each
                                               (lambda (p)
                                                 (catch 'system-error
                                                   (lambda ()
                                                     (kill p SIGTERM))
                                                   (lambda _
                                                     #f)))
                                               pids)
                                             (drop-header-file!)))
                  (call-with-values
                    (lambda ()
                      (read-curl-stream-response-headers in))
                    (lambda (status-code resp-headers)
                      (values
                        (build-response #:code status-code #:headers resp-headers)
                        (make-piped-stream-port in pids drop-header-file!))))))))))
      (call-with-curl-header-file headers
                                  accept
                                  (lambda (header-args _path)
                                    (let
                                        ((cmd
                                           (append
                                             (list "curl"
                                                   "-s"
                                                   "-w"
                                                   (format #f "~a%{http_code}" #\newline)
                                                   "-X"
                                                   "POST"
                                                   url
                                                   "--data-binary"
                                                   "@-")
                                             (curl-timeout-args)
                                             header-args)))
                                      (call-with-values
                                        (lambda ()
                                          (pipeline (list cmd)))
                                        (lambda (in out pids)
                                          (display body-str out)
                                          (close-port out)
                                          (curl-output->response (curl-collect-output! in pids))))))))))

(define (gnutls-unavailable? key args)
        "Return #t when a web client exception (KEY, ARGS) indicates missing GnuTLS
support for HTTPS requests."
        (or (eq? key 'gnutls-not-available)
            (and (pair? args) (string? (car args)) (string-contains (car args) "gnutls"))))

(define*
  (default-http-post uri #:key body headers (streaming? #f))
  "Dispatch HTTP POST to the bounded curl transport when a request timeout is
configured (BADB_REQUEST_TIMEOUT seconds, default 300), otherwise to the web
client with a curl fallback for missing gnutls: the web client has no timeout
support, so it is only usable when requests are allowed to run unbounded."
  (if (> (%request-timeout-seconds) 0)
    (curl-http-post uri #:body body #:headers headers #:streaming? streaming?)
    (catch #t
      (lambda ()
        (http-post uri #:body body #:headers headers #:streaming? streaming?))
      (lambda (key . args)
        (if (gnutls-unavailable? key args)
          (curl-http-post uri #:body body #:headers headers #:streaming? streaming?)
          (apply throw key args))))))

(define current-http-post
        (make-parameter default-http-post))

(define* (curl-http-get uri #:key headers)
         "Execute an HTTP GET using a curl subprocess. Used as a transparent fallback
when Guile GnuTLS is not available for HTTPS requests.
Captures real HTTP status codes. Header values (including any bearer API key)
are passed via a 0600 temp file (-H @file), never as process argv."
         (let*
             ((url
                (if (string? uri)
                  uri
                  (uri->string uri))))
           (call-with-curl-header-file headers
                                       "application/json"
                                       (lambda (header-args _path)
                                         (let
                                             ((cmd
                                                (append
                                                  (list "curl" "-s" "-w" (format #f "~a%{http_code}" #\newline) url)
                                                  (curl-timeout-args)
                                                  header-args)))
                                           (call-with-values
                                             (lambda ()
                                               (pipeline (list cmd)))
                                             (lambda (in out pids)
                                               (close-port out)
                                               (curl-output->response (curl-collect-output! in pids)))))))))

(define* (default-http-get uri #:key headers)
         "Dispatch HTTP GET to web client, falling back to curl if gnutls is not available."
         (catch #t
           (lambda ()
             (http-get uri #:headers headers))
           (lambda (key . args)
             (if (gnutls-unavailable? key args)
               (curl-http-get uri #:headers headers)
               (apply throw key args)))))

(define current-http-get
        (make-parameter default-http-get))
