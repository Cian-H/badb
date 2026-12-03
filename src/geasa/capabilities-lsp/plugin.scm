;;; (geasa capabilities-lsp plugin) — LSP Diagnostic Feedback
;;;
;;; Bridges the kernel to Language Servers (LSP 3.17 over stdio): spawns
;;; a server, performs the initialize handshake, opens text documents
;;; and collects `textDocument/publishDiagnostics' results so agents get
;;; compiler-grade feedback on generated code.
;;;
;;; Design notes:
;;;  * Uses Guile's (json) module for JSON-RPC serialization and parsing.
;;;  * A missing server binary degrades to a structured "server
;;;    unavailable" result instead of a crash.

(define-module (geasa capabilities-lsp plugin)
               #:use-module
               (ice-9 popen)
               #:use-module
               (rnrs bytevectors)
               #:use-module
               (rnrs io ports)
               #:use-module
               (json)
               #:use-module
               (badb kernel registry)
               #:use-module
               (geasa foundation-util plugin)
               #:export
               (make-lsp-client! lsp-shutdown!
                                 lsp-did-open!
                                 lsp-collect-diagnostics!
                                 lsp-diagnostics
                                 register-lsp-tools!))

;; ---- LSP transport -------------------------------------------------------

(define (%header-value headers name)
        (let loop
          ((hs headers))
          (cond
            ((null? hs) #f)
            (else
              (let*
                  ((line (car hs)) (colon (string-index line #\:)))
                (if
                    (and colon (string-ci=? (string-trim (string-take line colon)) name))
                  (string-trim (string-take-right line (- (string-length line) (+ colon 1))))
                  (loop (cdr hs))))))))

(define (%read-ready? port deadline)
        "Return #t when PORT has input available before DEADLINE (an absolute
internal-time-units timestamp); #f on timeout."
        (let
            ((remaining (- deadline (get-internal-real-time))))
          (if (<= remaining 0)
            #f
            (or
              (catch #t
                (lambda ()
                  (char-ready? port))
                (lambda _
                  #f))
              (pair?
                (car
                  (select (list port)
                          '()
                          '()
                          (quotient remaining internal-time-units-per-second)
                          (modulo remaining internal-time-units-per-second))))))))

(define*
  (%read-message! port #:optional deadline)
  "Read one LSP message; returns its JSON body as a string, or #f on EOF.
When DEADLINE (absolute internal-time-units timestamp) is given, also
returns #f when the message is not fully readable by then."
  (let loop
    ((headers '()))
    (let
        ((line
           (if
               (and deadline (not (%read-ready? port deadline)))
             'eof
             (%read-header-line! port deadline))))
      (cond
        ((eof-object? line) #f)
        ((string-null? line)
          (let
              ((n (string->number (or (%header-value headers "content-length") "0"))))
            (if (and (exact-integer? n) (> n 0))
              (if
                  (and deadline (not (%read-ready? port deadline)))
                #f
                (let ((bv (get-bytevector-n port n)))
                  (if
                      (or (eof-object? bv) (< (bytevector-length bv) n))
                    #f
                    (utf8->string bv))))
              "")))
        (else (loop (cons line headers)))))))

(define (%lsp-write! client body)
        "Frame and send BODY (a complete JSON string) over the client output pipe."
        (let*
            ((out (assq-ref client 'out))
             (body-bv (string->utf8 body))
             (hdr-bv
               (string->utf8
                 (format #f "Content-Length: ~a\r\n\r\n" (bytevector-length body-bv)))))
          (put-bytevector out hdr-bv)
          (put-bytevector out body-bv)
          (force-output out)))

(define %lsp-next-id (make-parameter 1))

(define (%lsp-request! client method params)
        (let ((id (%lsp-next-id)))
          (%lsp-next-id (+ id 1))
          (%lsp-write! client
                       (scm->json-string
                         `((jsonrpc . "2.0") (id . ,id) (method . ,method) (params . ,params))))))

(define (%lsp-notify! client method params)
        (%lsp-write! client
                     (scm->json-string
                       `((jsonrpc . "2.0")
                         (method . ,method)
                         (params . ,params)))))

;; ---- client lifecycle ----------------------------------------------------

(define (make-lsp-client! server-cmd)
        "Spawn SERVER-CMD (list of argv strings) and perform the LSP
initialize handshake.  Returns a client handle."
        (let
            ((prog (and (pair? server-cmd) (car server-cmd))))
          (unless
              (and (string? prog)
                   (not (string-null? prog))
                   (if (string-index prog #\/)
                     (access? prog X_OK)
                     (search-path (parse-path (or (getenv "PATH") "")) prog)))
            (scm-error 'lsp-unavailable
                       "make-lsp-client!"
                       "LSP server binary unavailable: ~s"
                       (list server-cmd)
                       #f)))
        (call-with-values
          (lambda ()
            (pipeline (list server-cmd)))
          (lambda (in-port out-port pids)
            (false-if-exception (setvbuf in-port 'none))
            (let
                ((client
                   `((in . ,in-port) (out . ,out-port) (pid . ,(and (pair? pids) (car pids))))))
              (catch #t
                (lambda ()
                  (%lsp-request! client
                                 "initialize"
                                 '((processId . null) (rootUri . null) (capabilities . ())))
                  (unless (%drain-response! in-port)
                    (scm-error 'lsp-unavailable
                               "make-lsp-client!"
                               "EOF during LSP initialize handshake: ~s"
                               (list server-cmd)
                               #f))
                  (%lsp-notify! client "initialized" '())
                  client)
                (lambda args
                  (lsp-shutdown! client)
                  (apply throw args)))))))

(define (%drain-response! port)
        ;; Read messages until a JSON-RPC response (with an id) or EOF arrives.
        (let loop
          ()
          (let ((msg (%read-message! port)))
            (cond
              ((not msg) #f)
              ((false-if-exception
                 (let ((obj (json-string->scm msg))) (and (pair? obj) (assoc "id" obj))))
                msg)
              (else (loop))))))

(define (lsp-shutdown! client)
        "Send shutdown/exit, close transport pipes, and reap the server process."
        (let
            ((in-port (and (pair? client) (assq-ref client 'in)))
             (out-port (and (pair? client) (assq-ref client 'out)))
             (pid (and (pair? client) (assq-ref client 'pid))))
          (false-if-exception
            (begin (%lsp-request! client "shutdown" 'null)
                   (%lsp-notify! client "exit" 'null)))
          (when (port? out-port) (false-if-exception (close-port out-port)))
          (when (port? in-port) (false-if-exception (close-port in-port)))
          (when (and (exact-integer? pid) (> pid 0))
            (false-if-exception (%reap-lsp-pid! pid)))))

;; ---- document diagnostics --------------------------------------------------

(define*
  (lsp-did-open! client uri text #:optional (lang "c"))
  "Publish an open-document notification for URI with contents TEXT."
  (let
      ((doc-uri
         (if (string-contains uri "://")
           uri
           (string-append "file://"
                          (catch #t
                            (lambda ()
                              (canonicalize-path uri))
                            (lambda _
                              uri))))))
    (%lsp-notify! client
                  "textDocument/didOpen"
                  `((textDocument .
                                  ((uri . ,doc-uri) (languageId . ,(or lang "c")) (version . 1) (text . ,text)))))))

(define*
  (lsp-collect-diagnostics! client #:key (timeout 5.0))
  "Read server messages until a publishDiagnostics notification or
TIMEOUT seconds elapse.  Returns the diagnostics list, or '() on timeout/EOF."
  (let
      ((port (assq-ref client 'in))
       (deadline
         (+ (get-internal-real-time)
            (* 1.0
               internal-time-units-per-second
               (if (real? timeout)
                 timeout
                 5.0)))))
    (let loop
      ()
      (if (>= (get-internal-real-time) deadline)
        '()
        (let
            ((ready?
               (catch #t
                 (lambda ()
                   (pair? (car (select (list port) '() '() 0 200000))))
                 (lambda _
                   #t))))
          (if ready?
            (let ((msg (%read-message! port deadline)))
              (cond
                ((eof-object? msg) '())
                ((not msg) '())
                ((%diagnostics-of msg) => values)
                (else (loop))))
            (loop)))))))

(define (%diagnostics-of body)
        (and (string? body)
             (false-if-exception
               (let* ((obj (json-string->scm body))
                      (params (and (pair? obj) (assoc-ref obj "params")))
                      (diags (and (pair? params) (assoc-ref params "diagnostics"))))
                 (cond
                   ((vector? diags) (vector->list diags))
                   ((list? diags) diags)
                   (else #f))))))

;; ---- public tool surface ---------------------------------------------------

(define %lang->server-cmd
        '(("c" . ("clangd" "--log=error"))
          ("h" . ("clangd" "--log=error"))
          ("cpp" . ("clangd" "--log=error"))
          ("c++" . ("clangd" "--log=error"))
          ("objc" . ("clangd" "--log=error"))
          ("rust" . ("rust-analyzer"))
          ("python" . ("pylsp"))
          ("go" . ("gopls"))
          ("typescript" . ("typescript-language-server" "--stdio"))
          ("javascript" . ("typescript-language-server" "--stdio"))))

(define (%server-cmd-for-lang lang)
        "Map LANG (case-insensitive) to a language-server command line, or #f
when no server is configured for it."
        (let ((l (string-downcase (or lang "c"))))
          (or (assoc-ref %lang->server-cmd l)
              (and
                (member l '("c" "h" "cpp" "c++" "hpp" "objc" "objcpp"))
                (list "clangd" "--log=error"))
              #f)))

(define*
  (lsp-diagnostics file-path #:key (lang "c"))
  "Analyse FILE-PATH with the configured language server and return
diagnostics as a plain string report (one finding per line)."
  (catch #t
    (lambda ()
      (let ((server-cmd (%server-cmd-for-lang lang)))
        (if server-cmd
          (let*
              ((text (call-with-input-file file-path get-string-all))
               (client (make-lsp-client! server-cmd)))
            (dynamic-wind
              (lambda ()
                #t)
              (lambda ()
                (lsp-did-open! client file-path text lang)
                (let ((diags (lsp-collect-diagnostics! client)))
                  (if (null? diags)
                    "no diagnostics"
                    (string-join (map %format-diagnostic diags) "\n"))))
              (lambda ()
                (lsp-shutdown! client))))
          (format #f "lsp: no language server configured for lang ~s" lang))))
    (lambda _args
      "lsp: server unavailable or document unreadable")))

(define (%format-diagnostic d)
        (let*
            ((rng (and (list? d) (assoc-ref d "range")))
             (start (and (list? rng) (assoc-ref rng "start")))
             (line (or (assoc-ref d "line") (and (list? start) (assoc-ref start "line"))))
             (col
               (or (assoc-ref d "column") (and (list? start) (assoc-ref start "character")))))
          (format #f "line ~a, col ~a: ~a" line col (assoc-ref d "message"))))

;; ---- tool registration ------------------------------------------------------

(define (register-lsp-tools! reg)
        "Register the lsp capability tools in registry REG."
        (registry-attach!
          reg "lsp_diagnostics"
          (lambda (args)
            (with-tool-args args ((file file "")
                                  (lang lang "c"))
                            (lsp-diagnostics file #:lang lang)))
          #:metadata %lsp-diagnostics-schema))

(define %lsp-diagnostics-schema
        `((name . "lsp_diagnostics")
          (description . "Run the language server over a source file and return diagnostics.")
          (parameters . ((type . "object")
                         (properties . ((file . ((type . "string")))
                                        (lang . ((type . "string")))))
                         (required . #("file"))))
          (_badb_defer . #t)))
(define (%reap-lsp-pid! pid)
        "Non-blockingly reap PID with SIGTERM/SIGKILL escalation if still alive."
        (let ((r1 (waitpid pid WNOHANG)))
          (when (and (pair? r1) (zero? (car r1)))
            (usleep 20000)
            (let ((r2 (waitpid pid WNOHANG)))
              (when (and (pair? r2) (zero? (car r2)))
                (kill pid SIGTERM)
                (usleep 20000)
                (let ((r3 (waitpid pid WNOHANG)))
                  (when (and (pair? r3) (zero? (car r3)))
                    (kill pid SIGKILL)
                    (waitpid pid))))))))

(define*
  (%read-header-line! port #:optional deadline)
  "Read one LF-terminated LSP header line from PORT, stripping trailing CR.
When DEADLINE (absolute internal-time-units) is given, returns an EOF
object when no byte is readable by then."
  (let lp
    ((acc '()))
    (let
        ((b
           (if
               (and deadline (not (%read-ready? port deadline)))
             'eof
             (get-u8 port))))
      (cond
        ((eof-object? b)
          (if (null? acc)
            b
            (utf8->string (u8-list->bytevector (reverse acc)))))
        ((= b 10)
          (let
              ((trimmed
                 (if (and (pair? acc) (= (car acc) 13))
                   (cdr acc)
                   acc)))
            (utf8->string (u8-list->bytevector (reverse trimmed)))))
        (else (lp (cons b acc)))))))