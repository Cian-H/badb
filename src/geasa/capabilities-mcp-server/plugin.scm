;;; badb/capabilities/mcp-server.scm — Minimal MCP (Model Context Protocol) server core.
;;;
;;; Serves MCP over stdio using line-delimited JSON-RPC 2.0, the same
;;; transport badb's own MCP client (geasa capabilities-mcp plugin) speaks. Servers built on
;;; this core (the filetree MCP, etc.) provide a TOOL list and
;;; handlers; the core owns the protocol: the initialize handshake,
;;; tools/list, tools/call dispatch, ping, and response framing.
;;;
;;; Every request gets exactly one response keyed by the request's id;
;;; notifications get none. Unknown methods get a JSON-RPC error. The
;;; server exits cleanly at EOF on stdin.

(define-module
  (geasa capabilities-mcp-server plugin)
  #:use-module
  (badb kernel ipc)
  #:use-module
  (json)
  #:use-module
  (ice-9 format)
  #:use-module
  (ice-9 rdelim)
  #:use-module
  (rnrs bytevectors)
  #:use-module
  (srfi srfi-9)
  #:use-module
  (web http)
  #:use-module
  (web request)
  #:use-module
  (web response)
  #:use-module
  (web server)
  #:export
  (<mcp-server> make-mcp-server
                mcp-server?
                mcp-server-name
                mcp-server-version
                mcp-server-tools
                mcp-server-handlers
                %mcp-default-protocol-version
                %mcp-supported-protocol-versions
                mcp-serve-stdio
                mcp-handle-http-request
                mcp-serve-http
                write-response!
                result-response
                error-response
                error-response-with-data
                handle-message))

;; An MCP server record descriptor and constructor
(define-record-type <mcp-server>
                    (make-mcp-server name version tools handlers)
                    mcp-server?
                    (name mcp-server-name)
                    (version mcp-server-version)
                    (tools mcp-server-tools)
                    (handlers mcp-server-handlers))

(define (server-ref server key)
        "Access a field in SERVER, supporting both <mcp-server> records and alists."
        (if (mcp-server? server)
          (let ((k (if (string? key) (string->symbol key) key)))
            (case k
              ((name) (mcp-server-name server))
              ((version) (mcp-server-version server))
              ((tools) (mcp-server-tools server))
              ((handlers) (mcp-server-handlers server))
              (else #f)))
          (or (assoc-ref server key)
              (if (string? key)
                (assoc-ref server (string->symbol key))
                (assoc-ref server (symbol->string key))))))

(define (write-response! resp)
        (ipc-write-response! resp (current-output-port)))

(define (result-response id result)
        (ipc-result-response id result))

(define (error-response id code message)
        (ipc-error-response id code message))

(define %mcp-default-protocol-version "2026-07-28")

(define %mcp-legacy-protocol-version "2024-11-05")

(define %mcp-supported-protocol-versions (list "2026-07-28" "2024-11-05"))

(define
  (error-response-with-data id code message data)
  "Construct a JSON-RPC 2.0 error response carrying structured DATA."
  `((jsonrpc . "2.0") (id . ,id)
    (error . ((code . ,code) (message . ,message) (data . ,data)))))

(define (param-member key obj)
        "Look up string KEY (or its symbol equivalent) in alist OBJ, or #f."
        (and (list? obj)
             (or (assoc key obj) (and (string? key) (assoc (string->symbol key) obj)))))

(define (request-meta-protocol-version params)
        "Extract _meta['io.modelcontextprotocol/protocolVersion'] from PARAMS, or #f."
        (let*
            ((meta-pair (param-member "_meta" params))
             (meta (and meta-pair (cdr meta-pair)))
             (ver-pair (param-member "io.modelcontextprotocol/protocolVersion" meta)))
          (and ver-pair (cdr ver-pair))))

(define (maybe-with-result-type meta-ver result)
        "Attach resultType='complete' on 2026-07-28 responses unless already present."
        (if
            (and
              (equal? meta-ver %mcp-default-protocol-version)
              (not (param-member "resultType" result)))
          (cons '(resultType . "complete") result)
          result))

(define (server-capabilities server)
        "Return advertised capabilities for SERVER."
        (or (server-ref server "capabilities")
            (let ((ext-apps (server-ref server "ext-apps")))
              `((tools . ((listChanged . #f)))
                ,@(if
                      (or (server-ref server "resources")
                          (server-ref server "resource-templates")
                          (server-ref server "resource-readers"))
                    '((resources . ((subscribe . #f) (listChanged . #f))))
                    '())
                ,@(if
                      (or (server-ref server "prompts") (server-ref server "prompt-handlers"))
                    '((prompts . ((listChanged . #f))))
                    '())
                ,@(if (server-ref server "log-level-handler")
                    '((logging . ()))
                    '())
                ,@(if ext-apps
                    `((extensions .
                                  (("io.modelcontextprotocol/ext-apps" .
                                    ,(if (list? ext-apps)
                                       ext-apps
                                       '((mimeTypes . #("text/html" "text/markdown" "text/plain"))))))))
                    '())))))

(define (server-discover-result server)
        "Build the 2026-07-28 server/discover result payload for SERVER."
        `((resultType . "complete")
          (protocolVersion . ,%mcp-default-protocol-version)
          (protocolVersions . ,(list->vector %mcp-supported-protocol-versions))
          (capabilities . ,(server-capabilities server))
          (serverInfo .
                      ((name . ,(server-ref server "name"))
                       (version . ,(server-ref server "version"))))))

(define
  (paginated-list-result server key items params)
  "Build a list result for KEY with optional cursor/pageSize pagination."
  (let*
      ((all-list
         (cond
           ((vector? items) (vector->list items))
           ((list? items) items)
           (else '())))
       (total (length all-list))
       (cursor-pair (param-member "cursor" params))
       (offset
         (let
             ((n
                (and cursor-pair (string? (cdr cursor-pair)) (string->number (cdr cursor-pair)))))
           (if (and (exact-integer? n) (>= n 0))
             n
             0)))
       (ps-param (param-member "pageSize" params))
       (page-size
         (or
           (and ps-param
                (exact-integer? (cdr ps-param))
                (> (cdr ps-param) 0)
                (cdr ps-param))
           (let ((s (server-ref server "page-size"))) (and (exact-integer? s) (> s 0) s)))))
    (if (or page-size (> offset 0))
      (let*
          ((start (min offset total))
           (tail (list-tail all-list start))
           (limit (or page-size (length tail)))
           (slice
             (let loop
               ((xs tail) (k limit) (acc '()))
               (if (or (null? xs) (<= k 0))
                 (reverse acc)
                 (loop (cdr xs) (- k 1) (cons (car xs) acc)))))
           (next-off (+ start (length slice)))
           (base `((,key . ,(list->vector slice)))))
        (if (< next-off total)
          (cons `(nextCursor . ,(number->string next-off)) base)
          base))
      `((,key . ,(list->vector all-list))))))

(define (format-tool-call-result val)
        "Normalize a tool handler return value into an MCP tools/call result alist."
        (cond
          ((string? val) `((content . #(((type . "text") (text . ,val))))))
          ((list? val)
            (let
                ((has-content? (param-member "content" val))
                 (sc-pair (param-member "structuredContent" val)))
              (if (and sc-pair (not has-content?))
                (cons
                  `(content . #(((type . "text") (text . ,(scm->json-string (cdr sc-pair))))))
                  val)
                val)))
          (else `((content . #(((type . "text") (text . ,(format #f "~a" val)))))))))

(define
  (handle-resources-read server id meta-ver params)
  "Dispatch resources/read by URI using resource-readers or static resources."
  (let*
      ((uri (let ((p (param-member "uri" params))) (and p (cdr p))))
       (readers (server-ref server "resource-readers"))
       (reader
         (cond
           ((procedure? readers) readers)
           ((and uri (list? readers)) (assoc-ref readers uri))
           (else #f)))
       (static-res
         (and uri
              (not reader)
              (let
                  ((all (or (server-ref server "resources") #())))
                (let loop
                  ((xs
                     (if (vector? all)
                       (vector->list all)
                       all)))
                  (cond
                    ((null? xs) #f)
                    ((equal? (let ((u (param-member "uri" (car xs)))) (and u (cdr u))) uri)
                      (car xs))
                    (else (loop (cdr xs)))))))))
    (cond
      ((procedure? reader)
        (catch #t
          (lambda ()
            (let ((val (reader uri)))
              (write-response!
                (result-response id
                                 (maybe-with-result-type meta-ver
                                                         (cond
                                                           ((and (list? val) (param-member "contents" val)) val)
                                                           ((list? val) `((contents . #(,val))))
                                                           (else
                                                             `((contents .
                                                                         #(((uri . ,uri) (mimeType . "text/plain") (text . ,(format #f "~a" val)))))))))))))
          (lambda (key . err-args)
            (write-response!
              (error-response id -32603 (format #f "resource read error: ~a ~s" key err-args))))))
      ((string? reader)
        (write-response!
          (result-response id
                           (maybe-with-result-type meta-ver
                                                   `((contents . #(((uri . ,uri) (mimeType . "text/plain") (text . ,reader)))))))))
      ((and static-res
            (or (param-member "text" static-res) (param-member "blob" static-res)))
        (write-response!
          (result-response id
                           (maybe-with-result-type meta-ver `((contents . #(,static-res)))))))
      (else
        (write-response!
          (error-response id -32602 (format #f "unknown resource: ~a" uri)))))))

(define
  (handle-prompts-get server id meta-ver params)
  "Dispatch prompts/get by name and arguments."
  (let*
      ((name (let ((p (param-member "name" params))) (and p (cdr p))))
       (args (let ((p (param-member "arguments" params))) (and p (cdr p))))
       (handlers (server-ref server "prompt-handlers"))
       (handler (and name handlers (assoc-ref handlers name))))
    (if (procedure? handler)
      (let
          ((res
             (catch #t
               (lambda ()
                 (handler (or args '())))
               (lambda (key . err-args)
                 (format #f "prompt error: ~a ~s" key err-args)))))
        (write-response!
          (result-response id
                           (maybe-with-result-type meta-ver
                                                   (if (list? res)
                                                     res
                                                     `((messages .
                                                                 #(((role . "user") (content . ((type . "text") (text . ,(format #f "~a" res)))))))))))))
      (write-response!
        (error-response id -32602 (format #f "unknown prompt: ~a" name))))))

(define (handle-message server id method params)
        (let
            ((meta-ver (request-meta-protocol-version params)))
          (cond
            ;; Notifications (no id): no response, nothing to do.
            ((not id) #t)
            ((and (string? meta-ver)
                  (not (member meta-ver %mcp-supported-protocol-versions)))
              (write-response!
                (error-response-with-data id
                                          -32022
                                          (format #f "Unsupported protocol version: ~a" meta-ver)
                                          `((supported . ,(list->vector %mcp-supported-protocol-versions))
                                            (requested . ,meta-ver)))))
            ((string=? method "server/discover")
              (write-response! (result-response id (server-discover-result server))))
            ((string=? method "initialize")
              (let*
                  ((req-ver (let ((p (param-member "protocolVersion" params))) (and p (cdr p))))
                   (chosen-ver
                     (if
                         (and (string? req-ver) (member req-ver %mcp-supported-protocol-versions))
                       req-ver
                       %mcp-legacy-protocol-version)))
                (write-response!
                  (result-response id
                                   `((protocolVersion . ,chosen-ver)
                                     (capabilities . ,(server-capabilities server))
                                     (serverInfo .
                                                 ((name . ,(server-ref server "name"))
                                                  (version . ,(server-ref server "version")))))))))
            ((string=? method "ping")
              (write-response!
                (result-response id (maybe-with-result-type meta-ver '((status . "ok"))))))
            ((string=? method "tools/list")
              (write-response!
                (result-response id
                                 (maybe-with-result-type meta-ver
                                                         (paginated-list-result server
                                                                                "tools"
                                                                                (or (server-ref server "tools") #())
                                                                                params)))))
            ((string=? method "tools/call")
              (let*
                  ((name (let ((p (param-member "name" params))) (and p (cdr p))))
                   (args (let ((p (param-member "arguments" params))) (and p (cdr p))))
                   (handlers (server-ref server "handlers"))
                   (handler (and name handlers (assoc-ref handlers name))))
                (if handler
                  (let
                      ((val
                         (catch #t
                           (lambda ()
                             (handler (or args '())))
                           (lambda (key . err-args)
                             `((content .
                                        #(((type . "text") (text . ,(format #f "tool error: ~a ~s" key err-args)))))
                               (isError . #t))))))
                    (write-response!
                      (result-response id
                                       (maybe-with-result-type meta-ver (format-tool-call-result val)))))
                  (write-response! (error-response id -32602 (format #f "unknown tool: ~a" name))))))
            ((string=? method "resources/list")
              (write-response!
                (result-response id
                                 (maybe-with-result-type meta-ver
                                                         (paginated-list-result server
                                                                                "resources"
                                                                                (or (server-ref server "resources") #())
                                                                                params)))))
            ((string=? method "resources/templates/list")
              (write-response!
                (result-response id
                                 (maybe-with-result-type meta-ver
                                                         (paginated-list-result server
                                                                                "resourceTemplates"
                                                                                (or (server-ref server "resource-templates") #())
                                                                                params)))))
            ((string=? method "resources/read")
              (handle-resources-read server id meta-ver params))
            ((string=? method "prompts/list")
              (write-response!
                (result-response id
                                 (maybe-with-result-type meta-ver
                                                         (paginated-list-result server
                                                                                "prompts"
                                                                                (or (server-ref server "prompts") #())
                                                                                params)))))
            ((string=? method "prompts/get") (handle-prompts-get server id meta-ver params))
            ((string=? method "logging/setLevel")
              (let
                  ((level (let ((p (param-member "level" params))) (and p (cdr p))))
                   (handler (server-ref server "log-level-handler")))
                (when (procedure? handler)
                  (catch #t
                    (lambda ()
                      (handler level))
                    (lambda _
                      #f)))
                (write-response! (result-response id (maybe-with-result-type meta-ver '())))))
            (else
              (write-response!
                (error-response id -32601 (format #f "unknown method: ~a" method)))))))

(define
  (mcp-handle-http-request server request body)
  "Handle one Streamable HTTP REQUEST with BODY for MCP SERVER.
Returns (values <response> body-string)."
  (let ((http-method (request-method request)))
    (cond
      ((eq? http-method 'OPTIONS)
        (values (build-response #:code 204 #:headers '((allow . (POST OPTIONS)))) ""))
      ((not (eq? http-method 'POST))
        (values
          (build-response #:code
                          405
                          #:headers
                          '((allow . (POST OPTIONS)) (content-type . (application/json))))
          (scm->json-string (error-response #f -32600 "Method Not Allowed: use POST"))))
      (else
        (let*
            ((raw-str
               (cond
                 ((bytevector? body) (utf8->string body))
                 ((string? body) body)
                 (else "")))
             (msg
               (catch #t
                 (lambda ()
                   (json-string->scm (string-trim-both raw-str)))
                 (lambda _
                   #f))))
          (if
              (not (and (list? msg) (string? (assoc-ref msg "method"))))
            (values
              (build-response #:code 400 #:headers '((content-type . (application/json))))
              (scm->json-string
                (error-response #f -32700 "Parse error: invalid JSON-RPC request")))
            (let*
                ((id (assoc-ref msg "id"))
                 (method (assoc-ref msg "method"))
                 (raw-params (or (assoc-ref msg "params") '()))
                 (hdr-ver (assoc-ref (request-headers request) 'mcp-protocol-version))
                 (params
                   (if
                       (and (string? hdr-ver) (not (request-meta-protocol-version raw-params)))
                     (let
                         ((existing-meta
                            (let ((m (param-member "_meta" raw-params)))
                              (if (and m (list? (cdr m)))
                                (cdr m)
                                '()))))
                       (cons
                         `("_meta" .
                           (("io.modelcontextprotocol/protocolVersion" . ,hdr-ver) ,@existing-meta))
                         raw-params))
                     raw-params))
                 (out-str
                   (let ((out (open-output-string)))
                     (parameterize ((current-output-port out))
                                   (handle-message server id method params))
                     (string-trim-both (get-output-string out)))))
              (if (not id)
                (values
                  (build-response #:code 202 #:headers '((content-type . (application/json))))
                  "")
                (let*
                    ((resp-scm
                       (catch #t
                         (lambda ()
                           (json-string->scm out-str))
                         (lambda _
                           #f)))
                     (err (and (list? resp-scm) (assoc-ref resp-scm "error")))
                     (err-code (and (list? err) (assoc-ref err "code")))
                     (http-code
                       (if (equal? err-code -32022)
                         400
                         200)))
                  (values
                    (build-response #:code
                                    http-code
                                    #:headers
                                    `((content-type . (application/json))
                                      (mcp-protocol-version . ,%mcp-default-protocol-version)))
                    out-str))))))))))

(define*
  (mcp-serve-http server #:key (host "127.0.0.1") (port 8080))
  "Serve SERVER over Streamable HTTP on HOST:PORT using Guile's (web server)."
  (run-server
    (lambda (req body)
      (mcp-handle-http-request server req body))
    'http
    `(#:host ,host #:port ,port)))

(define (mcp-serve-stdio server)
        "Serve SERVER over stdio forever (until stdin EOF), speaking
JSON-RPC 2.0 MCP: initialize, notifications/initialized, ping,
tools/list, and tools/call."
        (let loop
          ()
          (let
              ((line
                 (catch #t
                   (lambda ()
                     (read-line (current-input-port)))
                   (lambda _
                     #f))))
            (cond
              ((or (not line) (eof-object? line)) #t)
              ((string-null? (string-trim-both line)) (loop))
              (else
                (let*
                    ((msg
                       (catch #t
                         (lambda ()
                           (json-string->scm (string-trim-both line)))
                         (lambda _
                           #f)))
                     (id (and (list? msg) (assoc-ref msg "id")))
                     (method (and (list? msg) (assoc-ref msg "method"))))
                  (when (and (list? msg) (string? method))
                    (handle-message server
                                    id
                                    method
                                    (or (and (list? msg) (assoc-ref msg "params")) '())))
                  (loop)))))))