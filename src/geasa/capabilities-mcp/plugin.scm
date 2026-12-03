;;; badb/capabilities/mcp.scm — MCP Client (JSON-RPC 2.0 over stdio)
;;;
;;; Implements a Model Context Protocol (MCP) client communicating over
;;; standard I/O ports or spawned subprocesses using JSON-RPC 2.0.

(define-module (geasa capabilities-mcp plugin)
               #:use-module
               (badb kernel ipc)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa capabilities-mcp auth)
               #:use-module
               (json)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (ice-9 popen)
               #:use-module
               (ice-9 format)
               #:use-module
               (rnrs bytevectors)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-9)
               #:use-module
               (srfi srfi-13)
               #:use-module
               (web client)
               #:use-module
               (web http)
               #:use-module
               (web response)
               #:use-module
               (web uri)
               #:export
               (<mcp-client> make-mcp-client
                             make-mcp-http-client
                             mcp-client?
                             mcp-client-in-port
                             mcp-client-out-port
                             mcp-client-pid
                             mcp-client-next-id
                             mcp-client-closed?
                             mcp-client-protocol-version
                             mcp-client-capabilities
                             mcp-client-info
                             mcp-client-notification-handler
                             mcp-client-input-handler
                             mcp-client-transport
                             mcp-client-url
                             mcp-client-http-headers
                             mcp-client-session-id
                             mcp-client-auth
                             set-mcp-client-in-port!
                             set-mcp-client-out-port!
                             set-mcp-client-pid!
                             set-mcp-client-next-id!
                             set-mcp-client-closed?!
                             set-mcp-client-protocol-version!
                             set-mcp-client-capabilities!
                             set-mcp-client-info!
                             set-mcp-client-notification-handler!
                             set-mcp-client-input-handler!
                             set-mcp-client-transport!
                             set-mcp-client-url!
                             set-mcp-client-http-headers!
                             set-mcp-client-session-id!
                             set-mcp-client-auth!
                             current-mcp-http-post
                             current-mcp-read-timeout
                             <mcp-manager>
                             make-mcp-manager
                             mcp-manager?
                             mcp-manager-config
                             mcp-manager-servers
                             mcp-manager-tool-index
                             set-mcp-manager-servers!
                             set-mcp-manager-config!
                             set-mcp-manager-tool-index!
                             <mcp-channel>
                             make-mcp-channel
                             mcp-channel?
                             mcp-channel-in-port
                             mcp-channel-out-port
                             mcp-channel-pid
                             mcp-channel-closed?
                             mcp-channel-close!
                             <mcp-tool>
                             make-mcp-tool
                             mcp-tool?
                             mcp-tool-name
                             mcp-tool-description
                             mcp-tool-input-schema
                             <mcp-prompt>
                             make-mcp-prompt
                             mcp-prompt?
                             mcp-prompt-name
                             mcp-prompt-description
                             mcp-prompt-arguments
                             <mcp-resource>
                             make-mcp-resource
                             mcp-resource?
                             mcp-resource-uri
                             mcp-resource-name
                             mcp-resource-description
                             mcp-resource-mime-type
                             %mcp-default-protocol-version
                             %mcp-supported-protocol-versions
                             %mcp-ext-apps-id
                             mcp-ext-apps-capabilities
                             mcp-tool-ui-metadata
                             mcp-strip-html-tags
                             mcp-fetch-tool-ui-fallback
                             mcp-spawn-client
                             mcp-send-request!
                             mcp-send-notification!
                             mcp-read-message
                             mcp-call
                             mcp-notify
                             mcp-discover
                             mcp-initialize
                             mcp-connect!
                             mcp-connect-http
                             mcp-list-tools
                             mcp-call-tool
                             mcp-call-tool-result
                             mcp-format-tool-result
                             mcp-list-resources
                             mcp-list-resource-templates
                             mcp-read-resource
                             mcp-list-prompts
                             mcp-get-prompt
                             mcp-set-log-level
                             mcp-cancel-request!
                             mcp-close-client
                             tools->list
                             mcp-manager-list-servers
                             mcp-manager-get-server
                             mcp-manager-add-server!
                             mcp-manager-remove-server!
                             mcp-manager-start-server!
                             mcp-manager-stop-server!
                             mcp-manager-stop-all!
                             mcp-manager-list-tools
                             mcp-manager-call-tool
                             mcp-manager-call-tool-result
                             mcp-manager-list-resources
                             mcp-manager-read-resource
                             mcp-manager-list-prompts
                             mcp-manager-get-prompt
                             mcp-manager-tool-index
                             mcp-manager-rebuild-tool-index!))

;;;
;;; Channel Record & Aliases (backed by kernel IPC)
;;;
(define <mcp-channel> <ipc-channel>)
(define make-mcp-channel make-ipc-channel)
(define mcp-channel? ipc-channel?)
(define mcp-channel-in-port ipc-channel-in-port)
(define mcp-channel-out-port ipc-channel-out-port)
(define mcp-channel-pid ipc-channel-pid)
(define mcp-channel-closed? ipc-channel-closed?)
(define mcp-channel-close! ipc-channel-close!)

;;;
;;; MCP Tool, Prompt, Resource Records
;;;
(define-record-type <mcp-tool>
                    (make-mcp-tool name description input-schema)
                    mcp-tool?
                    (name mcp-tool-name)
                    (description mcp-tool-description)
                    (input-schema mcp-tool-input-schema))

(define-record-type <mcp-prompt>
                    (make-mcp-prompt name description arguments)
                    mcp-prompt?
                    (name mcp-prompt-name)
                    (description mcp-prompt-description)
                    (arguments mcp-prompt-arguments))

(define-record-type <mcp-resource>
                    (make-mcp-resource uri name description mime-type)
                    mcp-resource?
                    (uri mcp-resource-uri)
                    (name mcp-resource-name)
                    (description mcp-resource-description)
                    (mime-type mcp-resource-mime-type))

;;;
;;; Client Record
;;;
(define-record-type <mcp-client>
                    (%make-mcp-client in-port
                                      out-port
                                      pid
                                      next-id
                                      closed?
                                      protocol-version
                                      capabilities
                                      info
                                      notification-handler
                                      input-handler
                                      transport
                                      url
                                      http-headers
                                      session-id
                                      auth)
                    mcp-client?
                    (in-port mcp-client-in-port set-mcp-client-in-port!)
                    (out-port mcp-client-out-port set-mcp-client-out-port!)
                    (pid mcp-client-pid set-mcp-client-pid!)
                    (next-id mcp-client-next-id set-mcp-client-next-id!)
                    (closed? mcp-client-closed? set-mcp-client-closed?!)
                    (protocol-version mcp-client-protocol-version set-mcp-client-protocol-version!)
                    (capabilities mcp-client-capabilities set-mcp-client-capabilities!)
                    (info mcp-client-info set-mcp-client-info!)
                    (notification-handler
                      mcp-client-notification-handler
                      set-mcp-client-notification-handler!)
                    (input-handler mcp-client-input-handler set-mcp-client-input-handler!)
                    (transport mcp-client-transport set-mcp-client-transport!)
                    (url mcp-client-url set-mcp-client-url!)
                    (http-headers mcp-client-http-headers set-mcp-client-http-headers!)
                    (session-id mcp-client-session-id set-mcp-client-session-id!)
                    (auth mcp-client-auth set-mcp-client-auth!))

(define*
  (make-mcp-client in-port
                   out-port
                   #:optional
                   (pid-pos #f)
                   #:key
                   (pid #f)
                   (protocol-version #f)
                   (capabilities '())
                   (client-info '((name . "badb") (version . "0.1.0")))
                   (notification-handler #f)
                   (input-handler #f))
  "Create a stdio MCP client communicating through IN-PORT and OUT-PORT."
  (unless
      (and (port? in-port) (not (port-closed? in-port)))
    (error "make-mcp-client: in-port must be an open port" in-port))
  (unless
      (and (port? out-port) (not (port-closed? out-port)))
    (error "make-mcp-client: out-port must be an open port" out-port))
  (%make-mcp-client in-port
                    out-port
                    (or pid pid-pos)
                    1
                    #f
                    protocol-version
                    capabilities
                    client-info
                    notification-handler
                    input-handler
                    'stdio
                    #f
                    '()
                    #f
                    #f))

(define*
  (make-mcp-http-client url
                        #:key
                        (headers '())
                        (auth #f)
                        (protocol-version #f)
                        (capabilities '())
                        (client-info '((name . "badb") (version . "0.1.0")))
                        (notification-handler #f)
                        (input-handler #f))
  "Create a Streamable HTTP MCP client targeting URL."
  (unless
      (and (string? url) (not (string-null? url)))
    (error "make-mcp-http-client: url must be a non-empty string" url))
  (%make-mcp-client #f
                    #f
                    #f
                    1
                    #f
                    protocol-version
                    capabilities
                    client-info
                    notification-handler
                    input-handler
                    'http
                    url
                    headers
                    #f
                    auth))

;;;
;;; Utilities
;;;
(define (json-member key obj)
        "Return the (key . value) pair for the string KEY in OBJ, matching either
string or symbol keys, or #f when absent."
        (or (assoc key obj) (assoc (string->symbol key) obj)))

(define (tools->list tools)
        "Normalize TOOLS (which may be a vector or list) into a Scheme list."
        (cond
          ((vector? tools) (vector->list tools))
          ((list? tools) tools)
          (else '())))

;;;
;;; Subprocess Spawning
;;;
(define (mcp-spawn-client command-args)
        "Spawn an MCP server subprocess for COMMAND-ARGS (a string or list of strings)
and return a new <mcp-client> connected to its stdio. Stderr is redirected to
.badb/mcp.log so that server logs and warnings do not corrupt the TUI screen,
but only while the BADB_DEBUG environment variable is non-empty; otherwise
stderr is redirected to /dev/null and no log file is written."
        (let* ((args (cond
                       ((string? command-args) (list command-args))
                       ((list? command-args) command-args)
                       (else (error "mcp-spawn-client: command-args must be a list of strings or string"
                                    command-args))))
               (debug-on (let ((value (getenv "BADB_DEBUG")))
                           (and (string? value) (> (string-length value) 0))))
               (log-file (if debug-on
                           (string-append (if (file-exists? ".badb") ".badb" "/tmp")
                                          "/mcp.log")
                           "/dev/null"))
               (wrapper (list "sh" "-c" "log=\"$1\"; shift; exec \"$@\" 2>>\"$log\"" "sh" log-file))
               (wrapped-args (append wrapper args))
               (pipe-port (apply open-pipe* OPEN_BOTH wrapped-args))
               (pid (hashq-ref port/pid-table pipe-port)))
          (make-mcp-client pipe-port pipe-port #:pid pid)))

;;;
;;; JSON-RPC 2.0 Protocol Operations
;;;
(define %mcp-default-protocol-version "2026-07-28")

(define %mcp-supported-protocol-versions (list "2026-07-28" "2024-11-05"))

(define (mcp-with-request-meta client params)
        "Inject 2026-07-28 _meta envelope (protocolVersion, clientInfo,
clientCapabilities) into PARAMS."
        (let*
            ((base
               (if (list? params)
                 params
                 '()))
             (existing-meta
               (let ((m (json-member "_meta" base)))
                 (if (and m (list? (cdr m)))
                   (cdr m)
                   '())))
             (proto-meta
               `(("io.modelcontextprotocol/protocolVersion" .
                  ,(mcp-client-protocol-version client))
                 ("io.modelcontextprotocol/clientInfo" .
                  ,(or (mcp-client-info client) '((name . "badb") (version . "0.1.0"))))
                 ("io.modelcontextprotocol/clientCapabilities" .
                  ,(or (mcp-client-capabilities client) '()))))
             (merged-meta
               (append proto-meta
                       (filter
                         (lambda (p)
                           (not (assoc (ensure-string (car p)) proto-meta)))
                         existing-meta)))
             (rest
               (filter
                 (lambda (p)
                   (not (equal? (ensure-string (car p)) "_meta")))
                 base)))
          (cons (cons "_meta" merged-meta) rest)))

(define (mcp-negotiate-from-error client err)
        "Given a JSON-RPC error object ERR for -32022, return the highest
mutually supported version different from CLIENT's current version, or #f."
        (let*
            ((data-pair (and (list? err) (json-member "data" err)))
             (data (and data-pair (cdr data-pair)))
             (sup-pair (and (list? data) (json-member "supported" data)))
             (supported
               (if sup-pair
                 (tools->list (cdr sup-pair))
                 '()))
             (cur (mcp-client-protocol-version client))
             (match
               (find
                 (lambda (v)
                   (member v supported))
                 %mcp-supported-protocol-versions)))
          (and match (not (equal? match cur)) match)))

(define*
  (mcp-send-request! client method #:optional params)
  "Write a JSON-RPC 2.0 request line to the client's output port with an
incrementing integer ID, flush output, and return the request ID.
When CLIENT's protocol-version is 2026-07-28, injects per-request _meta."
  (let*
      ((id (mcp-client-next-id client))
       (out (mcp-client-out-port client))
       (method-str (ensure-string method))
       (effective-params
         (if
             (equal? (mcp-client-protocol-version client) %mcp-default-protocol-version)
           (mcp-with-request-meta client params)
           params))
       (msg
         `((jsonrpc . "2.0") (id . ,id)
           (method . ,method-str)
           ,@(if effective-params
               `((params . ,effective-params))
               '()))))
    (set-mcp-client-next-id! client (+ id 1))
    (scm->json msg out)
    (newline out)
    (force-output out)
    id))

(define*
  (mcp-send-notification! client method #:optional params)
  "Send a JSON-RPC 2.0 notification (no ID) over stdio or Streamable HTTP."
  (let*
      ((method-str (ensure-string method))
       (effective-params
         (if
             (equal? (mcp-client-protocol-version client) %mcp-default-protocol-version)
           (mcp-with-request-meta client params)
           params))
       (msg
         `((jsonrpc . "2.0") (method . ,method-str)
           ,@(if effective-params
               `((params . ,effective-params))
               '()))))
    (if (eq? (mcp-client-transport client) 'http)
      (mcp-http-post-json client method-str msg)
      (let ((out (mcp-client-out-port client)))
        (scm->json msg out)
        (newline out)
        (force-output out)))
    *unspecified*))

(define* (mcp-notify client method #:optional params)
         "Send a JSON-RPC 2.0 notification."
         (mcp-send-notification! client method params))

(define current-mcp-read-timeout (make-parameter 60))

(define*
  (mcp-read-message client #:key (timeout #f))
  "Read a line from the client's input port and parse it into an SCM structure
using json-string->scm. Skips empty lines. Returns EOF object on EOF.
When TIMEOUT (seconds) is given, waits at most that long for the next
line and raises 'mcp-timeout on expiry; #f (default) blocks forever."
  (let ((port (mcp-client-in-port client)))
    (if timeout
      (let
          ((deadline
             (+ (get-internal-real-time) (* internal-time-units-per-second timeout))))
        (let loop
          ()
          (if (>= (get-internal-real-time) deadline)
            (scm-error 'mcp-timeout
                       "mcp-read-message"
                       "timed out after ~a seconds waiting for a server message"
                       (list timeout)
                       #f)
            (let
                ((ready?
                   (or
                     (catch #t
                       (lambda ()
                         (char-ready? port))
                       (lambda _
                         #f))
                     (catch #t
                       (lambda ()
                         (pair? (car (select (list port) '() '() 0 100000))))
                       (lambda _
                         #t)))))
              (if ready?
                (let ((line (read-line port)))
                  (cond
                    ((eof-object? line) line)
                    ((string-every char-whitespace? line) (loop))
                    (else (json-string->scm line))))
                (loop))))))
      (let loop
        ()
        (let ((line (read-line port)))
          (cond
            ((eof-object? line) line)
            ((string-every char-whitespace? line) (loop))
            (else (json-string->scm line))))))))

(define current-mcp-http-post (make-parameter #f))

(define
  (default-mcp-http-post url body-str headers)
  "Perform an HTTP POST to URL with BODY-STR and HEADERS via (web client).
Returns (values status-code response-headers body-string)."
  (default-auth-http-post url body-str headers))

(define (parse-mcp-sse-response client body-str)
        "Parse SSE data: JSON-RPC events from BODY-STR, dispatching notifications
and returning the final response object."
        (let
            ((nh (mcp-client-notification-handler client)) (last-resp #f))
          (for-each
            (lambda (raw-line)
              (let
                  ((line (string-trim-right raw-line #\return)))
                (when (string-prefix? "data:" line)
                  (let
                      ((payload (string-trim-both (substring line 5))))
                    (when (not (string-null? payload))
                      (let
                          ((obj
                             (catch #t
                               (lambda ()
                                 (json-string->scm payload))
                               (lambda _
                                 #f))))
                        (when (list? obj)
                          (if (json-member "id" obj)
                            (set! last-resp obj)
                            (when (procedure? nh)
                              (catch #t
                                (lambda ()
                                  (nh obj))
                                (lambda _
                                  #f)))))))))))
            (string-split body-str #\newline))
          last-resp))

(define
  (mcp-http-post-json client method-str msg)
  "POST JSON-RPC MSG to CLIENT's Streamable HTTP URL and return parsed response (or #f for 202).
Automatically attaches Bearer auth tokens and handles HTTP 401 WWW-Authenticate challenges."
  (let*
      ((url (mcp-client-url client))
       (ver (mcp-client-protocol-version client))
       (sid (mcp-client-session-id client))
       (auth-spec (mcp-client-auth client))
       (extra-hdrs (or (mcp-client-http-headers client) '()))
       (poster (or (current-mcp-http-post) default-mcp-http-post))
       (body-str (scm->json-string msg))
       (build-headers
         (lambda (tok)
           `((content-type . (application/json))
             (accept . (application/json text/event-stream))
             (mcp-method . ,method-str)
             ,@(if (string? ver)
                 `((mcp-protocol-version . ,ver))
                 '())
             ,@(if (string? sid)
                 `((mcp-session-id . ,sid))
                 '())
             ,@(if
                   (and (string? tok) (not (assq 'authorization extra-hdrs)))
                 `((authorization . ,(string-append "Bearer " tok)))
                 '())
             ,@extra-hdrs)))
       (initial-tok
         (and auth-spec (mcp-auth-resolve-token! auth-spec #:server-url url))))
    (let send
      ((tok initial-tok) (retried? #f))
      (call-with-values
        (lambda ()
          (poster url body-str (build-headers tok)))
        (lambda (status resp-headers resp-body)
          (let
              ((new-sid (and (list? resp-headers) (assoc-ref resp-headers 'mcp-session-id))))
            (when
                (and (string? new-sid) (not (string-null? new-sid)))
              (set-mcp-client-session-id! client new-sid)))
          (cond
            ((and (= status 401) (not retried?))
              (let
                  ((fresh-tok
                     (mcp-auth-handle-401! (or auth-spec '()) resp-headers #:server-url url)))
                (if (string? fresh-tok)
                  (send fresh-tok #t)
                  (scm-error 'mcp-error
                             "mcp-call"
                             "HTTP 401 Unauthorized from MCP server"
                             (list -401 resp-body)
                             (list `((code . -401) (message . ,resp-body)))))))
            ((= status 202) #f)
            ((and (>= status 400) (not (= status 400)))
              (scm-error 'mcp-error
                         "mcp-call"
                         "HTTP error ~a from MCP server: ~a"
                         (list status resp-body)
                         (list `((code . ,(- status)) (message . ,resp-body)))))
            (else
              (let*
                  ((ct (and (list? resp-headers) (assoc-ref resp-headers 'content-type)))
                   (sse?
                     (and ct
                          (or
                            (and (pair? ct) (eq? (car ct) 'text/event-stream))
                            (and (string? ct) (string-contains ct "text/event-stream")))))
                   (trimmed (string-trim-both (or resp-body ""))))
                (cond
                  ((string-null? trimmed) #f)
                  (sse? (parse-mcp-sse-response client trimmed))
                  (else (json-string->scm trimmed)))))))))))

(define (mcp-http-call-once client method params)
        "Send one JSON-RPC 2.0 request over Streamable HTTP and return 'result' or raise 'mcp-error."
        (let*
            ((id (mcp-client-next-id client))
             (method-str (ensure-string method))
             (effective-params
               (if
                   (equal? (mcp-client-protocol-version client) %mcp-default-protocol-version)
                 (mcp-with-request-meta client params)
                 params))
             (req-msg
               `((jsonrpc . "2.0") (id . ,id)
                 (method . ,method-str)
                 ,@(if effective-params
                     `((params . ,effective-params))
                     '())))
             (_ (set-mcp-client-next-id! client (+ id 1)))
             (msg (mcp-http-post-json client method-str req-msg)))
          (unless (list? msg)
            (error "mcp-call: expected JSON object from HTTP server" msg))
          (let
              ((err-pair (json-member "error" msg)) (res-pair (json-member "result" msg)))
            (if err-pair
              (let*
                  ((err (cdr err-pair))
                   (code
                     (if (list? err)
                       (prop-ref err 'code 0)
                       0))
                   (message
                     (if (list? err)
                       (prop-ref err 'message "unknown error")
                       "unknown error")))
                (scm-error 'mcp-error
                           "mcp-call"
                           "JSON-RPC error ~a: ~a"
                           (list code message)
                           (list err)))
              (if res-pair
                (cdr res-pair)
                (error "mcp-call: HTTP response missing both 'result' and 'error'" msg))))))

(define*
  (mcp-connect-http url
                    #:key
                    (headers '())
                    (auth #f)
                    (client-info '((name . "badb") (version . "0.1.0")))
                    (capabilities '())
                    (notification-handler #f)
                    (input-handler #f))
  "Create a Streamable HTTP MCP client for URL and connect via 2026-07-28
server/discover (with legacy initialize fallback). Returns the connected <mcp-client>."
  (let
      ((client
         (make-mcp-http-client url
                               #:headers
                               headers
                               #:auth
                               auth
                               #:client-info
                               client-info
                               #:capabilities
                               capabilities
                               #:notification-handler
                               notification-handler
                               #:input-handler
                               input-handler)))
    (mcp-connect! client #:client-info client-info #:capabilities capabilities)
    client))

(define*
  (mcp-call client method #:optional params)
  "Send a JSON-RPC 2.0 request to CLIENT (stdio or Streamable HTTP),
read the response, and return the 'result' member or raise 'mcp-error.
Dispatches server notifications to mcp-client-notification-handler, negotiates
down on -32022, and handles MRTR resultType='input_required'."
  (let call-round
    ((cur-params params))
    (let
        ((attempt
           (lambda ()
             (if (eq? (mcp-client-transport client) 'http)
               (mcp-http-call-once client method cur-params)
               (let
                   ((req-id (mcp-send-request! client method cur-params)))
                 (let loop
                   ()
                   (let
                       ((msg (mcp-read-message client #:timeout (current-mcp-read-timeout))))
                     (cond
                       ((eof-object? msg)
                         (scm-error 'misc-error
                                    "mcp-call"
                                    "mcp-call: unexpected EOF waiting for response to request"
                                    (list "mcp-call: unexpected EOF waiting for response to request" req-id)
                                    #f))
                       ((not (list? msg)) (error "mcp-call: expected JSON object from server" msg))
                       (else
                         (let ((id-pair (json-member "id" msg)))
                           (if id-pair
                             (let
                                 ((resp-id (cdr id-pair))
                                  (err-pair (json-member "error" msg))
                                  (res-pair (json-member "result" msg)))
                               (unless (equal? resp-id req-id)
                                 (scm-error 'misc-error
                                            "mcp-call"
                                            "mcp-call: response ID mismatch"
                                            (list "mcp-call: response ID mismatch" req-id resp-id)
                                            #f))
                               (if err-pair
                                 (let*
                                     ((err (cdr err-pair))
                                      (code
                                        (if (list? err)
                                          (prop-ref err 'code 0)
                                          0))
                                      (message
                                        (if (list? err)
                                          (prop-ref err 'message "unknown error")
                                          "unknown error")))
                                   (scm-error 'mcp-error
                                              "mcp-call"
                                              "JSON-RPC error ~a: ~a"
                                              (list code message)
                                              (list err)))
                                 (if res-pair
                                   (cdr res-pair)
                                   (error "mcp-call: response missing both 'result' and 'error'" msg))))
                             (begin
                               (let
                                   ((nh (mcp-client-notification-handler client)))
                                 (when (procedure? nh)
                                   (catch #t
                                     (lambda ()
                                       (nh msg))
                                     (lambda _
                                       #f))))
                               (loop)))))))))))))
      (let
          ((result
             (catch 'mcp-error
               attempt
               (lambda (key subr fmt args extra)
                 (let*
                     ((code (car args))
                      (err (and (pair? extra) (car extra)))
                      (negotiated (and (= code -32022) (mcp-negotiate-from-error client err))))
                   (if negotiated
                     (begin (set-mcp-client-protocol-version! client negotiated) (attempt))
                     (scm-error key subr fmt args extra)))))))
        (let*
            ((rt-pair (and (list? result) (json-member "resultType" result)))
             (ih (mcp-client-input-handler client)))
          (if
              (and rt-pair (equal? (cdr rt-pair) "input_required") (procedure? ih))
            (let ((next-params (ih result cur-params)))
              (if next-params
                (call-round next-params)
                result))
            result))))))

;;;
;;; MCP High-Level Protocol Operations
;;;
(define*
  (mcp-discover client
                #:key
                (protocol-version %mcp-default-protocol-version)
                (capabilities #f)
                (client-info #f))
  "Send the 2026-07-28 'server/discover' request, negotiate the
highest mutually supported protocol version, update CLIENT's protocol-version,
and return the discovery result."
  (when capabilities (set-mcp-client-capabilities! client capabilities))
  (when client-info (set-mcp-client-info! client client-info))
  (set-mcp-client-protocol-version! client protocol-version)
  (let*
      ((result (mcp-call client "server/discover" '()))
       (versions-entry (and (list? result) (json-member "protocolVersions" result)))
       (single-entry (and (list? result) (json-member "protocolVersion" result)))
       (server-versions
         (cond
           ((and versions-entry
                 (or (vector? (cdr versions-entry)) (list? (cdr versions-entry))))
             (tools->list (cdr versions-entry)))
           ((and single-entry (string? (cdr single-entry))) (list (cdr single-entry)))
           (else '())))
       (negotiated
         (find
           (lambda (v)
             (member v server-versions))
           %mcp-supported-protocol-versions)))
    (when negotiated (set-mcp-client-protocol-version! client negotiated))
    result))

(define*
  (mcp-connect! client
                #:key
                (client-info '((name . "badb") (version . "0.1.0")))
                (capabilities '()))
  "Connect CLIENT to its MCP server using 2026-07-28 'server/discover',
falling back to legacy 'initialize' + 'notifications/initialized' if the server
returns method-not-found (-32601) or does not support 2026-07-28."
  (catch 'mcp-error
    (lambda ()
      (mcp-discover client #:client-info client-info #:capabilities capabilities))
    (lambda (key subr fmt args extra)
      (let ((code (car args)))
        (if
            (or (= code -32601) (= code -32600) (= code -32022))
          (begin
            (set-mcp-client-protocol-version! client "2024-11-05")
            (mcp-initialize client #:client-info client-info #:capabilities capabilities))
          (scm-error key subr fmt args extra))))))

(define*
  (mcp-initialize client
                  #:optional
                  (client-info-pos #f)
                  #:key
                  (client-info '((name . "badb") (version . "0.1.0")))
                  (protocol-version "2024-11-05")
                  (capabilities '()))
  "Send the legacy 'initialize' request with CLIENT-INFO, wait for response,
then send the 'notifications/initialized' notification. Returns the
initialization result."
  (let*
      ((info (or client-info-pos client-info))
       (params
         `((protocolVersion . ,protocol-version)
           (capabilities . ,capabilities)
           (clientInfo . ,info)))
       (result (mcp-call client "initialize" params)))
    (when (list? result)
      (let
          ((sv (json-member "protocolVersion" result)))
        (when (and sv (string? (cdr sv)))
          (set-mcp-client-protocol-version! client (cdr sv)))))
    (mcp-notify client "notifications/initialized")
    result))

(define %mcp-max-pages 100)

(define*
  (mcp-paginated-list client
                      method
                      key
                      #:optional
                      params
                      (max-pages %mcp-max-pages))
  "Call a paginated MCP list METHOD extracting KEY.
When PARAMS has no explicit cursor, follows nextCursor across pages,
capped at MAX-PAGES pages (default %mcp-max-pages) to bound acc size."
  (let
      ((explicit-cursor? (and (list? params) (json-member "cursor" params))))
    (if explicit-cursor?
      (let ((result (mcp-call client method params)))
        (if (list? result)
          (let ((entry (json-member key result)))
            (if entry
              (cdr entry)
              result))
          result))
      (let loop
        ((cur-params params) (acc '()) (first? #t) (pages 0))
        (let
            ((result (mcp-call client method cur-params)))
          (if (not (list? result))
            (if first?
              result
              (reverse acc))
            (let*
                ((entry (json-member key result))
                 (page
                   (if entry
                     (cdr entry)
                     '()))
                 (nc-pair (json-member "nextCursor" result))
                 (next-cursor
                   (and nc-pair
                        (string? (cdr nc-pair))
                        (not (string-null? (cdr nc-pair)))
                        (cdr nc-pair))))
              (if (and first? (not next-cursor))
                page
                (let
                    ((merged (append (reverse (tools->list page)) acc)))
                  (if next-cursor
                    (let
                        ((base
                           (if (list? params)
                             (filter
                               (lambda (p)
                                 (not (equal? (ensure-string (car p)) "cursor")))
                               params)
                             '())))
                      (if (>= pages max-pages)
                        (reverse merged)
                        (loop (cons `(cursor . ,next-cursor) base) merged #f (+ pages 1))))
                    (reverse merged)))))))))))

(define*
  (mcp-list-tools client #:optional params)
  "Call 'tools/list' (following nextCursor pagination when PARAMS has no
explicit cursor) and return the tools vector or list."
  (mcp-paginated-list client "tools/list" "tools" params))

(define
  (mcp-call-tool client tool-name arguments)
  "Call 'tools/call' with TOOL-NAME and ARGUMENTS and return the 'content' field."
  (let
      ((result (mcp-call-tool-result client tool-name arguments)))
    (if (list? result)
      (let ((entry (json-member "content" result)))
        (if entry
          (cdr entry)
          result))
      result)))

(define
  (mcp-call-tool-result client tool-name arguments)
  "Call 'tools/call' with TOOL-NAME and ARGUMENTS and return the full result alist."
  (let*
      ((name-str (ensure-string tool-name))
       (params `((name . ,name-str) (arguments . ,(or arguments '())))))
    (mcp-call client "tools/call" params)))

(define (mcp-format-tool-result result)
        "Format an MCP tools/call RESULT alist into a model/TUI-friendly string or alist."
        (if (not (list? result))
          result
          (let*
              ((sc-pair (json-member "structuredContent" result))
               (content-pair (json-member "content" result))
               (err-pair (json-member "isError" result))
               (is-err? (and err-pair (cdr err-pair))))
            (cond
              ((and is-err? content-pair)
                `((error . ,(cdr content-pair))
                  ,@(if sc-pair
                      `((structuredContent . ,(cdr sc-pair)))
                      '())))
              (sc-pair
                `((structuredContent . ,(cdr sc-pair))
                  ,@(if content-pair
                      `((content . ,(cdr content-pair)))
                      '())))
              (content-pair (cdr content-pair))
              (else result)))))

(define*
  (mcp-list-resources client #:optional params)
  "Call 'resources/list' with automatic pagination."
  (mcp-paginated-list client "resources/list" "resources" params))

(define*
  (mcp-list-resource-templates client #:optional params)
  "Call 'resources/templates/list' with automatic pagination."
  (mcp-paginated-list client
                      "resources/templates/list"
                      "resourceTemplates"
                      params))

(define (mcp-read-resource client uri)
        "Call 'resources/read' for URI and return the response result."
        (mcp-call client "resources/read" `((uri . ,(ensure-string uri)))))

(define*
  (mcp-list-prompts client #:optional params)
  "Call 'prompts/list' with automatic pagination."
  (mcp-paginated-list client "prompts/list" "prompts" params))

(define*
  (mcp-get-prompt client name #:optional (arguments #f))
  "Call 'prompts/get' with NAME and optional ARGUMENTS."
  (mcp-call client
            "prompts/get"
            `((name . ,(ensure-string name))
              ,@(if arguments
                  `((arguments . ,arguments))
                  '()))))

(define (mcp-set-log-level client level)
        "Call 'logging/setLevel' with LEVEL (e.g. \"info\", \"debug\")."
        (mcp-call client "logging/setLevel" `((level . ,(ensure-string level)))))

(define*
  (mcp-cancel-request! client request-id #:optional (reason #f))
  "Send a 'notifications/cancelled' notification for REQUEST-ID."
  (mcp-notify client
              "notifications/cancelled"
              `((requestId . ,request-id)
                ,@(if reason
                    `((reason . ,reason))
                    '()))))

(define %mcp-ext-apps-id "io.modelcontextprotocol/ext-apps")

(define (mcp-ext-apps-capabilities)
        "Client capability declaration for MCP Apps (io.modelcontextprotocol/ext-apps)
advertising TUI text/markdown fallback support."
        `((extensions .
                      ((,%mcp-ext-apps-id . ((mimeTypes . #("text/plain" "text/markdown"))))))))

(define (mcp-tool-ui-metadata tool)
        "Extract MCP Apps UI metadata (_meta.ui or _meta[ext-apps]) from TOOL, or #f."
        (let*
            ((meta-pair (and (list? tool) (json-member "_meta" tool)))
             (meta (and meta-pair (list? (cdr meta-pair)) (cdr meta-pair))))
          (and meta
               (let
                   ((p (or (json-member "ui" meta) (json-member %mcp-ext-apps-id meta))))
                 (and p (cdr p))))))

(define (mcp-strip-html-tags html-str)
        "Strip HTML tags from HTML-STR for TUI plain-text fallback rendering."
        (if (not (string? html-str))
          ""
          (let ((out (open-output-string)))
            (let loop
              ((i 0) (in-tag? #f) (n (string-length html-str)))
              (when (< i n)
                (let ((ch (string-ref html-str i)))
                  (cond
                    ((char=? ch #\<) (loop (+ i 1) #t n))
                    ((char=? ch #\>) (write-char #\space out) (loop (+ i 1) #f n))
                    (in-tag? (loop (+ i 1) #t n))
                    (else (write-char ch out) (loop (+ i 1) #f n))))))
            (string-trim-both
              (string-join
                (filter
                  (lambda (s)
                    (not (string-null? s)))
                  (string-split (get-output-string out) #\space))
                " ")))))

(define (mcp-fetch-tool-ui-fallback client tool)
        "Fetch a tool's ui:// resource via resources/read and render a TUI-safe
plain-text/markdown fallback, or #f if the tool has no ext-apps UI metadata."
        (let*
            ((ui-meta (mcp-tool-ui-metadata tool))
             (uri
               (and (list? ui-meta)
                    (let
                        ((p (or (json-member "resourceUri" ui-meta) (json-member "uri" ui-meta))))
                      (and p (cdr p))))))
          (and (string? uri)
               (let*
                   ((res (mcp-read-resource client uri))
                    (contents-pair (and (list? res) (json-member "contents" res)))
                    (items
                      (if contents-pair
                        (tools->list (cdr contents-pair))
                        '())))
                 (if (null? items)
                   (format #f "[UI ~a: empty]" uri)
                   (string-join
                     (map
                       (lambda (item)
                         (let*
                             ((mime (let ((p (json-member "mimeType" item))) (and p (cdr p))))
                              (txt (let ((p (json-member "text" item))) (or (and p (cdr p)) ""))))
                           (if
                               (and (string? mime) (string-contains mime "html"))
                             (mcp-strip-html-tags txt)
                             txt)))
                       items)
                     "\n"))))))

(define (mcp-close-client client)
        "Close CLIENT ports and reap child process without blocking indefinitely."
        (unless (mcp-client-closed? client)
          (set-mcp-client-closed?! client #t)
          (let
              ((in (mcp-client-in-port client))
               (out (mcp-client-out-port client))
               (pid (mcp-client-pid client)))
            (when (port? in) (hashq-remove! port/pid-table in))
            (when (and (port? out) (not (port-closed? out)))
              (catch #t
                (lambda ()
                  (close-port out))
                (lambda _
                  #f)))
            (when
                (and (port? in) (not (eq? in out)) (not (port-closed? in)))
              (catch #t
                (lambda ()
                  (close-port in))
                (lambda _
                  #f)))
            (when pid
              (catch #t
                (lambda ()
                  (let ((r1 (waitpid pid WNOHANG)))
                    (when (zero? (car r1))
                      (usleep 25000)
                      (let ((r2 (waitpid pid WNOHANG)))
                        (when (zero? (car r2))
                          (catch #t
                            (lambda ()
                              (kill pid SIGTERM))
                            (lambda _
                              #f))
                          (usleep 50000)
                          (let ((r3 (waitpid pid WNOHANG)))
                            (when (zero? (car r3))
                              (catch #t
                                (lambda ()
                                  (kill pid SIGKILL))
                                (lambda _
                                  #f))
                              (waitpid pid))))))))
                (lambda _
                  #f))))))

;;;
;;; MCP Manager Record and Operations
;;;
(define-record-type <mcp-manager>
                    (%make-mcp-manager servers config tool-index)
                    mcp-manager?
                    (servers mcp-manager-servers set-mcp-manager-servers!)
                    (config mcp-manager-config set-mcp-manager-config!)
                    (tool-index mcp-manager-tool-index set-mcp-manager-tool-index!))

(define* (make-mcp-manager #:optional (config #f))
         "Create an MCP manager, optionally initialized from CONFIG."
         (let*
             ((configured-servers
                (if config
                  (badb-config-mcp-servers config)
                  '()))
              (initial-servers
                (map
                  (lambda (entry)
                    (let ((name (car entry)) (spec (cdr entry)))
                      (cons name
                            `((spec . ,spec) (client . #f) (status . "stopped") (tools . ()) (error . #f)))))
                  configured-servers)))
           (%make-mcp-manager initial-servers config (make-hash-table 31))))

(define (mcp-manager-list-servers mgr)
        "Return list of alists describing configured and active MCP servers."
        (map
          (lambda (entry)
            (let*
                ((name (car entry)) (data (cdr entry))
                 (spec (or (assoc-ref data 'spec) '()))
                 (status (or (assoc-ref data 'status) "stopped"))
                 (client (assoc-ref data 'client))
                 (tools (or (assoc-ref data 'tools) '()))
                 (err (assoc-ref data 'error))
                 (pid (and client (mcp-client-pid client)))
                 (url (assoc-ref spec 'url))
                 (tr
                   (or (assoc-ref spec 'transport)
                       (if url
                         'http
                         'stdio))))
              `((name . ,name) (transport . ,(ensure-string tr))
                (url . ,url)
                (command . ,(or (assoc-ref spec 'command) ""))
                (args . ,(or (assoc-ref spec 'args) '()))
                (status . ,status)
                (running? . ,(string=? status "running"))
                (pid . ,pid)
                (tools-count . ,(length tools))
                (tools . ,tools)
                (auto-start . ,(or (assoc-ref spec 'auto-start) #f))
                (error . ,err))))
          (mcp-manager-servers mgr)))

(define (mcp-stop-entry-client! entry)
        "If ENTRY has an active client process, gracefully close it."
        (let ((client (and entry (assoc-ref (cdr entry) 'client))))
          (when client
            (catch #t
              (lambda () (mcp-close-client client))
              (lambda _ #f)))))

(define (mcp-manager-sync-config! mgr)
        "Persist MGR configuration to disk if a source path is registered."
        (let ((cfg (mcp-manager-config mgr)))
          (when (and cfg (badb-config-source-path cfg))
            (catch #t
              (lambda () (save-local-config! cfg (badb-config-source-path cfg)))
              (lambda _ #f)))))

(define (mcp-manager-get-server mgr name)
        "Retrieve internal server state for NAME or #f."
        (let* ((name-str (ensure-string name))
               (entry (assoc name-str (mcp-manager-servers mgr))))
          (and entry (cdr entry))))

(define*
  (mcp-manager-add-server! mgr
                           name-or-spec
                           #:optional
                           (command #f)
                           (args '())
                           #:key
                           (env '())
                           (auto-start #f)
                           (transport #f)
                           (url #f)
                           (headers '())
                           (auth #f))
  "Register or update an MCP server in MGR and persist to configuration if present."
  (let*
      ((is-spec?
         (and (pair? name-or-spec)
              (not (string? name-or-spec))
              (not (symbol? name-or-spec))))
       (spec
         (if is-spec?
           name-or-spec
           '()))
       (name-raw
         (if is-spec?
           (or (assoc-ref spec 'name) "server")
           name-or-spec))
       (name-str (ensure-string name-raw))
       (cmd
         (if is-spec?
           (or (assoc-ref spec 'command) "")
           (or command "")))
       (raw-args
         (if is-spec?
           (or (assoc-ref spec 'args) '())
           args))
       (args-list
         (cond
           ((list? raw-args) raw-args)
           ((string? raw-args) (list raw-args))
           (else '())))
       (env-list
         (if is-spec?
           (or (assoc-ref spec 'env) '())
           env))
       (auto-val
         (if is-spec?
           (assoc-ref spec 'auto-start)
           auto-start))
       (url-val
         (if is-spec?
           (assoc-ref spec 'url)
           url))
       (tr-val
         (if is-spec?
           (or (assoc-ref spec 'transport) (and url-val 'http))
           (or transport (and url-val 'http))))
       (hdr-val
         (if is-spec?
           (or (assoc-ref spec 'headers) '())
           headers))
       (auth-val
         (if is-spec?
           (assoc-ref spec 'auth)
           auth))
       (full-spec
         `((name . ,name-str) (command . ,cmd)
           (args . ,args-list)
           (env . ,env-list)
           (auto-start . ,auto-val)
           ,@(if tr-val
               `((transport . ,tr-val))
               '())
           ,@(if url-val
               `((url . ,url-val))
               '())
           ,@(if (and (list? hdr-val) (not (null? hdr-val)))
               `((headers . ,hdr-val))
               '())
           ,@(if auth-val
               `((auth . ,auth-val))
               '())))
       (servers (mcp-manager-servers mgr))
       (existing (assoc name-str servers)))
    (mcp-stop-entry-client! existing)
    (let*
        ((filtered (alist-remove name-str servers))
         (new-entry
           (cons name-str
                 `((spec . ,full-spec) (client . #f)
                   (status . "stopped")
                   (tools . ())
                   (error . #f)))))
      (set-mcp-manager-servers! mgr (cons new-entry filtered))
      (mcp-manager-rebuild-tool-index! mgr)
      (when (mcp-manager-config mgr)
        (badb-config-add-mcp-server!
          (mcp-manager-config mgr)
          name-str
          cmd
          args-list
          #:env
          env-list
          #:auto-start
          auto-val
          #:transport
          tr-val
          #:url
          url-val
          #:headers
          hdr-val
          #:auth
          auth-val)
        (mcp-manager-sync-config! mgr))
      #t)))

(define (mcp-manager-remove-server! mgr name)
        "Remove MCP server NAME from MGR, stopping it if running, and update config."
        (let*
            ((name-str (ensure-string name))
             (servers (mcp-manager-servers mgr))
             (existing (assoc name-str servers)))
          (when existing
            (mcp-stop-entry-client! existing)
            (set-mcp-manager-servers! mgr (alist-remove name-str servers))
            (mcp-manager-rebuild-tool-index! mgr)
            (when (mcp-manager-config mgr)
              (badb-config-remove-mcp-server! (mcp-manager-config mgr) name-str)
              (mcp-manager-sync-config! mgr))
            #t)))

(define (mcp-build-exec-arguments spec)
        "Resolve command line arguments and environment variables for an MCP server spec."
        (let* ((cmd (or (prop-ref spec 'command) ""))
               (args (or (prop-ref spec 'args) '()))
               (env-pairs (normalize-env-alist (or (prop-ref spec 'env) '()))))
          (if (null? env-pairs)
            (cons cmd args)
            (append (cons "env" (env-alist->exec-strings env-pairs))
                    (cons cmd args)))))

(define (mcp-manager-rebuild-tool-index! mgr)
        "Rebuild the inverted tool-name -> (server-name . client) hash table in MGR."
        (let ((idx (make-hash-table 31)))
          (for-each
            (lambda (entry)
              (let*
                  ((srv-name (car entry)) (data (cdr entry))
                   (status (or (prop-ref data 'status) ""))
                   (client (prop-ref data 'client))
                   (tools (or (prop-ref data 'tools) '())))
                (when (and (string=? status "running") client)
                  (for-each
                    (lambda (t)
                      (let ((n (prop-ref t 'name)))
                        (when n
                          (let ((n-str (ensure-string n))) (hash-set! idx n-str (cons srv-name client))))))
                    tools))))
            (mcp-manager-servers mgr))
          (set-mcp-manager-tool-index! mgr idx)
          idx))

(define (mcp-manager-update-server-state! mgr name spec client status tools error)
        "Update internal state record for server NAME in MGR."
        (let*
            ((name-str (ensure-string name))
             (updated-data
               `((spec . ,spec) (client . ,client)
                 (status . ,status)
                 (tools . ,(or tools '()))
                 (error . ,error))))
          (set-mcp-manager-servers! mgr
                                    (map
                                      (lambda (e)
                                        (if (string=? (car e) name-str)
                                          (cons name-str updated-data)
                                          e))
                                      (mcp-manager-servers mgr)))
          (mcp-manager-rebuild-tool-index! mgr)
          updated-data))

(define (mcp-manager-start-server! mgr name)
        "Connect (stdio subprocess or Streamable HTTP), discover/initialize,
and list tools for MCP server NAME.
Returns (values client tools-list error-or-#f)."
        (let*
            ((name-str (ensure-string name))
             (entry (assoc name-str (mcp-manager-servers mgr))))
          (if entry
            (let*
                ((data (cdr entry))
                 (status (assoc-ref data 'status))
                 (client (assoc-ref data 'client))
                 (spec (assoc-ref data 'spec))
                 (url (assoc-ref spec 'url))
                 (http?
                   (or (eq? (assoc-ref spec 'transport) 'http)
                       (equal? (assoc-ref spec 'transport) "http")
                       (string? url))))
              (if (and (string=? status "running") client)
                (values client (or (assoc-ref data 'tools) '()) #f)
                (let ((spawned-client #f))
                  (catch #t
                    (lambda ()
                      (let
                          ((nc
                             (if http?
                               (make-mcp-http-client url
                                                     #:headers
                                                     (or (assoc-ref spec 'headers) '())
                                                     #:auth
                                                     (assoc-ref spec 'auth))
                               (mcp-spawn-client (mcp-build-exec-arguments spec)))))
                        (set! spawned-client nc)
                        (mcp-connect! nc)
                        (let*
                            ((raw-tools
                               (catch #t
                                 (lambda ()
                                   (mcp-list-tools nc))
                                 (lambda _
                                   '())))
                             (tools (tools->list raw-tools)))
                          (mcp-manager-update-server-state! mgr name-str spec nc "running" tools #f)
                          (values nc tools #f))))
                    (lambda (key . err-args)
                      (when spawned-client
                        (catch #t
                          (lambda ()
                            (mcp-close-client spawned-client))
                          (lambda _
                            #f)))
                      (let
                          ((err-msg
                             (format #f "Failed to start server '~a' (~a): ~s" name-str key err-args)))
                        (mcp-manager-update-server-state! mgr name-str spec #f "error" '() err-msg)
                        (values #f '() err-msg)))))))
            (values #f '() (format #f "MCP server '~a' is not configured" name-str)))))

(define (mcp-manager-stop-server! mgr name)
        "Stop running MCP server NAME and release resources."
        (let* ((name-str (ensure-string name))
               (entry (assoc name-str (mcp-manager-servers mgr))))
          (and entry
               (let ((spec (assoc-ref (cdr entry) 'spec)))
                 (mcp-stop-entry-client! entry)
                 (mcp-manager-update-server-state! mgr name-str spec #f "stopped" '() #f)
                 #t))))

(define (mcp-manager-stop-all! mgr)
        "Stop all running MCP servers managed by MGR."
        (for-each (lambda (entry)
                    (mcp-manager-stop-server! mgr (car entry)))
                  (mcp-manager-servers mgr)))

(define* (mcp-manager-list-tools mgr #:optional (server-filter #f))
         "List available tools across active MCP servers, or for SERVER-FILTER if specified."
         (let ((running (filter (lambda (e) (string=? (or (assoc-ref (cdr e) 'status) "") "running"))
                                (mcp-manager-servers mgr))))
           (append-map
             (lambda (entry)
               (let* ((srv-name (car entry))
                      (tools (or (assoc-ref (cdr entry) 'tools) '())))
                 (if (or (not server-filter)
                         (string=? srv-name (ensure-string server-filter)))
                   (map (lambda (tool)
                          (cons (cons 'server srv-name) tool))
                        tools)
                   '())))
             running)))

(define*
  (mcp-manager-call-tool-result mgr arg1 arg2 #:optional (arg3 'unspecified))
  "Call an MCP tool and return the full result alist (content, structuredContent,
isError, resultType). Supports (mgr server tool args) or (mgr tool args)."
  (if (eq? arg3 'unspecified)
    (let*
        ((tool-name (ensure-string arg1))
         (arguments arg2)
         (idx (or (mcp-manager-tool-index mgr) (mcp-manager-rebuild-tool-index! mgr)))
         (matched
           (or (hash-ref idx tool-name)
               (hash-ref (mcp-manager-rebuild-tool-index! mgr) tool-name))))
      (if matched
        (mcp-call-tool-result (cdr matched) tool-name arguments)
        (error
          (format #f
                  "mcp-manager-call-tool-result: tool '~a' not found on any running server"
                  tool-name))))
    (mcp-call-tool-result (mcp-manager-server-client mgr arg1) arg2 arg3)))

(define*
  (mcp-manager-list-resources mgr #:optional (server-filter #f))
  "List available resources across active MCP servers, or for SERVER-FILTER."
  (let
      ((running
         (filter
           (lambda (e)
             (string=? (or (assoc-ref (cdr e) 'status) "") "running"))
           (mcp-manager-servers mgr))))
    (append-map
      (lambda (entry)
        (let*
            ((srv-name (car entry)) (client (assoc-ref (cdr entry) 'client)))
          (if
              (and client
                   (or (not server-filter) (string=? srv-name (ensure-string server-filter))))
            (map
              (lambda (r)
                (cons (cons 'server srv-name) r))
              (tools->list
                (catch #t
                  (lambda ()
                    (mcp-list-resources client))
                  (lambda _
                    '()))))
            '())))
      running)))

(define
  (mcp-manager-read-resource mgr server-name uri)
  "Read resource URI from SERVER-NAME in MGR."
  (mcp-read-resource (mcp-manager-server-client mgr server-name) uri))

(define*
  (mcp-manager-list-prompts mgr #:optional (server-filter #f))
  "List available prompts across active MCP servers, or for SERVER-FILTER."
  (let
      ((running
         (filter
           (lambda (e)
             (string=? (or (assoc-ref (cdr e) 'status) "") "running"))
           (mcp-manager-servers mgr))))
    (append-map
      (lambda (entry)
        (let*
            ((srv-name (car entry)) (client (assoc-ref (cdr entry) 'client)))
          (if
              (and client
                   (or (not server-filter) (string=? srv-name (ensure-string server-filter))))
            (map
              (lambda (p)
                (cons (cons 'server srv-name) p))
              (tools->list
                (catch #t
                  (lambda ()
                    (mcp-list-prompts client))
                  (lambda _
                    '()))))
            '())))
      running)))

(define*
  (mcp-manager-get-prompt mgr server-name prompt-name #:optional arguments)
  "Call 'prompts/get' on SERVER-NAME in MGR."
  (mcp-get-prompt
    (mcp-manager-server-client mgr server-name)
    prompt-name
    arguments))

(define
  (mcp-manager-server-client mgr server-name)
  "Return the active <mcp-client> for SERVER-NAME in MGR, or raise an error."
  (let*
      ((name-str (ensure-string server-name))
       (entry (assoc name-str (mcp-manager-servers mgr))))
    (unless entry (error (format #f "mcp-manager: server '~a' not found" name-str)))
    (let*
        ((data (cdr entry))
         (status (assoc-ref data 'status))
         (client (assoc-ref data 'client)))
      (unless (and (string=? status "running") client)
        (error (format #f "mcp-manager: server '~a' is not running" name-str)))
      client)))

(define* (mcp-manager-call-tool mgr arg1 arg2 #:optional (arg3 'unspecified))
         "Call an MCP tool. Supports:
(mcp-manager-call-tool mgr server-name tool-name arguments)
or (mcp-manager-call-tool mgr tool-name arguments) discovering the owning server."
         (if (eq? arg3 'unspecified)
           ;; Called as (mcp-manager-call-tool mgr tool-name arguments)
           (let*
               ((tool-name (ensure-string arg1))
                (arguments arg2)
                (idx (or (mcp-manager-tool-index mgr) (mcp-manager-rebuild-tool-index! mgr)))
                (matched (hash-ref idx tool-name)))
             (if matched
               (let ((client (cdr matched))) (mcp-call-tool client tool-name arguments))
               ;; Retry after full index rebuild if dynamically updated
               (let*
                   ((rebuilt (mcp-manager-rebuild-tool-index! mgr))
                    (retry-matched (hash-ref rebuilt tool-name)))
                 (if retry-matched
                   (let ((client (cdr retry-matched))) (mcp-call-tool client tool-name arguments))
                   (error
                     (format #f
                             "mcp-manager-call-tool: tool '~a' not found on any running server"
                             tool-name))))))
           ;; Called as (mcp-manager-call-tool mgr server-name tool-name arguments)
           (let*
               ((server-name (ensure-string arg1))
                (tool-name (ensure-string arg2))
                (arguments arg3)
                (entry (assoc server-name (mcp-manager-servers mgr))))
             (unless entry
               (error (format #f "mcp-manager-call-tool: server '~a' not found" server-name)))
             (let*
                 ((data (cdr entry))
                  (status (assoc-ref data 'status))
                  (client (assoc-ref data 'client)))
               (unless (and (string=? status "running") client)
                 (error
                   (format #f "mcp-manager-call-tool: server '~a' is not running" server-name)))
               (mcp-call-tool client tool-name arguments)))))
