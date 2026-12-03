;;; (geasa surfaces-acp spec.geis) — Contract verification for the ACP editor surface
;;;
;;; Covers the JSON-RPC framing, the initialize handshake, the session
;;; lifecycle, prompt streaming (message chunks and tool call notifications),
;;; the agent -> client request round trip that backs the permission gate,
;;; and cancellation.

(define-module (test surfaces-acp-spec)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (badb spec)
               #:use-module
               (badb kernel registry)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model mock)
               #:use-module
               (geasa runtimes-react plugin)
               #:use-module
               (geasa surfaces-acp plugin)
               #:use-module
               (json)
               #:use-module
               (web response)
               #:use-module
               (ice-9 threads)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (srfi srfi-13))

(spec-begin "surfaces-acp")

;;;
;;; Helpers

;;;
(define (acp-updates notifications kind)
        "Return the session/update notifications of KIND from NOTIFICATIONS."
        (filter
          (lambda (notification)
            (string=?
              (or
                (prop-ref (prop-ref (prop-ref notification 'params) 'update) 'sessionUpdate)
                "")
              kind))
          notifications))

(define (acp-chunk-texts notifications kind)
        "Return the text carried by each session update of KIND."
        (map
          (lambda (notification)
            (let
                ((content (prop-ref (prop-ref (prop-ref notification 'params) 'update) 'content)))
              (or (prop-ref content 'text) "")))
          (acp-updates notifications kind)))

(define (acp-tool-call-titles notifications)
        "Return the tool call titles announced by tool_call notifications."
        (map
          (lambda (notification)
            (or (prop-ref (prop-ref (prop-ref notification 'params) 'update) 'title) ""))
          (acp-updates notifications "tool_call")))

(define (acp-mock-client)
        "Return a model client bound to the mocked HTTP transport."
        (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))

(define (acp-sse . chunks)
        "Return an SSE body carrying CHUNKS."
        (string-append (apply string-append chunks) "data: [DONE]\n"))

(define (acp-content-chunk text)
        "Return an SSE chunk streaming TEXT as assistant content."
        (let* ((delta `((content . ,text)))
               (choice `((delta . ,delta)))
               (choices (list->vector (list choice))))
          (format #f "data: ~a\n\n" (scm->json-string `((choices . ,choices))))))

(define (acp-tool-chunk name arguments)
        "Return an SSE chunk asking for the tool NAME with ARGUMENTS."
        (let*
            ((fn `((name . ,name) (arguments . ,arguments)))
             (tool-call `((index . 0) (id . "call_1") (function . ,fn)))
             (delta `((tool_calls . #(,tool-call))))
             (choice `((delta . ,delta)))
             (choices (list->vector (list choice))))
          (format #f "data: ~a\n\n" (scm->json-string `((choices . ,choices))))))

(define (acp-tool-arguments alist)
        "Return the JSON text of the tool arguments ALIST."
        (scm->json-string alist))

(define*
  (acp-capturing-server client
                        tmp-dir
                        notifications
                        #:key
                        (permission-policy 'allow))
  "Return a server whose session updates are collected into the cell NOTIFICATIONS."
  (make-acp-server #:client
                   client
                   #:workspace
                   tmp-dir
                   #:permission-policy
                   permission-policy
                   #:initialized?
                   #t
                   #:notifier
                   (lambda (server notification)
                     (set-car! notifications (cons notification (car notifications))))))

;;;
;;; 1. Initialize handshake

;;;
(test-group "acp-initialize-handshake"
            (let*
                ((server (make-acp-server))
                 (response
                   (acp-handle-request server
                                       1
                                       "initialize"
                                       '((clientCapabilities . ((fs . ((readTextFile . #t)))))))))
              (test-equal "jsonrpc version" "2.0" (prop-ref response 'jsonrpc))
              (test-equal "request id echoed" 1 (prop-ref response 'id))
              (let ((result (prop-ref response 'result)))
                (test-equal "protocol version"
                            acp-protocol-version
                            (prop-ref result 'protocolVersion))
                (test-equal "agent name" "badb" (prop-ref (prop-ref result 'agentInfo) 'name))
                (test-equal "no auth methods" #() (prop-ref result 'authMethods))
                (test-equal "session loading unsupported"
                            #f
                            (prop-ref (prop-ref result 'agentCapabilities) 'loadSession)))
              (test-equal "client capabilities recorded"
                          '((fs . ((readTextFile . #t))))
                          (acp-server-client-capabilities server))))

;;;
;;; 2. Protocol errors

;;;
(test-group "acp-request-errors"
            (let*
                ((server (make-acp-server))
                 (uninit
                   (acp-handle-request server 6 "session/prompt" '((sessionId . "sess_nope"))))
                 (_ (acp-handle-request server 1 "initialize" '()))
                 (unknown (acp-handle-request server 7 "does/not/exist" '()))
                 (no-session
                   (acp-handle-request server 8 "session/prompt" '((sessionId . "sess_nope"))))
                 (no-mode-session
                   (acp-handle-request server 9 "session/set_mode" '((sessionId . "sess_nope")))))
              (test-equal "request before initialize is -32600"
                          -32600
                          (prop-ref (prop-ref uninit 'error) 'code))
              (test-equal "unknown method code"
                          -32601
                          (prop-ref (prop-ref unknown 'error) 'code))
              (test-equal "unknown session code on prompt"
                          -32002
                          (prop-ref (prop-ref no-session 'error) 'code))
              (test-equal
                "unknown session data.sessionId on prompt"
                "sess_nope"
                (prop-ref (prop-ref (prop-ref no-session 'error) 'data) 'sessionId))
              (test-equal "unknown session code on set_mode"
                          -32002
                          (prop-ref (prop-ref no-mode-session 'error) 'code))
              (test-equal
                "unknown session data.sessionId on set_mode"
                "sess_nope"
                (prop-ref (prop-ref (prop-ref no-mode-session 'error) 'data) 'sessionId))))

;;;
;;; 3. Session lifecycle

;;;
(test-group "acp-session-lifecycle"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-acp-session-XXXXXX"))
                 (server
                   (make-acp-server #:client
                                    (acp-mock-client)
                                    #:workspace
                                    tmp-dir
                                    #:initialized?
                                    #t))
                 (response (acp-handle-request server 2 "session/new" `((cwd . ,tmp-dir))))
                 (missing
                   (acp-handle-request server 6 "session/new" (quote ((mcpServers . #())))))
                 (result (prop-ref response 'result))
                 (session-id (prop-ref result 'sessionId))
                 (session (acp-session-find server session-id)))
              (test-equal "session/new without cwd is -32602"
                          -32602
                          (prop-ref (prop-ref missing (quote error)) (quote code)))
              (test-assert "session id is a string" (string? session-id))
              (test-assert "session id is namespaced" (string-prefix? "sess_" session-id))
              (test-equal "default mode advertised"
                          "default"
                          (prop-ref (prop-ref result 'modes) 'currentModeId))
              (test-assert "session registered" (acp-session? session))
              (test-equal "session cwd" tmp-dir (acp-session-cwd session))
              (test-assert "filesystem tool available"
                           (procedure? (registry-lookup (acp-session-reg session) "read_file")))
              (test-assert "spec gate tool available"
                           (procedure? (registry-lookup (acp-session-reg session) "spec.verify")))
              (system* "rm" "-rf" tmp-dir)))

;;;
;;; 4. Prompt streaming

;;;
(test-group "acp-prompt-streams-message-chunks"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-acp-prompt-XXXXXX"))
                 (notifications (list '()))
                 (server
                   (acp-capturing-server (acp-mock-client) tmp-dir notifications))
                 (session (acp-new-session server #:cwd tmp-dir))
                 (session-id (acp-session-id session))
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (values (build-response #:code 200)
                                    (open-input-string (acp-sse (acp-content-chunk "Hello from badb.")))))))
              (parameterize ((current-http-post mock-poster))
                            (let
                                ((response
                                   (acp-handle-request server
                                                       3
                                                       "session/prompt"
                                                       `((sessionId . ,session-id) (prompt . #(((type . "text") (text . "hi"))))))))
                              (test-equal "stop reason"
                                          "end_turn"
                                          (prop-ref (prop-ref response 'result) 'stopReason))))
              (test-equal
                "assistant text streamed as message chunks"
                '("Hello from badb.")
                (acp-chunk-texts (car notifications) "agent_message_chunk"))
              (test-assert "user prompt reached the session"
                           (any
                             (lambda (message)
                               (string=? (or (prop-ref message 'content) "") "hi"))
                             (react-session-messages (acp-session-react session))))
              (system* "rm" "-rf" tmp-dir)))

;;;
;;; 5. Tool call notifications

;;;
(test-group "acp-prompt-reports-tool-calls"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-acp-tools-XXXXXX"))
                 (notifications (list '()))
                 (server
                   (acp-capturing-server (acp-mock-client) tmp-dir notifications))
                 (target (string-append tmp-dir "/hello.txt"))
                 (_
                   (call-with-output-file target
                                          (lambda (port)
                                            (display "hello" port))))
                 (session (acp-new-session server #:cwd tmp-dir))
                 (session-id (acp-session-id session))
                 (turn 0)
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! turn (+ turn 1))
                            (values (build-response #:code 200)
                                    (open-input-string
                                      (if (= turn 1)
                                        (acp-sse
                                          (acp-tool-chunk "read_file" (acp-tool-arguments `(("path" . ,target)))))
                                        (acp-sse (acp-content-chunk "done"))))))))
              (parameterize ((current-http-post mock-poster))
                            (acp-handle-request server
                                                4
                                                "session/prompt"
                                                `((sessionId . ,session-id)
                                                  (prompt . #(((type . "text") (text . "read the file")))))))
              (test-equal "tool call announced"
                          '("read_file")
                          (acp-tool-call-titles (car notifications)))
              (test-equal "tool call completed"
                          1
                          (length (acp-updates (car notifications) "tool_call_update")))
              (test-assert "tool observation recorded"
                           (any
                             (lambda (message)
                               (string-contains (or (prop-ref message 'content) "") "hello"))
                             (react-session-messages (acp-session-react session))))
              (system* "rm" "-rf" tmp-dir)))

;;;
;;; 6. Agent -> client request round trip

;;;
(test-group "acp-client-request-round-trip"
            (let*
                ((in-ports (pipe))
                 (out-ports (pipe))
                 (server (make-acp-server #:in-port (car in-ports) #:out-port (cdr out-ports)))
                 (answered #f)
                 (thread
                   (call-with-new-thread
                     (lambda ()
                       (set! answered
                             (acp-client-request! server
                                                  "session/request_permission"
                                                  '((sessionId . "sess_1"))))))))
              (let loop ((n 0))
                        (when (and (not (hash-ref (acp-server-pending server) "acp-0" #f)) (< n 500))
                          (usleep 10000)
                          (loop (+ n 1))))
              (let*
                  ((line (read-line (car out-ports)))
                   (request (json-string->scm line))
                   (id (prop-ref request "id")))
                (test-equal "request id is namespaced" "acp-0" id)
                (test-equal "request method"
                            "session/request_permission"
                            (prop-ref request "method"))
                (acp-route-response! server
                                     `((jsonrpc . "2.0") (id . ,id)
                                       (result . ((outcome . ((outcome . "selected") (optionId . "allow"))))))))
              (join-thread thread)
              (test-assert "response routed back to the caller" answered)
              (test-equal "outcome selected"
                          "selected"
                          (prop-ref (prop-ref (prop-ref answered 'result) 'outcome) 'outcome))))

;;;
;;; 7. Permission gate

;;;
(test-group
  "acp-permission-gate-denies-unapproved-tools"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-perm-XXXXXX"))
       (in-ports (pipe))
       (out-ports (pipe))
       (server
         (make-acp-server #:client
                          (acp-mock-client)
                          #:workspace
                          tmp-dir
                          #:in-port
                          (car in-ports)
                          #:out-port
                          (cdr out-ports)
                          #:permission-policy
                          'ask
                          #:initialized?
                          #t))
       (target (string-append tmp-dir "/hello.txt"))
       (_
         (call-with-output-file target
                                (lambda (port)
                                  (display "hello" port))))
       (session (acp-new-session server #:cwd tmp-dir))
       (session-id (acp-session-id session))
       (turn 0)
       (mock-poster
         (lambda* (uri #:key body headers streaming?)
                  (set! turn (+ turn 1))
                  (values (build-response #:code 200)
                          (open-input-string
                            (if (= turn 1)
                              (acp-sse
                                (acp-tool-chunk "read_file" (acp-tool-arguments `(("path" . ,target)))))
                              (acp-sse (acp-content-chunk "done"))))))))
    (call-with-new-thread
      (lambda ()
        (let loop
          ()
          (let ((line (read-line (car out-ports))))
            (when (and line (not (eof-object? line)))
              (let*
                  ((message (json-string->scm line))
                   (method (prop-ref message "method"))
                   (id (prop-ref message "id")))
                (when
                    (and message (string=? method "session/request_permission"))
                  (acp-route-response! server
                                       `((jsonrpc . "2.0") (id . ,id)
                                         (result . ((outcome . ((outcome . "selected") (optionId . "reject"))))))))
                (loop)))))))
    (parameterize ((current-http-post mock-poster))
                  (let
                      ((response
                         (acp-handle-request server
                                             5
                                             "session/prompt"
                                             `((sessionId . ,session-id)
                                               (prompt . #(((type . "text") (text . "read the file"))))))))
                    (test-equal "prompt still completes"
                                "end_turn"
                                (prop-ref (prop-ref response 'result) 'stopReason))))
    (test-assert
      "tool call was blocked by the client"
      (any
        (lambda (message)
          (string-contains (or (prop-ref message 'content) "") "denied"))
        (react-session-messages (acp-session-react session))))
    (system* "rm" "-rf" tmp-dir)))

;;;
;;; 8. Cancellation

;;;
(test-group "acp-session-cancellation"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-acp-cancel-XXXXXX"))
                 (server (make-acp-server #:client (acp-mock-client) #:workspace tmp-dir))
                 (session (acp-new-session server #:cwd tmp-dir)))
              (test-assert "not cancelled initially" (not (acp-session-cancel? session)))
              (acp-cancel-session! server session)
              (test-assert "cancel flag set" (acp-session-cancel? session))
              (test-assert "interrupt queued for the runtime"
                           (steering-has-interrupt? (acp-session-steering session)))
              (system* "rm" "-rf" tmp-dir)))

(test-group "acp-session-steering"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-acp-steer-XXXXXX"))
                 (server (make-acp-server #:client (acp-mock-client) #:workspace tmp-dir))
                 (session (acp-new-session server #:cwd tmp-dir))
                 (drain! (@@ (geasa runtimes-react plugin) steering-drain!)))
              (acp-handle-notification server
                                       "session/steer"
                                       `((sessionId . ,(acp-session-id session)) (message . "focus on tests")))
              (test-equal
                "session/steer queues the message as a string"
                '("focus on tests")
                (drain! (acp-session-steering session)))
              (test-assert "empty steer message is rejected"
                           (not (acp-steer-session! server session "")))
              (test-assert "unknown session steer is rejected"
                           (not (acp-steer-session! server #f "hi")))
              (system* "rm" "-rf" tmp-dir)))

;;;
;;; 9. Serving over stdio

;;;
(test-group "acp-serves-json-rpc-over-stdio"
            (let*
                ((in-ports (pipe)) (out-ports (pipe))
                 (server (make-acp-server #:in-port (car in-ports) #:out-port (cdr out-ports))))
              (display
                "\n{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}\n{bad json\n{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"authenticate\",\"params\":{}}\n"
                (cdr in-ports))
              (force-output (cdr in-ports))
              (close-port (cdr in-ports))
              (define server-thread
                      (call-with-new-thread
                        (lambda ()
                          (acp-serve-stdio server))))
              (let*
                  ((r1 (json-string->scm (read-line (car out-ports))))
                   (r2 (json-string->scm (read-line (car out-ports))))
                   (r3 (json-string->scm (read-line (car out-ports)))))
                (test-equal "jsonrpc envelope" "2.0" (prop-ref r1 "jsonrpc"))
                (test-equal "response id" 1 (prop-ref r1 "id"))
                (test-equal "response protocol version"
                            acp-protocol-version
                            (prop-ref (prop-ref r1 "result") "protocolVersion"))
                (test-equal
                  "malformed json yields -32700 parse error"
                  -32700
                  (prop-ref (prop-ref r2 "error") "code"))
                (test-equal
                  "server survives malformed json and answers next request"
                  2
                  (prop-ref r3 "id")))
              (join-thread server-thread 5)))

(test-group
  "acp-client-handshake-and-prompt-over-pipes"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-client-XXXXXX"))
       (c2s (pipe))
       (s2c (pipe))
       (mock-poster
         (lambda* (uri #:key body headers streaming?)
                  (values (build-response #:code 200)
                          (open-input-string (acp-sse (acp-content-chunk "Hello via ACP client."))))))
       (server
         (make-acp-server #:in-port
                          (car c2s)
                          #:out-port
                          (cdr s2c)
                          #:client
                          (acp-mock-client)
                          #:workspace
                          tmp-dir
                          #:permission-policy
                          'allow))
       (client (make-acp-client #:in-port (car s2c) #:out-port (cdr c2s))))
    (parameterize ((current-http-post mock-poster))
                  (let
                      ((srv-thread
                         (call-with-new-thread
                           (lambda ()
                             (acp-serve-stdio server)))))
                    (test-assert "client initially not initialized"
                                 (not (acp-client-initialized? client)))
                    (let
                        ((sid (acp-client-handshake! client #:cwd tmp-dir)))
                      (test-assert "client initialized after handshake"
                                   (acp-client-initialized? client))
                      (test-assert "session-id returned" (string? sid))
                      (let
                          ((res (acp-client-prompt! client "Say hello")))
                        (test-equal "stopReason is end_turn" "end_turn" (assoc-ref res 'stop-reason))
                        (test-assert "streamed content captured"
                                     (string-contains (assoc-ref res 'content) "Hello via ACP client."))))
                    (acp-client-close! client)
                    (test-assert "client marked closed" (acp-client-closed? client))
                    (close-port (car c2s))
                    (close-port (cdr s2c))
                    (join-thread srv-thread (+ (car (gettimeofday)) 2))))
    (system* "rm" "-rf" tmp-dir)))

(test-group
  "acp-client-permission-gate-and-workspace-scoping"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-client-perm-XXXXXX"))
       (c2s (pipe))
       (s2c (pipe))
       (turn 0)
       (perm-calls '())
       (updates '())
       (mock-poster
         (lambda* (uri #:key body headers streaming?)
                  (set! turn (+ turn 1))
                  (if (= turn 1)
                    (values (build-response #:code 200)
                            (open-input-string
                              (acp-sse
                                (acp-tool-chunk "write_file"
                                                (acp-tool-arguments '(("path" . "note.txt") ("content" . "hello-acp")))))))
                    (values (build-response #:code 200)
                            (open-input-string (acp-sse (acp-content-chunk "File written.")))))))
       (server
         (make-acp-server #:in-port
                          (car c2s)
                          #:out-port
                          (cdr s2c)
                          #:client
                          (acp-mock-client)
                          #:workspace
                          tmp-dir
                          #:permission-policy
                          'ask))
       (client
         (make-acp-client #:in-port
                          (car s2c)
                          #:out-port
                          (cdr c2s)
                          #:on-update
                          (lambda (_sid upd)
                            (set! updates (cons upd updates)))
                          #:permission-handler
                          (lambda (params)
                            (set! perm-calls (cons params perm-calls))
                            'allow))))
    (parameterize ((current-http-post mock-poster))
                  (let
                      ((srv-thread
                         (call-with-new-thread
                           (lambda ()
                             (acp-serve-stdio server)))))
                    (acp-client-handshake! client
                                           #:cwd
                                           tmp-dir
                                           #:allowed-tools
                                           '("write_file" "read_file"))
                    (let
                        ((res (acp-client-prompt! client "Write note.txt")))
                      (test-equal "stopReason end_turn" "end_turn" (assoc-ref res 'stop-reason))
                      (test-assert "content received"
                                   (string-contains (assoc-ref res 'content) "File written."))
                      (test-assert "permission handler was consulted" (pair? perm-calls))
                      (test-assert "on-update callback received updates" (pair? updates))
                      (test-assert "file written inside workspace cwd"
                                   (file-exists? (string-append tmp-dir "/note.txt"))))
                    (acp-client-close! client)
                    (close-port (car c2s))
                    (close-port (cdr s2c))
                    (join-thread srv-thread (+ (car (gettimeofday)) 2))))
    (system* "rm" "-rf" tmp-dir)))

(test-group
  "acp-client-final-content-excludes-intermediate-tool-turns"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-final-XXXXXX"))
       (c2s (pipe))
       (s2c (pipe))
       (turn 0)
       (mock-poster
         (lambda* (uri #:key body headers streaming?)
                  (set! turn (+ turn 1))
                  (if (= turn 1)
                    (values (build-response #:code 200)
                            (open-input-string
                              (acp-sse
                                (acp-content-chunk "Let me check note.txt...")
                                (acp-tool-chunk "write_file"
                                                (acp-tool-arguments '(("path" . "note.txt") ("content" . "ok")))))))
                    (values (build-response #:code 200)
                            (open-input-string (acp-sse (acp-content-chunk "Final verified answer.")))))))
       (server
         (make-acp-server #:in-port
                          (car c2s)
                          #:out-port
                          (cdr s2c)
                          #:client
                          (acp-mock-client)
                          #:workspace
                          tmp-dir
                          #:permission-policy
                          'allow))
       (client (make-acp-client #:in-port (car s2c) #:out-port (cdr c2s))))
    (parameterize ((current-http-post mock-poster))
                  (let
                      ((srv-thread
                         (call-with-new-thread
                           (lambda ()
                             (acp-serve-stdio server)))))
                    (acp-client-handshake! client #:cwd tmp-dir)
                    (let
                        ((res (acp-client-prompt! client "Check note.txt")))
                      (test-equal "final-content has only final turn"
                                  "Final verified answer."
                                  (assoc-ref res 'final-content)))
                    (acp-client-close! client)
                    (close-port (car c2s))
                    (close-port (cdr s2c))
                    (join-thread srv-thread (+ (car (gettimeofday)) 2))))
    (system* "rm" "-rf" tmp-dir)))

(test-group
  "acp-workspace-scoping-uses-registration-metadata"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-scope-XXXXXX"))
       (root (canonicalize-path tmp-dir))
       (reg (make-registry))
       (_
         (registry-attach! reg
                           "meta_read"
                           (lambda (p)
                             p)
                           #:metadata
                           '((workspace-scope . path) (tool-kind . "read"))))
       (_
         (registry-attach! reg
                           "meta_shell"
                           (lambda (c)
                             (if (and (list? c) (assoc "command" c))
                               (cdr (assoc "command" c))
                               c))
                           #:metadata
                           '((workspace-scope . shell))))
       (_
         (registry-attach! reg
                           "mystery_tool"
                           (lambda (p)
                             p)))
       (_
         (registry-attach! reg
                           "read_file"
                           (lambda (p)
                             p)))
       (_ (acp-scope-registry-to-workspace! reg tmp-dir))
       (meta-read (registry-lookup reg "meta_read"))
       (meta-shell (registry-lookup reg "meta_shell"))
       (mystery (registry-lookup reg "mystery_tool"))
       (legacy-read (registry-lookup reg "read_file")))
    (test-equal
      "metadata-scoped path tool resolves a relative path against the workspace"
      (string-append root "/a.txt")
      (meta-read "a.txt"))
    (test-equal
      "metadata-scoped path tool passes absolute paths through unchanged"
      "/etc/hostname"
      (meta-read "/etc/hostname"))
    (test-equal
      "metadata-scoped path tool rewrites alist path keys"
      (string-append root "/b.txt")
      (assoc-ref (meta-read '(("path" . "b.txt"))) "path"))
    (test-equal
      "metadata-scoped shell tool prefixes a plain command with cd <root>"
      (string-append "cd '" root "' && ls")
      (meta-shell "ls"))
    (test-equal
      "metadata-scoped shell tool rewrites alist command keys"
      (string-append "cd '" root "' && make")
      (meta-shell '(("command" . "make"))))
    (test-equal
      "unknown tool without metadata stays unscoped"
      "x.txt"
      (mystery "x.txt"))
    (test-equal
      "legacy-listed tool without metadata stays scoped (backward compatibility)"
      (string-append root "/c.txt")
      (legacy-read "c.txt"))
    (test-equal
      "legacy-listed tool passes absolute paths through unchanged"
      "/abs/path"
      (legacy-read "/abs/path"))
    (test-equal
      "workspace-scope metadata survives the wrapping re-attach"
      'path
      (assoc-ref (registry-metadata reg "meta_read") 'workspace-scope))
    (test-equal
      "acp-tool-kind reads tool-kind metadata"
      "execute"
      (acp-tool-kind "meta_read" '((tool-kind . "execute"))))
    (test-equal
      "acp-tool-kind metadata wins over the legacy table"
      "search"
      (acp-tool-kind "read_file" '((tool-kind . "search"))))
    (test-equal
      "acp-tool-kind falls back to the legacy table without metadata"
      "read"
      (acp-tool-kind "read_file"))
    (test-equal
      "acp-tool-kind defaults to other for unknown tools"
      "other"
      (acp-tool-kind "mystery_tool"))
    (test-equal
      "tool_call notification reports the metadata kind"
      "execute"
      (prop-ref
        (prop-ref
          (prop-ref
            (acp-tool-call-notification "sess_x"
                                        '((name . "meta_read"))
                                        #:meta
                                        '((tool-kind . "execute")))
            'params)
          'update)
        'kind))
    (system* "rm" "-rf" tmp-dir)))

(test-group
  "acp-builtin-tools-carry-registration-metadata"
  (let*
      ((tmp-dir (mkdtemp "/tmp/badb-acp-builtin-meta-XXXXXX"))
       (server
         (make-acp-server #:client
                          (acp-mock-client)
                          #:workspace
                          tmp-dir
                          #:initialized?
                          #t))
       (session (acp-new-session server #:cwd tmp-dir))
       (reg (acp-session-reg session)))
    (test-equal
      "read_file carries workspace-scope path metadata"
      'path
      (assoc-ref (registry-metadata reg "read_file") 'workspace-scope))
    (test-equal
      "read_file carries tool-kind read metadata"
      "read"
      (assoc-ref (registry-metadata reg "read_file") 'tool-kind))
    (test-equal
      "read_file keeps its schema metadata alongside the scope entries"
      #t
      (if
          (assoc-ref (registry-metadata reg "read_file") 'parameters)
        #t
        #f))
    (test-equal "edit_file carries path scope"
                'path
                (assoc-ref (registry-metadata reg "edit_file") 'workspace-scope))
    (test-equal
      "edit_file carries tool-kind edit metadata"
      "edit"
      (assoc-ref (registry-metadata reg "edit_file") 'tool-kind))
    (test-equal "file_search carries path scope"
                'path
                (assoc-ref (registry-metadata reg "file_search") 'workspace-scope))
    (test-equal
      "bash carries workspace-scope shell metadata"
      'shell
      (assoc-ref (registry-metadata reg "bash") 'workspace-scope))
    (test-equal
      "bash carries tool-kind execute metadata"
      "execute"
      (assoc-ref (registry-metadata reg "bash") 'tool-kind))
    (test-equal "execute_command carries shell scope"
                'shell
                (assoc-ref (registry-metadata reg "execute_command") 'workspace-scope))
    (test-equal "sh carries shell scope"
                'shell
                (assoc-ref (registry-metadata reg "sh") 'workspace-scope))
    (test-equal "run_tests carries shell scope"
                'shell
                (assoc-ref (registry-metadata reg "run_tests") 'workspace-scope))
    (test-equal "spec.lock carries path scope"
                'path
                (assoc-ref (registry-metadata reg "spec.lock") 'workspace-scope))
    (let
        ((probe (string-append tmp-dir "/probe.txt")))
      (call-with-output-file probe
                             (lambda (p)
                               (display "probe-content" p)))
      (let
          ((res ((registry-lookup reg "read_file") "probe.txt" 0 5 #f #f #f)))
        (test-assert
          "session built-in read_file is workspace-scoped via its metadata"
          (and (string? res) (string-contains res "probe-content")))))
    (let*
        ((legacy-reg (make-registry))
         (_
           (registry-attach! legacy-reg
                             "read_file"
                             (lambda (p)
                               p)))
         (_
           (registry-attach! legacy-reg
                             "bash"
                             (lambda (c)
                               c)))
         (_ (acp-scope-registry-to-workspace! legacy-reg tmp-dir))
         (meta-reg (make-registry))
         (_
           (registry-attach! meta-reg
                             "read_file"
                             (lambda (p)
                               p)
                             #:metadata
                             '((workspace-scope . path) (tool-kind . "read"))))
         (_
           (registry-attach! meta-reg
                             "bash"
                             (lambda (c)
                               c)
                             #:metadata
                             '((workspace-scope . shell) (tool-kind . "execute"))))
         (_ (acp-scope-registry-to-workspace! meta-reg tmp-dir)))
      (test-equal
        "metadata-scoped path tool resolves like the legacy-scoped tool (relative)"
        ((registry-lookup legacy-reg "read_file") "a.txt")
        ((registry-lookup meta-reg "read_file") "a.txt"))
      (test-equal
        "metadata-scoped path tool resolves like the legacy-scoped tool (absolute)"
        ((registry-lookup legacy-reg "read_file") "/abs/x")
        ((registry-lookup meta-reg "read_file") "/abs/x"))
      (test-equal
        "metadata-scoped path tool rewrites alist keys like the legacy-scoped tool"
        (assoc-ref
          ((registry-lookup legacy-reg "read_file") '(("path" . "b.txt")))
          "path")
        (assoc-ref
          ((registry-lookup meta-reg "read_file") '(("path" . "b.txt")))
          "path"))
      (test-equal
        "metadata-scoped shell tool prefixes like the legacy-scoped tool"
        ((registry-lookup legacy-reg "bash") "ls")
        ((registry-lookup meta-reg "bash") "ls")))
    (system* "rm" "-rf" tmp-dir)))

(spec-end)

(spec-exit)