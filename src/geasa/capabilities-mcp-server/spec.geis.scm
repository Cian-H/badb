;;; test-mcp-server.scm — Tests for (geasa capabilities-mcp-server plugin) and (badb capabilities filetree-mcp)
;;;
;;; Drives the stdio MCP core from string ports, asserting the
;;; initialize handshake, tools/list, tools/call dispatch, and the
;;; unknown-method error path, then exercises the filetree handler
;;; functions directly against a temp directory with known contents.

(define-module (test test-mcp-server)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (badb spec)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (json)
               #:use-module
               (ice-9 format)
               #:use-module
               (web request)
               #:use-module
               (web response)
               #:use-module
               (web uri)
               #:use-module
               (geasa capabilities-mcp-server plugin)
               #:use-module
               (badb capabilities filetree-mcp))

(spec-begin "capabilities-mcp-server")

;;;
;;; 1. Stdio driver: request lines in, parsed JSON-RPC out.
;;;
(define (serve-lines! server lines)
        "Feed LINES of JSON-RPC requests to SERVER's stdio loop, capturing
the output; return the responses parsed from JSON, in order."
        (let ((out (open-output-string)))
          (parameterize ((current-input-port
                           (open-input-string (string-join lines "\n")))
                         (current-output-port out))
                        (mcp-serve-stdio server))
          (filter-map
            (lambda (line)
              (let ((trimmed (string-trim-both line)))
                (if (string-null? trimmed)
                  #f
                  (json-string->scm trimmed))))
            (string-split (get-output-string out) #\newline))))

(define (response-for responses id)
        "Return the response in RESPONSES carrying the given request ID."
        (find (lambda (r) (equal? (assoc-ref r "id") id)) responses))

(define (response-text response)
        "Return the text carried by a tools/call result RESPONSE."
        (assoc-ref (vector-ref (assoc-ref (assoc-ref response "result") "content") 0)
                   "text"))

(define echo-server
        (let ((tools (list `((name . "echo")
                             (description . "echoes its argument")
                             (inputSchema . ((type . "object")))))))
          `(("name" . "echo-test")
            ("version" . "0.0.1")
            ("tools" . ,(list->vector tools))
            ("handlers"
             . (("echo" . ,(lambda (args)
                             (format #f "echo: ~a" (assoc-ref args "x")))))))))

;;;
;;; 2. Core protocol: handshake, ping, list, dispatch, errors.
;;;
(test-group "mcp-core-protocol"
            (let ((responses
                    (serve-lines!
                      echo-server
                      (list
                        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
                        "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"
                        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}"
                        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/list\"}"
                        "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\"name\":\"echo\",\"arguments\":{\"x\":\"hi\"}}}"
                        "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\"name\":\"nope\",\"arguments\":{}}}"
                        "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"bogus/method\"}"))))
              (test-equal "notifications get no response" 6 (length responses))

              (let* ((init (response-for responses 1))
                     (result (assoc-ref init "result"))
                     (info (assoc-ref result "serverInfo")))
                (test-equal "initialize echoes the server name"
                            "echo-test"
                            (assoc-ref info "name"))
                (test-equal "initialize echoes the server version"
                            "0.0.1"
                            (assoc-ref info "version"))
                (test-equal "initialize pins the protocol version"
                            "2024-11-05"
                            (assoc-ref result "protocolVersion"))
                (test-assert "initialize advertises the tools capability"
                             (assoc-ref (assoc-ref result "capabilities") "tools")))

              (test-equal "ping returns ok"
                          "ok"
                          (assoc-ref (assoc-ref (response-for responses 2) "result")
                                     "status"))

              (let* ((listing (response-for responses 3))
                     (tools (assoc-ref (assoc-ref listing "result") "tools")))
                (test-assert "tools/list returns a vector of tool defs" (vector? tools))
                (test-equal "tools/list carries the defined tools" 1 (vector-length tools))
                (test-equal "tool def carries its name"
                            "echo"
                            (assoc-ref (vector-ref tools 0) "name")))

              (test-equal "tools/call dispatches to the handler"
                          "echo: hi"
                          (response-text (response-for responses 4)))

              (test-equal "unknown tool is a JSON-RPC error"
                          -32602
                          (assoc-ref (assoc-ref (response-for responses 5) "error") "code"))
              (test-assert "unknown tool error names the tool"
                           (string-contains
                             (assoc-ref (assoc-ref (response-for responses 5) "error") "message")
                             "nope"))

              (test-equal "unknown method is a JSON-RPC error"
                          -32601
                          (assoc-ref (assoc-ref (response-for responses 6) "error") "code"))))

;;;
;;; 3. Filetree fixtures: a temp directory with known contents.
;;;
(define %fixture-dir "/tmp/badb-test-filetree")

(define (write-file! path contents)
        "Write CONTENTS to PATH, creating it fresh."
        (call-with-output-file path (lambda (port) (display contents port))))

(define (make-fixture!)
        "Recreate the %fixture-dir tree of known contents: two top-level
files, a nested sub/deep directory, plus .git and hidden entries that
must never be listed."
        (system* "rm" "-rf" %fixture-dir)
        (mkdir %fixture-dir)
        (write-file! (string-append %fixture-dir "/alpha.scm")
                     ";;; fixture\n(define %fixture-constant 42)\n\n(define (fixture-handler args)\n  \"doc\"\n  (assoc-ref args \"x\"))\n")
        (write-file! (string-append %fixture-dir "/notes.txt")
                     "first note line\nsecond note line\n")
        (mkdir (string-append %fixture-dir "/sub"))
        (mkdir (string-append %fixture-dir "/sub/deep"))
        (write-file! (string-append %fixture-dir "/sub/deep/buried.scm")
                     "(define buried 1)\n")
        (mkdir (string-append %fixture-dir "/.git"))
        (write-file! (string-append %fixture-dir "/.git/config") "[core]\n")
        (write-file! (string-append %fixture-dir "/.hidden") "hidden\n"))

(make-fixture!)

;;;
;;; 4. tree: indented project tree.
;;;
(test-group "filetree-tree"
            (let ((out (filetree-tree %fixture-dir '())))
              (test-assert "tree lists top-level files" (string-contains out "alpha.scm"))
              (test-assert "tree marks directories with a slash suffix"
                           (string-contains out "sub/"))
              (test-assert "tree reaches the default depth of 3"
                           (string-contains out "buried.scm"))
              (test-assert "tree skips .git" (not (string-contains out ".git")))
              (test-assert "tree skips hidden entries" (not (string-contains out ".hidden")))
              (test-assert "tree reports file and directory counts"
                           (string-contains out "2 directories, 3 files")))

            (let* ((out (filetree-tree %fixture-dir '(("depth" . 1))))
                   (summary (last (string-split out #\newline))))
              (test-assert "depth 1 lists top-level entries"
                           (string-contains out "alpha.scm"))
              (test-assert "depth 1 hides deeper entries"
                           (not (string-contains out "buried.scm")))
              (test-equal "depth 1 counts only listed entries and flags truncation"
                          "1 directories, 2 files (truncated)"
                          summary)))

;;;
;;; 5. find: case-insensitive name search.
;;;
(test-group "filetree-find"
            (let ((out (filetree-find %fixture-dir '(("pattern" . "ALPHA")))))
              (test-assert "find matches case-insensitively"
                           (string-contains out "alpha.scm"))
              (test-assert "find reports a single match in the singular"
                           (string-contains out "1 match:")))

            (let ((out (filetree-find %fixture-dir '(("pattern" . "buried")))))
              (test-assert "find returns relative paths"
                           (string-contains out "sub/deep/buried.scm")))

            (let ((out (filetree-find %fixture-dir '(("pattern" . "s")))))
              (test-assert "find reports plural matches" (string-contains out "4 matches:"))
              (test-assert "find never returns .git contents"
                           (not (string-contains out "config")))
              (test-assert "find never returns hidden entries"
                           (not (string-contains out ".hidden"))))

            (test-assert "find without a pattern reports the missing argument"
                         (string-contains (filetree-find %fixture-dir '()) "missing argument: pattern")))

(test-group "filetree-find-cap"
            (let ((dir "/tmp/badb-test-filetree-cap"))
              (system* "rm" "-rf" dir)
              (mkdir dir)
              (let loop ((i 0))
                        (when (< i 105)
                          (write-file! (string-append dir "/hit-" (number->string i) ".txt") "x\n")
                          (loop (+ i 1))))
              (let* ((out (filetree-find dir '(("pattern" . "hit"))))
                     (hits (filter (lambda (l) (string-contains l "hit-"))
                                   (string-split out #\newline))))
                (test-assert "find reports the full count past the cap"
                             (string-contains out "105 matches:"))
                (test-equal "find caps listed matches at 100" 100 (length hits))
                (test-assert "find notes the truncation"
                             (string-contains out "showing first 100")))
              (system* "rm" "-rf" dir)))

;;;
;;; 6. outline: per-file structure.
;;;
(test-group "filetree-outline"
            (let ((out (filetree-outline %fixture-dir '(("path" . "alpha.scm")))))
              (test-assert "scheme outline lists constant defines with line numbers"
                           (string-contains out "2: define %fixture-constant"))
              (test-assert "scheme outline lists procedure defines"
                           (string-contains out "4: define fixture-handler")))

            (let ((out (filetree-outline %fixture-dir '(("path" . "notes.txt")))))
              (test-assert "plain outline reports the line count"
                           (string-contains out "2 lines"))
              (test-assert "plain outline reports the first line"
                           (string-contains out "first note line")))

            (test-assert "outline rejects directories"
                         (string-contains (filetree-outline %fixture-dir '(("path" . "sub")))
                                          "directory"))
            (test-assert "outline rejects paths escaping the workspace root"
                         (string-contains (filetree-outline %fixture-dir '(("path" . "../../etc")))
                                          "escapes workspace root"))
            (test-assert "outline rejects missing paths"
                         (string-contains (filetree-outline %fixture-dir '(("path" . "no-such.scm")))
                                          "no such path"))
            (test-assert "outline without a path reports the missing argument"
                         (string-contains (filetree-outline %fixture-dir '()) "missing argument: path")))

;;;
;;; 7. read: bounded file contents.
;;;
(test-group "filetree-read"
            (let ((out (filetree-read %fixture-dir '(("path" . "alpha.scm")))))
              (test-assert "read returns the file contents"
                           (string-contains out "fixture-handler"))
              (test-assert "untruncated read carries no truncation note"
                           (not (string-contains out "truncated"))))

            (let ((out (filetree-read %fixture-dir
                                      '(("path" . "alpha.scm") ("max-chars" . 10)))))
              (test-assert "bounded read truncates at max-chars"
                           (string-prefix? ";;; fixtur" out))
              (test-assert "bounded read notes the truncation point"
                           (string-contains out "truncated at 10 chars")))

            (test-assert "read rejects paths escaping the workspace root"
                         (string-contains (filetree-read %fixture-dir
                                                         '(("path" . "../../../etc/passwd")))
                                          "escapes workspace root"))
            (test-assert "read rejects directories"
                         (string-contains (filetree-read %fixture-dir '(("path" . "sub")))
                                          "directory")))

;;;
;;; 8. Server assembly: the filetree server over stdio.
;;;
(test-group "filetree-server"
            (let ((server (make-filetree-server %fixture-dir)))
              (test-equal "server def carries the filetree name"
                          "filetree"
                          (assoc-ref server "name"))
              (test-equal "server def carries the module version"
                          %filetree-version
                          (assoc-ref server "version"))

              (let ((responses
                      (serve-lines!
                        server
                        (list
                          "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
                          "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}"
                          "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"tree\",\"arguments\":{}}}"
                          "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\"name\":\"read\",\"arguments\":{\"path\":\"notes.txt\"}}}"))))
                (test-equal "initialize advertises the filetree name"
                            "filetree"
                            (assoc-ref
                              (assoc-ref (assoc-ref (response-for responses 1) "result")
                                         "serverInfo")
                              "name"))
                (test-equal "tools/list serves the four filetree tools"
                            4
                            (vector-length
                              (assoc-ref (assoc-ref (response-for responses 2) "result")
                                         "tools")))
                (test-assert "tree tool call returns the fixture tree"
                             (string-contains (response-text (response-for responses 3)) "alpha.scm"))
                (test-assert "read tool call returns the file contents"
                             (string-contains (response-text (response-for responses 4))
                                              "first note line")))))

(test-group "mcp-2026-07-28-stateless"
            (let
                ((responses
                   (serve-lines! echo-server
                                 (list
                                   "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"name\":\"echo\",\"arguments\":{\"x\":\"stateless\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"ping\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"1999-01-01\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2026-07-28\"}}"))))
              (test-equal "all 5 requests produce responses" 5 (length responses))
              (let*
                  ((disc (response-for responses 1))
                   (res (assoc-ref disc "result"))
                   (vers (vector->list (assoc-ref res "protocolVersions"))))
                (test-equal
                  "server/discover resultType is complete"
                  "complete"
                  (assoc-ref res "resultType"))
                (test-assert "server/discover lists 2026-07-28" (member "2026-07-28" vers))
                (test-assert "server/discover lists 2024-11-05" (member "2024-11-05" vers))
                (test-equal "server/discover serverInfo name"
                            "echo-test"
                            (assoc-ref (assoc-ref res "serverInfo") "name")))
              (let
                  ((tl (assoc-ref (response-for responses 2) "result")))
                (test-equal
                  "stateless tools/list carries resultType complete"
                  "complete"
                  (assoc-ref tl "resultType"))
                (test-assert "stateless tools/list returns tools"
                             (vector? (assoc-ref tl "tools"))))
              (let ((tc (response-for responses 3)))
                (test-equal
                  "stateless tools/call dispatches without initialize"
                  "echo: stateless"
                  (response-text tc))
                (test-equal
                  "stateless tools/call carries resultType complete"
                  "complete"
                  (assoc-ref (assoc-ref tc "result") "resultType")))
              (let*
                  ((err-resp (response-for responses 4))
                   (err (assoc-ref err-resp "error"))
                   (supported (vector->list (assoc-ref (assoc-ref err "data") "supported"))))
                (test-eq "unsupported version returns -32022" -32022 (assoc-ref err "code"))
                (test-assert
                  "error data.supported includes 2026-07-28"
                  (member "2026-07-28" supported)))
              (let
                  ((init-res (assoc-ref (response-for responses 5) "result")))
                (test-equal
                  "initialize echoes requested supported version"
                  "2026-07-28"
                  (assoc-ref init-res "protocolVersion")))))

(test-group "mcp-phase2-primitives"
            (let*
                ((full-server
                   `(("name" . "rich-server") ("version" . "1.0.0")
                     ("page-size" . 1)
                     ("tools" .
                      ,(vector
                         `((name . "struct")
                           (description . "returns structuredContent")
                           (inputSchema . ((type . "object"))))
                         `((name . "ask")
                           (description . "returns input_required")
                           (inputSchema . ((type . "object"))))))
                     ("handlers" .
                      (("struct" .
                        ,(lambda (_args)
                           `((structuredContent . ((answer . 42))))))
                       ("ask" .
                        ,(lambda (args)
                           (if (assoc-ref args "answer")
                             `((resultType . "complete")
                               (content .
                                        #(((type . "text") (text . ,(format #f "got: ~a" (assoc-ref args "answer")))))))
                             `((resultType . "input_required") (prompt . "Provide answer")))))))
                     ("resources" .
                      ,(vector `((uri . "mem://readme") (name . "readme") (mimeType . "text/plain"))))
                     ("resource-readers" .
                      (("mem://readme" .
                        ,(lambda (_uri)
                           "hello resource"))))
                     ("resource-templates" .
                      ,(vector `((uriTemplate . "mem://{id}") (name . "item"))))
                     ("prompts" . ,(vector `((name . "greet") (description . "greeting prompt"))))
                     ("prompt-handlers" .
                      (("greet" .
                        ,(lambda (args)
                           (format #f "Hi ~a" (or (assoc-ref args "who") "world"))))))))
                 (responses
                   (serve-lines! full-server
                                 (list
                                   "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"cursor\":\"1\"}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/call\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"name\":\"struct\",\"arguments\":{}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"name\":\"ask\",\"arguments\":{}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"resources/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"resources/read\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"uri\":\"mem://readme\"}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"resources/templates/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"prompts/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"prompts/get\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"name\":\"greet\",\"arguments\":{\"who\":\"badb\"}}}"))))
              (test-equal "all 10 requests responded" 10 (length responses))
              (let
                  ((caps
                     (assoc-ref (assoc-ref (response-for responses 1) "result") "capabilities")))
                (test-assert
                  "server advertises resources capability"
                  (assoc-ref caps "resources"))
                (test-assert "server advertises prompts capability" (assoc-ref caps "prompts")))
              (let
                  ((p1 (assoc-ref (response-for responses 2) "result"))
                   (p2 (assoc-ref (response-for responses 3) "result")))
                (test-equal "page 1 has 1 tool" 1 (vector-length (assoc-ref p1 "tools")))
                (test-equal "page 1 nextCursor is 1" "1" (assoc-ref p1 "nextCursor"))
                (test-equal "page 2 has 1 tool" 1 (vector-length (assoc-ref p2 "tools")))
                (test-assert "page 2 has no nextCursor" (not (assoc-ref p2 "nextCursor"))))
              (let
                  ((sc-res (assoc-ref (response-for responses 4) "result")))
                (test-equal "structuredContent preserved"
                            42
                            (assoc-ref (assoc-ref sc-res "structuredContent") "answer"))
                (test-assert "fallback text content generated"
                             (vector? (assoc-ref sc-res "content"))))
              (let
                  ((mrtr-res (assoc-ref (response-for responses 5) "result")))
                (test-equal "MRTR resultType is input_required"
                            "input_required"
                            (assoc-ref mrtr-res "resultType")))
              (test-equal
                "resources/read returns resource text"
                "hello resource"
                (assoc-ref
                  (vector-ref
                    (assoc-ref (assoc-ref (response-for responses 7) "result") "contents")
                    0)
                  "text"))
              (test-equal
                "resources/templates/list returns template"
                "item"
                (assoc-ref
                  (vector-ref
                    (assoc-ref (assoc-ref (response-for responses 8) "result") "resourceTemplates")
                    0)
                  "name"))
              (test-equal
                "prompts/get returns rendered prompt message"
                "Hi badb"
                (assoc-ref
                  (assoc-ref
                    (vector-ref
                      (assoc-ref (assoc-ref (response-for responses 10) "result") "messages")
                      0)
                    "content")
                  "text"))))

(test-group "mcp-streamable-http"
            (let
                ((uri (string->uri "http://127.0.0.1:8080/mcp"))
                 (empty-port
                   (lambda ()
                     (open-input-string ""))))
              ;; 1. POST server/discover -> 200 OK
              (call-with-values
                (lambda ()
                  (mcp-handle-http-request echo-server
                                           (build-request uri
                                                          #:method
                                                          'POST
                                                          #:port
                                                          (empty-port)
                                                          #:headers
                                                          '((mcp-protocol-version . "2026-07-28")))
                                           "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\",\"params\":{}}"))
                (lambda (resp body)
                  (test-eq "discover returns 200" 200 (response-code resp))
                  (let ((parsed (json-string->scm body)))
                    (test-equal "discover resultType is complete"
                                "complete"
                                (assoc-ref (assoc-ref parsed "result") "resultType")))))
              ;; 2. POST notification -> 202 Accepted
              (call-with-values
                (lambda ()
                  (mcp-handle-http-request echo-server
                                           (build-request uri #:method 'POST #:port (empty-port))
                                           "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"))
                (lambda (resp body)
                  (test-eq "notification returns 202" 202 (response-code resp))
                  (test-equal "notification body is empty" "" body)))
              ;; 3. POST unsupported MCP-Protocol-Version -> 400 Bad Request with -32022
              (call-with-values
                (lambda ()
                  (mcp-handle-http-request echo-server
                                           (build-request uri
                                                          #:method
                                                          'POST
                                                          #:port
                                                          (empty-port)
                                                          #:headers
                                                          '((mcp-protocol-version . "1999-01-01")))
                                           "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\",\"params\":{}}"))
                (lambda (resp body)
                  (test-eq "unsupported version returns HTTP 400" 400 (response-code resp))
                  (let ((parsed (json-string->scm body)))
                    (test-eq "error code is -32022"
                             -32022
                             (assoc-ref (assoc-ref parsed "error") "code")))))
              ;; 4. GET -> 405 Method Not Allowed
              (call-with-values
                (lambda ()
                  (mcp-handle-http-request echo-server
                                           (build-request uri #:method 'GET #:port (empty-port))
                                           ""))
                (lambda (resp _body)
                  (test-eq "GET returns 405" 405 (response-code resp))))))

(test-group "mcp-phase5-ext-apps"
            (let*
                ((app-server
                   `(("name" . "ui-server") ("version" . "1.0.0")
                     ("ext-apps" . #t)
                     ("tools" .
                      ,(vector
                         `((name . "view") (description . "view dashboard")
                           (_meta . ((ui . ((resourceUri . "ui://dash")))))
                           (inputSchema . ((type . "object"))))))
                     ("handlers" . ())
                     ("resources" .
                      ,(vector `((uri . "ui://dash") (name . "dash") (mimeType . "text/html"))))
                     ("resource-readers" .
                      (("ui://dash" .
                        ,(lambda (_uri)
                           `((uri . "ui://dash") (mimeType . "text/html")
                             (text . "<h1>Dashboard</h1><p>Status: OK</p>"))))))))
                 (responses
                   (serve-lines! app-server
                                 (list
                                   "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"server/discover\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}"
                                   "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"resources/read\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"},\"uri\":\"ui://dash\"}}"))))
              (let*
                  ((caps
                     (assoc-ref (assoc-ref (response-for responses 1) "result") "capabilities"))
                   (exts (assoc-ref caps "extensions")))
                (test-assert
                  "server advertises io.modelcontextprotocol/ext-apps"
                  (assoc-ref exts "io.modelcontextprotocol/ext-apps")))
              (let
                  ((txt
                     (assoc-ref
                       (vector-ref
                         (assoc-ref (assoc-ref (response-for responses 2) "result") "contents")
                         0)
                       "text")))
                (test-assert "ui://dash resource returns HTML"
                             (string-contains txt "Dashboard")))))

(spec-end)
(spec-exit)

(system* "rm" "-rf" %fixture-dir)
