;;; test-model.scm — Test suite for (geasa providers-model plugin)
;;;
;;; Comprehensive SRFI-64 tests covering client records, payload formatting,
;;; SSE line and event parsing, delta extraction, and model-complete / model-stream.

(define-module (test test-model) #:use-module
               (srfi srfi-64)
               #:use-module
               (badb spec)
               #:use-module
               (json)
               #:use-module
               (web uri)
               #:use-module
               (web response)
               #:use-module
               (ice-9 rdelim)
               #:use-module
               (ice-9 optargs)
               #:use-module
               (rnrs bytevectors)
               #:use-module
               (geasa providers-model plugin)
               #:use-module
               (geasa providers-model openai)
               #:use-module
               (ice-9 threads)
               #:use-module
               (geasa providers-model mock))

(spec-begin "providers-model")

;;;
;;; 1. Client Record Creation and Accessors
;;;
(test-group "client-record"
            (let ((client (make-model-client #:endpoint "https://api.openai.com/v1/chat/completions"
                                             #:api-key "sk-test-12345"
                                             #:model "gpt-4o")))
              (test-assert "model-client? predicate matches" (model-client? client))
              (test-assert "model-client? returns #f on non-client" (not (model-client? "not-a-client")))
              (test-assert "model-client? returns #f on list" (not (model-client? '(endpoint "foo"))))
              (test-equal "model-client-endpoint returns configured endpoint"
                          "https://api.openai.com/v1/chat/completions" (model-client-endpoint client))
              (test-equal "model-client-api-key returns configured key" "sk-test-12345" (model-client-api-key client))
              (test-equal "model-client-model returns configured model" "gpt-4o" (model-client-model client)))

            ;; Defaults
            (let ((default-client (make-model-client)))
              (test-assert "make-model-client with defaults returns client" (model-client? default-client))
              (test-equal "default endpoint is localhost ollama"
                          "http://localhost:11434/v1/chat/completions" (model-client-endpoint default-client))
              (test-equal "default api-key is #f" #f (model-client-api-key default-client))
              (test-equal "default model is 'default'" "default" (model-client-model default-client))
              (test-assert "allow-missing-thinking defaults to #t"
                           (model-client-allow-missing-thinking? default-client)))

            ;; Strict OpenAI-compatible APIs (e.g. api.mistral.ai) reject extra body fields.
            (let ((strict-client (make-model-client #:endpoint "https://api.mistral.ai/v1"
                                                    #:api-key "mstrl-test"
                                                    #:model "mistral-large-latest"
                                                    #:allow-missing-thinking? #f)))
              (test-assert "allow-missing-thinking? can be disabled per client"
                           (not (model-client-allow-missing-thinking? strict-client)))
              (test-assert "flag does not affect the model field"
                           (string=? "mistral-large-latest" (model-client-model strict-client))))

            ;; Positional arguments
            (let ((pos-client (make-model-client "http://custom:8000/v1" "pos-key" "llama3")))
              (test-equal "positional endpoint" "http://custom:8000/v1" (model-client-endpoint pos-client))
              (test-equal "positional api-key" "pos-key" (model-client-api-key pos-client))
              (test-equal "positional model" "llama3" (model-client-model pos-client))))

;;;
;;; 2. Chat Request Formatting
;;;
(test-group "format-chat-request"
            ;; Non-streaming payload with single message alist
            (let* ((json-str (format-chat-request '(("role" . "user") ("content" . "Hello world"))
                                                  #:model "gpt-4o"
                                                  #:temperature 0.7
                                                  #:stream #f))
                   (parsed (json-string->scm json-str)))
              (test-assert "returns valid json string" (string? json-str))
              (test-equal "model is set" "gpt-4o" (assoc-ref parsed "model"))
              (test-equal "temperature is set" 0.7 (assoc-ref parsed "temperature"))
              (test-equal "stream is false for non-streaming" #f (assoc-ref parsed "stream"))
              (test-assert "messages array is present" (vector? (assoc-ref parsed "messages")))
              (let* ((msgs (assoc-ref parsed "messages"))
                     (m0 (vector-ref msgs 0)))
                (test-equal "message role is user" "user" (assoc-ref m0 "role"))
                (test-equal "message content matches" "Hello world" (assoc-ref m0 "content"))))

            ;; Streaming payload with string prompt
            (let* ((json-str (format-chat-request "Stream test"
                                                  #:model "llama3"
                                                  #:stream #t))
                   (parsed (json-string->scm json-str)))
              (test-equal "stream is true for streaming" #t (assoc-ref parsed "stream"))
              (test-equal "model matches" "llama3" (assoc-ref parsed "model"))
              (test-assert "temperature omitted when #f" (not (assoc-ref parsed "temperature"))))

            ;; allow_missing_thinking is a Qwen3-style chat-template flag: sent by
            ;; default (local reasoning-model servers need it) but omittable for
            ;; strict OpenAI-compatible APIs.
            (test-assert "allow_missing_thinking sent by default"
                         (assoc-ref (json-string->scm
                                      (format-chat-request "x" #:model "qwen3"))
                                    "allow_missing_thinking"))
            (test-assert "allow_missing_thinking omitted when disabled"
                         (not (assoc-ref (json-string->scm
                                           (format-chat-request "x" #:model "mistral-large-latest"
                                                                #:allow-missing-thinking #f))
                                         "allow_missing_thinking")))

            ;; Harness-internal _badb_* provenance keys must never reach the wire:
            ;; strict APIs (api.mistral.ai) reject unknown body fields.  Tool specs
            ;; reach the formatter with either symbol or string keys.
            (let* ((sym-tool
                     '((type . "function")
                       (function . ((name . "bash")
                                    (description . "Run a command")
                                    (parameters . ((type . "object")
                                                   (properties . ((command . ((type . "string")))))
                                                   (required . #("command"))))
                                    (_badb_source . "registry")
                                    (_badb_original_id . "bash")))))
                   (str-tool
                     '(("type" . "function")
                       ("function" . (("name" . "checkpoint_create")
                                      ("_badb_source" . "registry")))))
                   (payload (json-string->scm
                              (format-chat-request "x" #:model "m"
                                                   #:tools (list sym-tool str-tool))))
                   (payload-json (scm->json-string payload))
                   (tools-v (assoc-ref payload "tools")))
              (test-assert "no _badb keys leak into the request payload"
                           (not (string-contains payload-json "_badb")))
              (test-equal "both tools survive the strip" 2 (vector-length tools-v))
              (test-assert "symbol-keyed tool keeps name and parameters"
                           (let ((fn (assoc-ref (vector-ref tools-v 0) "function")))
                             (and fn
                                  (equal? "bash" (assoc-ref fn "name"))
                                  (assoc-ref fn "parameters"))))
              (test-assert "string-keyed tool keeps name"
                           (equal? "checkpoint_create"
                                   (assoc-ref (assoc-ref (vector-ref tools-v 1) "function") "name")))
              (test-assert "stripped tool keeps the function type wrapper"
                           (equal? "function" (assoc-ref (vector-ref tools-v 0) "type"))))

            ;; Flat tool specs (e.g. without (type . "function") or (function . ...))
            ;; are automatically normalized to OpenAI-compliant envelopes.
            (let* ((flat-tool
                     '((name . "tool_search")
                       (description . "Search for tools")
                       (parameters . ((type . "object")
                                      (properties . ((query . ((type . "string")))))))))
                   (payload (json-string->scm
                              (format-chat-request "x" #:model "m"
                                                   #:tools (list flat-tool))))
                   (tools-v (assoc-ref payload "tools")))
              (test-equal "flat tool wrapped in tools array" 1 (vector-length tools-v))
              (let ((t0 (vector-ref tools-v 0)))
                (test-equal "flat tool receives function type" "function" (assoc-ref t0 "type"))
                (let ((fn (assoc-ref t0 "function")))
                  (test-assert "flat tool receives function object" (pair? fn))
                  (test-equal "function name preserved" "tool_search" (assoc-ref fn "name"))
                  (test-equal "function description preserved" "Search for tools" (assoc-ref fn "description")))))

            ;; The strict-OpenAI message profile (the dump2 422: assistant tool
            ;; turns carry a fabricated reasoning_content trace that strict APIs
            ;; reject; local reasoning-template servers require it).
            (let* ((history
                     (list
                       (list (cons "role" "user") (cons "content" "hi"))
                       '((role . "assistant")
                         (reasoning_content . "Invoking read_file...")
                         (content . "")
                         (tool_calls . #(((id . "call-1") (type . "function")
                                          (function . ((name . "read_file")
                                                       (arguments . "{}")))))))
                       '((role . "tool") (tool_call_id . "call-1") (content . "result"))))
                   (strict-json
                     (parameterize ((current-send-reasoning? #f))
                                   (format-chat-request history #:model "m")))
                   (lenient-json (format-chat-request history #:model "m")))
              (test-assert "strict profile drops reasoning_content from messages"
                           (not (string-contains strict-json "reasoning_content")))
              (test-assert "strict profile keeps tool_calls, tool_call_id and names"
                           (and (string-contains strict-json "tool_calls")
                                (string-contains strict-json "tool_call_id")
                                (string-contains strict-json "read_file")))
              (test-assert "lenient profile keeps the reasoning trace"
                           (string-contains lenient-json "reasoning_content"))
              (test-assert "lenient profile injects Thinking... when the trace is absent"
                           (string-contains
                             (format-chat-request
                               '((role . "assistant") (content . "")
                                 (tool_calls . #(((id . "c") (type . "function")
                                                  (function . ((name . "bash") (arguments . "{}")))))))
                               #:model "m")
                             "Thinking..."))
              ;; model-complete binds the profile from the client's strict flag
              (let* ((captured #f)
                     (poster
                       (lambda* (uri #:key (body #f) (headers '()) (streaming? #f))
                                (set! captured body)
                                (values (build-response #:code 200)
                                        "{\"choices\": [{\"message\": {\"content\": \"ok\"}}]}")))
                     (strict-client (make-model-client #:endpoint "http://x/v1" #:model "m"
                                                       #:allow-missing-thinking? #f))
                     (lenient-client (make-model-client #:endpoint "http://x/v1" #:model "m")))
                (model-complete strict-client history #:http-poster poster)
                (test-assert "strict client sends a clean message array"
                             (not (string-contains captured "reasoning_content")))
                (set! captured #f)
                (model-complete lenient-client history #:http-poster poster)
                (test-assert "lenient client still sends the trace"
                             (string-contains captured "reasoning_content"))))


            ;; Payload with max-tokens
            (let* ((json-str (format-chat-request "Token test"
                                                  #:model "reflection/beam-1.0-501b-a23b"
                                                  #:max-tokens 2048))
                   (parsed (json-string->scm json-str)))
              (test-equal "max_tokens is set in payload" 2048 (assoc-ref parsed "max_tokens")))

            ;; Multi-message with system and user roles
            (let* ((messages (list '((role . "system") (content . "Be concise."))
                                   '((role . "user") (content . "Hi!"))))
                   (json-str (format-chat-request messages #:model "claude-3-opus"))
                   (parsed (json-string->scm json-str))
                   (msgs (assoc-ref parsed "messages")))
              (test-equal "two messages converted" 2 (vector-length msgs))
              (test-equal "first message role is system" "system" (assoc-ref (vector-ref msgs 0) "role"))
              (test-equal "second message role is user" "user" (assoc-ref (vector-ref msgs 1) "role")))

            ;; as-alist option
            (let ((alist (format-chat-request "Bare prompt" #:as-alist #t)))
              (test-assert "as-alist returns pair" (pair? alist))
              (test-assert "as-alist contains messages key" (assoc-ref alist "messages")))

            ;; Tool message validation and UI card filtering
            (let* ((valid-tool `((role . "tool") (tool_call_id . "call_abc123") (name . "read_file") (content . "hello file")))
                   (invalid-tool-no-id `((role . "tool") (content . "⚙ Invoking tool: read_file")))
                   (invalid-tool-empty-id `((role . "tool") (tool_call_id . "") (content . "empty id")))
                   (ui-log-call `((role . "tool-call") (content . "⚙ Invoking tool...")))
                   (ui-log-result `((role . "tool-result") (content . "✓ Tool returned...")))
                   (ui-notice `((role . "notice") (content . "welcome")))
                   (ui-error `((role . "error") (content . "something failed")))
                   (raw-msgs (list `((role . "user") (content . "test"))
                                   invalid-tool-no-id
                                   invalid-tool-empty-id
                                   ui-log-call
                                   ui-log-result
                                   ui-notice
                                   ui-error
                                   valid-tool))
                   (normalized (normalize-messages raw-msgs)))
              (test-assert "valid tool message satisfies valid-api-message?" (valid-api-message? valid-tool))
              (test-assert "tool message missing tool_call_id fails valid-api-message?"
                           (not (valid-api-message? invalid-tool-no-id)))
              (test-assert "tool message with empty tool_call_id fails valid-api-message?"
                           (not (valid-api-message? invalid-tool-empty-id)))
              (test-assert "tool-call UI role fails valid-api-message?" (not (valid-api-message? ui-log-call)))
              (test-assert "tool-result UI role fails valid-api-message?" (not (valid-api-message? ui-log-result)))
              (test-assert "notice UI role fails valid-api-message?" (not (valid-api-message? ui-notice)))
              (test-assert "error UI role fails valid-api-message?" (not (valid-api-message? ui-error)))
              (test-equal "normalize-messages filters out all invalid and UI messages" 2 (vector-length normalized))
              (test-equal "first preserved message is user" "user" (assoc-ref (vector-ref normalized 0) "role"))
              (test-equal "second preserved message is valid tool" "tool" (assoc-ref (vector-ref normalized 1) "role"))
              (test-equal "preserved tool message has tool_call_id"
                          "call_abc123" (assoc-ref (vector-ref normalized 1) "tool_call_id"))))

;;;
;;; 3. SSE Line Parsing (parse-sse-line)
;;;
(test-group "parse-sse-line"
            ;; Normal data lines
            (test-equal "parse normal data line with space"
                        "{\"choices\": [1]}"
                        (parse-sse-line "data: {\"choices\": [1]}"))
            (test-equal
              "parse normal data line without space after colon"
              "{\"foo\": 42}"
              (parse-sse-line "data:{\"foo\": 42}"))
            (test-equal "parse plain text data line"
                        "hello world"
                        (parse-sse-line "data: hello world"))
            (test-equal "parse data line with CRLF trailing"
                        "test payload"
                        (parse-sse-line "data: test payload\r\n"))
            (test-equal
              "parse data line preserving secondary leading space"
              "  two leading spaces"
              (parse-sse-line "data:   two leading spaces"))
            ;; Empty lines and whitespace
            (test-equal "empty string returns #f" #f (parse-sse-line ""))
            (test-equal "whitespace string returns #f" #f (parse-sse-line "   "))
            (test-equal "CRLF only returns #f" #f (parse-sse-line "\r\n"))
            (test-equal "LF only returns #f" #f (parse-sse-line "\n"))
            ;; Comments (lines beginning with ':')
            (test-equal "comment line returns #f" #f (parse-sse-line ": ping"))
            (test-equal "bare colon returns #f" #f (parse-sse-line ":"))
            (test-equal "comment with no space returns #f" #f (parse-sse-line ":keepalive"))
            (test-equal "comment with CRLF returns #f" #f (parse-sse-line ": comment\r"))
            ;; Stream completion [DONE]
            (test-equal "data: [DONE] returns 'done" 'done (parse-sse-line "data: [DONE]"))
            (test-equal
              "data: [DONE] with CRLF returns 'done"
              'done
              (parse-sse-line "data: [DONE]\r\n"))
            (test-equal
              "data:[DONE] without space returns 'done"
              'done
              (parse-sse-line "data:[DONE]"))
            (test-equal "bare [DONE] returns 'done" 'done (parse-sse-line "[DONE]"))
            ;; Other SSE event fields ignored
            (test-equal "event: field returns #f" #f (parse-sse-line "event: ping"))
            (test-equal "id: field returns #f" #f (parse-sse-line "id: 1234"))
            (test-equal "retry: field returns #f" #f (parse-sse-line "retry: 1000")))

;;;
;;; 4. SSE Events Reading (read-sse-events)
;;;
(test-group "read-sse-events"
            ;; Normal stream with comments, empty lines, and [DONE]
            (let* ((sse-input (string-append
                                ": ping keepalive\r\n"
                                "\r\n"
                                "data: {\"id\": \"1\", \"choices\": [{\"delta\": {\"content\": \"Hello\"}}]}\r\n"
                                "\r\n"
                                ": another comment\r\n"
                                "data: {\"id\": \"2\", \"choices\": [{\"delta\": {\"content\": \" badb!\"}}]}\r\n"
                                "\r\n"
                                "data: [DONE]\r\n"
                                "data: should-not-be-reached\r\n"))
                   (port (open-input-string sse-input))
                   (collected '())
                   (result (read-sse-events port (lambda (chunk)
                                                   (set! collected (cons chunk collected))))))
              (test-equal "read-sse-events returns 'done when encountering [DONE]" 'done result)
              (test-equal "two events were collected before [DONE]" 2 (length collected))
              (let* ((ordered (reverse collected))
                     (first-ev (car ordered))
                     (second-ev (cadr ordered)))
                ;; First event
                (test-assert "first event is parsed JSON alist" (pair? first-ev))
                (test-equal "first event id is 1" "1" (assoc-ref first-ev "id"))
                ;; Second event
                (test-assert "second event is parsed JSON alist" (pair? second-ev))
                (test-equal "second event id is 2" "2" (assoc-ref second-ev "id"))))

            ;; Stream ending at EOF without [DONE]
            (let* ((sse-input (string-append
                                "data: first-line\n"
                                "\n"
                                "data: second-line\n"))
                   (port (open-input-string sse-input))
                   (collected '())
                   (result (read-sse-events port (lambda (chunk)
                                                   (set! collected (cons chunk collected))))))
              (test-equal "read-sse-events returns 'eof on port exhaustion" 'eof result)
              (test-equal "plain text lines delivered as strings" '("first-line" "second-line") (reverse collected)))

            ;; Stream receiving JSON error payload raises exception
            (let* ((err-input "{\"error\":{\"message\":\"Rate limit exceeded\",\"code\":429}}\r\n")
                   (port (open-input-string err-input)))
              (test-assert "read-sse-events throws error on JSON error payload"
                           (catch #t
                             (lambda ()
                               (read-sse-events port (lambda _ #f))
                               #f)
                             (lambda (key . args)
                               #t)))))

;;;
;;; 5. Delta Extraction (extract-chat-delta)
;;;
(test-group "extract-chat-delta"
            ;; OpenAI format with content
            (let ((chunk (json-string->scm "{\"choices\": [{\"delta\": {\"content\": \"Hello\"}}]}")))
              (test-equal "OpenAI delta content extraction" "Hello" (extract-chat-delta chunk)))

            ;; OpenAI format from raw JSON string directly
            (let ((chunk-str "{\"choices\": [{\"delta\": {\"content\": \"From string\"}}]}"))
              (test-equal "OpenAI delta from json string" "From string" (extract-chat-delta chunk-str)))

            ;; OpenAI format with reasoning_content (e.g. DeepSeek / o1)
            (let ((chunk (json-string->scm "{\"choices\": [{\"delta\": {\"reasoning_content\": \"Thinking step\"}}]}")))
              (test-equal "OpenAI reasoning_content extraction" "Thinking step" (extract-chat-delta chunk)))

            ;; OpenAI initial chunk with role only (no content)
            (let ((chunk (json-string->scm "{\"choices\": [{\"delta\": {\"role\": \"assistant\"}}]}")))
              (test-equal "OpenAI role-only chunk yields #f" #f (extract-chat-delta chunk)))

            ;; OpenAI final chunk with finish_reason only
            (let ((chunk (json-string->scm "{\"choices\": [{\"delta\": {}, \"finish_reason\": \"stop\"}]}")))
              (test-equal "OpenAI finish chunk yields #f" #f (extract-chat-delta chunk)))

            ;; Anthropic format
            (let ((chunk (json-string->scm "{\"type\": \"content_block_delta\", \"delta\": {\"type\": \"text_delta\", \"text\": \"Claude text\"}}")))
              (test-equal "Anthropic delta text extraction" "Claude text" (extract-chat-delta chunk)))

            ;; Ollama format
            (let ((chunk (json-string->scm "{\"message\": {\"content\": \"Ollama token\"}}")))
              (test-equal "Ollama delta message content extraction" "Ollama token" (extract-chat-delta chunk)))

            ;; Plain string
            (test-equal "plain string delta returned as-is" "raw delta" (extract-chat-delta "raw delta")))

;;;
;;; 5b. Structured Delta Extraction (extract-chat-delta-item)
;;;
(test-group "extract-chat-delta-item"
            (let ((content-chunk (json-string->scm "{\"choices\": [{\"delta\": {\"content\": \"Hello world\"}}]}")))
              (test-equal "extract content type and text"
                          '(content . "Hello world") (extract-chat-delta-item content-chunk)))

            (let ((thought-chunk (json-string->scm "{\"choices\": [{\"delta\": {\"reasoning_content\": \"Analyzing code\"}}]}")))
              (test-equal "extract reasoning/thought type and text"
                          '(thought . "Analyzing code") (extract-chat-delta-item thought-chunk)))

            (let ((anthropic-thought (json-string->scm "{\"delta\": {\"thinking\": \"Pondering step\"}}")))
              (test-equal "extract Anthropic thinking delta"
                          '(thought . "Pondering step") (extract-chat-delta-item anthropic-thought))))

;;;
;;; 6. Content Extraction (extract-chat-content)
;;;
(test-group "extract-chat-content"
            ;; OpenAI non-streaming
            (let ((res (json-string->scm "{\"choices\": [{\"message\": {\"role\": \"assistant\", \"content\": \"Full OpenAI response\"}}]}")))
              (test-equal "OpenAI full response extraction" "Full OpenAI response" (extract-chat-content res)))

            ;; Anthropic non-streaming
            (let ((res (json-string->scm "{\"content\": [{\"type\": \"text\", \"text\": \"Full Claude response\"}]}")))
              (test-equal "Anthropic full response extraction" "Full Claude response" (extract-chat-content res)))

            ;; Ollama non-streaming
            (let ((res (json-string->scm "{\"message\": {\"role\": \"assistant\", \"content\": \"Full Ollama response\"}}")))
              (test-equal "Ollama full response extraction" "Full Ollama response" (extract-chat-content res))))

;;;
;;; 7. Non-Streaming model-complete with Mock HTTP
;;;
(begin
  (define
    (capture-request uri body headers streaming?)
    "Helper to bundle mock HTTP request parameters into an alist."
    (list (cons 'uri uri)
          (cons 'body body)
          (cons 'headers headers)
          (cons 'streaming? streaming?)))
  (define*
    (make-mock-poster code response-body #:optional (response-headers '()))
    (lambda*
      (uri #:key (body #f) (headers '()) (streaming? #f))
      (values (build-response #:code code #:headers response-headers) response-body))))

(test-group "model-complete"
            (let*
                ((client
                   (make-model-client #:endpoint
                                      "http://test-server/v1/chat/completions"
                                      #:api-key
                                      "test-secret-key"
                                      #:model
                                      "test-model"))
                 (captured-req #f)
                 (mock-poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! captured-req (capture-request uri body headers streaming?))
                     (values
                       (build-response #:code
                                       200
                                       #:headers
                                       '((content-type application/json (charset . "utf-8"))))
                       "{\"choices\": [{\"message\": {\"content\": \"Hello from mock!\"}}]}"))))
              (let
                  ((result (model-complete client "Hello" #:http-poster mock-poster)))
                (test-equal
                  "model-complete returns extracted string content"
                  "Hello from mock!"
                  result)
                (test-assert
                  "captured request uri matches client endpoint"
                  (string-contains (uri->string (assq-ref captured-req 'uri)) "test-server"))
                (test-assert "captured request streaming? is #f"
                             (not (assq-ref captured-req 'streaming?)))
                (let*
                    ((body-str (assq-ref captured-req 'body))
                     (body-json (json-string->scm body-str)))
                  (test-equal
                    "captured request body has correct model"
                    "test-model"
                    (assoc-ref body-json "model"))
                  (test-equal
                    "captured request body stream is false"
                    #f
                    (assoc-ref body-json "stream")))))
            ;; The client-level allow-missing-thinking flag flows into
            ;; the request body built by model-complete.
            (let*
                ((strict
                   (make-model-client #:endpoint
                                      "https://api.mistral.ai/v1"
                                      #:api-key
                                      "mstrl-test"
                                      #:model
                                      "mistral-large-latest"
                                      #:allow-missing-thinking?
                                      #f))
                 (lenient
                   (make-model-client #:endpoint
                                      "http://127.0.0.1:1234/v1"
                                      #:model
                                      "qwen3.6-35b-a3b"))
                 (seen '())
                 (poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! seen
                           (cons (assoc-ref (json-string->scm body) "allow_missing_thinking") seen))
                     (values
                       (build-response #:code
                                       200
                                       #:headers
                                       '((content-type application/json (charset . "utf-8"))))
                       "{\"choices\": [{\"message\": {\"content\": \"ok\"}}]}")))
                 (_strict-call (model-complete strict "hi" #:http-poster poster))
                 (_lenient-call (model-complete lenient "hi" #:http-poster poster)))
              (test-equal "strict client request omits allow_missing_thinking" '(#t #f) seen))
            (let*
                ((gem
                   (make-model-client #:endpoint
                                      "https://generativelanguage.googleapis.com/v1beta/openai/"
                                      #:api-key
                                      "g-key"
                                      #:model
                                      "models/gemini-4-hydrogen"))
                 (captured '())
                 (poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! captured (cons (json-string->scm body) captured))
                     (values
                       (build-response #:code 200 #:headers '((content-type application/json)))
                       (if streaming?
                         "data: {\"choices\":[{\"delta\":{\"content\":\"ok\"}}]}

data: [DONE]

"
                         "{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"))))
                 (msgs
                   (list
                     (list (cons "role" "assistant")
                           (cons "reasoning_content" "internal")
                           (cons "content" "hi"))
                     (list (cons "role" "user") (cons "content" "next")))))
              (model-complete gem msgs #:http-poster poster)
              (model-stream gem
                            msgs
                            (lambda _
                              #f)
                            #:http-poster
                            poster)
              (let
                  ((stream-body (car captured)) (complete-body (cadr captured)))
                (test-assert
                  "Gemini endpoint strips allow_missing_thinking on model-complete"
                  (not (assoc-ref complete-body "allow_missing_thinking")))
                (test-assert
                  "Gemini endpoint strips allow_missing_thinking on model-stream"
                  (not (assoc-ref stream-body "allow_missing_thinking")))
                (test-assert
                  "Gemini endpoint strips reasoning_content on wire"
                  (not
                    (assoc-ref
                      (vector-ref (assoc-ref complete-body "messages") 0)
                      "reasoning_content")))))
            ;; model-complete with raw? #t returns parsed JSON
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1" #:model "m"))
                 (mock-poster
                   (make-mock-poster 200
                                     "{\"id\": \"chat-123\", \"choices\": [{\"message\": {\"content\": \"ok\"}}]}"
                                     '((content-type application/json)))))
              (let
                  ((result (model-complete client "Hi" #:raw? #t #:http-poster mock-poster)))
                (test-assert "raw? returns alist" (pair? result))
                (test-equal "raw? contains id" "chat-123" (assoc-ref result "id"))))
            ;; HTTP error handling
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1"))
                 (mock-poster (make-mock-poster 401 "Unauthorized access")))
              (test-assert "HTTP 401 raises exception"
                           (catch #t
                             (lambda ()
                               (model-complete client "test" #:http-poster mock-poster)
                               #f)
                             (lambda _
                               #t))))
            ;; HTTP 402/429 retry logic
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1"))
                 (call-count 0)
                 (retry-poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! call-count (+ call-count 1))
                     (if (= call-count 1)
                       (values (build-response #:code 402 #:headers '())
                               "{\"error\":{\"message\":\"in_flight_budget_exhausted\"}}")
                       (values (build-response #:code 200 #:headers '())
                               "{\"choices\":[{\"message\":{\"content\":\"Retry succeeded!\"}}]}")))))
              (let
                  ((res
                     (model-complete client
                                     "test"
                                     #:http-poster
                                     retry-poster
                                     #:max-retries
                                     2
                                     #:retry-delay-sec
                                     0)))
                (test-equal
                  "model-complete retries on HTTP 402 and succeeds"
                  "Retry succeeded!"
                  res)
                (test-equal "retry took 2 attempts" 2 call-count)))
            ;; Clean error message extraction from structured JSON
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1"))
                 (err-poster
                   (make-mock-poster 400
                                     "{\"error\":{\"message\":\"Reasoning required on assistant turns\"}}")))
              (test-equal
                "model-complete extracts clean JSON error message"
                "Reasoning required on assistant turns"
                (catch #t
                  (lambda ()
                    (model-complete client "test" #:http-poster err-poster)
                    "no-error")
                  (lambda (key . args)
                    (let ((sub-args (and (pair? args) (caddr args))))
                      (and (list? sub-args) (caddr sub-args)))))))
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1"))
                 (err-bv (string->utf8 "{\"error\":\"request exceeds available context size\"}"))
                 (err-poster (make-mock-poster 400 err-bv)))
              (test-equal
                "model-complete extracts error from bytevector response"
                "request exceeds available context size"
                (catch #t
                  (lambda ()
                    (model-complete client "test" #:http-poster err-poster)
                    "no-error")
                  (lambda (key . args)
                    (let ((sub-args (and (pair? args) (caddr args))))
                      (and (list? sub-args) (caddr sub-args)))))))
            ;; Defensive reasoning_content injection in normalize-messages
            (let*
                ((raw-asst-msg
                   '((role . "assistant") (content . "")
                     (tool_calls . #(((id . "call_1") (type . "function"))))))
                 (normalized (vector-ref (normalize-messages (list raw-asst-msg)) 0)))
              (test-equal
                "normalize-messages injects fallback reasoning_content"
                "Thinking..."
                (assoc-ref normalized "reasoning_content"))))

;;;
;;; 8. Streaming model-stream with Mock HTTP
;;;
(test-group "model-stream"
            (let*
                ((client
                   (make-model-client #:endpoint
                                      "http://test-server/v1/chat/completions"
                                      #:api-key
                                      "test-stream-key"
                                      #:model
                                      "stream-model"))
                 (stream-data
                   (string-append
                     "data: {\"choices\": [{\"delta\": {\"role\": \"assistant\"}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {\"content\": \"The \"}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {\"content\": \"badb \"}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {\"content\": \"kernel!\"}}]}\n\n"
                     "data: [DONE]\n"))
                 (captured-req #f)
                 (mock-poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! captured-req (capture-request uri body headers streaming?))
                     (values
                       (build-response #:code 200 #:headers '((content-type text/event-stream)))
                       (open-input-string stream-data))))
                 (accumulated '())
                 (final-status
                   (model-stream client
                                 "Tell me about badb"
                                 (lambda (delta)
                                   (set! accumulated (cons delta accumulated)))
                                 #:http-poster
                                 mock-poster)))
              (test-equal "model-stream returns 'done" 'done final-status)
              (test-assert
                "streaming? flag was #t in HTTP call"
                (assq-ref captured-req 'streaming?))
              (test-equal "stream chunks delivered in order"
                          '("The " "badb " "kernel!")
                          (reverse accumulated))
              (test-equal
                "concatenated chunks form complete response text"
                "The badb kernel!"
                (string-concatenate (reverse accumulated))))
            ;; model-stream error handling
            (let*
                ((client (make-model-client #:endpoint "http://test-server/v1"))
                 (mock-poster (make-mock-poster 500 (open-input-string "Internal Server Error"))))
              (test-assert
                "HTTP 500 raises error in model-stream"
                (catch #t
                  (lambda ()
                    (model-stream client
                                  "test"
                                  (lambda (_)
                                    #f)
                                  #:http-poster
                                  mock-poster)
                    #f)
                  (lambda _
                    #t)))))

;;;
;;; 9. Model Listing & Auto-Detection
;;;
(begin
  (define (make-mock-getter code response-body)
          "Helper building a mock HTTP GET procedure returning (response body)."
          (lambda* (uri #:key (headers '()))
                   (values (build-response #:code code) response-body))))

(test-group "parse-models-response"
            ;; Realistic OpenAI-compatible /models payload
            (let* ((payload "{\"object\":\"list\",\"data\":[{\"id\":\"qwen3-1.7b\",\"object\":\"model\",\"created\":1748102400},{\"id\":\"llama-3.2-3b-instruct\",\"object\":\"model\",\"created\":1748102401},{\"id\":\"gpt-4o-mini\",\"object\":\"model\",\"created\":1748102402}]}")
                   (ids (parse-models-response payload)))
              (test-equal "realistic payload yields ordered model ids"
                          '("qwen3-1.7b" "llama-3.2-3b-instruct" "gpt-4o-mini") ids))

            ;; Already-parsed alist input
            (test-equal "accepts already-parsed alist"
                        '("m1" "m2")
                        (parse-models-response
                          (json-string->scm "{\"data\":[{\"id\":\"m1\"},{\"id\":\"m2\"}]}")))

            ;; Empty list
            (test-equal "empty data list yields '()" '() (parse-models-response "{\"object\":\"list\",\"data\":[]}"))

            ;; Malformed JSON error path
            (test-equal "malformed JSON yields '()" '() (parse-models-response "{\"data\":[{\"id\":\"broke"))

            ;; Missing or non-list data
            (test-equal "missing data key yields '()" '() (parse-models-response "{\"object\":\"list\"}"))
            (test-equal "non-alist payload yields '()" '() (parse-models-response 42)))

(test-group "choose-model"
            (let ((ids '("qwen3-1.7b" "llama-3.2-3b-instruct" "gpt-4o-mini")))
              (test-equal "current model kept when present"
                          "gpt-4o-mini" (choose-model "gpt-4o-mini" ids))
              (test-equal "generic 'default' picks first id"
                          "qwen3-1.7b" (choose-model "default" ids))
              (test-equal "#f current model picks first id"
                          "qwen3-1.7b" (choose-model #f ids))
              (test-equal "empty current model picks first id"
                          "qwen3-1.7b" (choose-model "" ids))
              (test-equal "absent current model picks first id"
                          "qwen3-1.7b" (choose-model "claude-4-opus" ids)))
            (test-equal "empty id list with generic model yields #f"
                        #f (choose-model "default" '()))
            (test-equal "empty id list with specific model yields #f"
                        #f (choose-model "gpt-4o" '())))

(test-group "list-models"
            ;; Success path, URI derivation, and auth header
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1/chat/completions"
                                              #:api-key "sk-list-key"))
                   (captured #f)
                   (getter (lambda* (uri #:key (headers '()))
                                    (set! captured (list uri headers))
                                    (values (build-response #:code 200)
                                            "{\"object\":\"list\",\"data\":[{\"id\":\"qwen3-1.7b\"},{\"id\":\"gpt-4o-mini\"}]}"))))
              (call-with-values
                (lambda () (list-models client #:http-getter getter))
                (lambda (ids err)
                  (test-equal "list-models returns model ids" '("qwen3-1.7b" "gpt-4o-mini") ids)
                  (test-equal "list-models returns no error on success" #f err)
                  (test-equal "models uri derived from chat-completions endpoint"
                              "http://127.0.0.1:1234/v1/models" (uri->string (car captured)))
                  (test-assert "authorization header is sent"
                               (assq-ref (cadr captured) 'authorization)))))

            ;; Base endpoint (no chat/completions suffix) and empty list
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (captured-uri #f)
                   (getter (lambda* (uri #:key (headers '()))
                                    (set! captured-uri uri)
                                    (values (build-response #:code 200) "{\"object\":\"list\",\"data\":[]}"))))
              (call-with-values
                (lambda () (list-models client #:http-getter getter))
                (lambda (ids err)
                  (test-equal "base endpoint also derives /v1/models"
                              "http://127.0.0.1:1234/v1/models" (uri->string captured-uri))
                  (test-equal "empty data list yields empty ids" '() ids)
                  (test-equal "empty data list yields no error" #f err))))

            ;; HTTP error path
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (make-mock-getter 404 "{\"error\":{\"message\":\"not found\"}}")))
              (call-with-values
                (lambda () (list-models client #:http-getter getter))
                (lambda (ids err)
                  (test-equal "HTTP error yields #f ids" #f ids)
                  (test-assert "HTTP error yields error string containing status"
                               (and (string? err) (string-contains err "404"))))))

            ;; Malformed JSON body
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (make-mock-getter 200 "<html>gateway error</html>")))
              (call-with-values
                (lambda () (list-models client #:http-getter getter))
                (lambda (ids err)
                  (test-equal "malformed body yields #f ids" #f ids)
                  (test-assert "malformed body yields error string" (string? err)))))

            ;; Connection failure
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (lambda* (uri #:key (headers '()))
                                    (throw 'system-error "connect-failed" '()))))
              (call-with-values
                (lambda () (list-models client #:http-getter getter))
                (lambda (ids err)
                  (test-equal "connection failure yields #f ids" #f ids)
                  (test-assert "connection failure yields error string" (string? err))))))

(test-group "model-available?"
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (make-mock-getter 200
                                             "{\"data\":[{\"id\":\"qwen3-1.7b\"},{\"id\":\"gpt-4o-mini\"}]}")))
              (test-assert "listed model is available"
                           (model-available? client "qwen3-1.7b" #:http-getter getter))
              (test-assert "unlisted model is not available"
                           (not (model-available? client "claude-4-opus" #:http-getter getter))))
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (make-mock-getter 500 "boom")))
              (test-assert "error response means model is not available"
                           (not (model-available? client "qwen3-1.7b" #:http-getter getter)))))

(test-group "auto-detect-model"
            (let ((body "{\"object\":\"list\",\"data\":[{\"id\":\"qwen3-1.7b\"},{\"id\":\"gpt-4o-mini\"},{\"id\":\"llama-3.2-3b-instruct\"}]}"))
              ;; Non-generic current model present in the list is kept unchanged
              (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"
                                                #:api-key "sk-key" #:model "gpt-4o-mini"))
                     (getter (make-mock-getter 200 body)))
                (call-with-values
                  (lambda () (auto-detect-model client #:http-getter getter))
                  (lambda (model err)
                    (test-equal "present non-generic current model is kept" "gpt-4o-mini" model)
                    (test-equal "kept model yields no error" #f err))))
              ;; Generic 'default' current model replaced with first available
              (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1" #:model "default"))
                     (getter (make-mock-getter 200 body)))
                (call-with-values
                  (lambda () (auto-detect-model client #:http-getter getter))
                  (lambda (model err)
                    (test-equal "generic current model replaced with first id" "qwen3-1.7b" model)
                    (test-equal "auto-picked model yields no error" #f err))))
              ;; Absent current model replaced with first available
              (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1" #:model "mistral-large"))
                     (getter (make-mock-getter 200 body)))
                (call-with-values
                  (lambda () (auto-detect-model client #:http-getter getter))
                  (lambda (model err)
                    (test-equal "absent current model replaced with first id" "qwen3-1.7b" model)
                    (test-equal "replaced model yields no error" #f err)))))
            ;; Connection failure yields #f model and error message
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (lambda* (uri #:key (headers '()))
                                    (throw 'system-error "connect-failed" '()))))
              (call-with-values
                (lambda () (auto-detect-model client #:http-getter getter))
                (lambda (model err)
                  (test-equal "connection failure yields #f model" #f model)
                  (test-assert "connection failure yields error string" (string? err)))))
            ;; Empty model list yields #f model with error message
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:1234/v1"))
                   (getter (make-mock-getter 200 "{\"object\":\"list\",\"data\":[]}")))
              (call-with-values
                (lambda () (auto-detect-model client #:http-getter getter))
                (lambda (model err)
                  (test-equal "empty model list yields #f model" #f model)
                  (test-assert "empty model list yields error string" (string? err))))))

;;;
;;; Request Timeout (curl transport bounding)
;;;
(test-group "model-request-timeout"
            (test-equal
              "default request deadline is 300 seconds"
              300
              (%request-timeout-seconds))
            (test-equal
              "default connect timeout is 30 seconds"
              30
              (%request-connect-timeout-seconds))
            (test-equal
              "curl timeout flags carry connect and total bounds"
              (list "--connect-timeout" "30" "--max-time" "300")
              (parameterize
                ((%request-connect-timeout-seconds 30) (%request-timeout-seconds 300))
                (curl-timeout-args)))
            (test-equal
              "disabled timeouts emit no curl flags"
              '()
              (parameterize
                ((%request-connect-timeout-seconds 0) (%request-timeout-seconds 0))
                (curl-timeout-args)))
            (test-equal "parameterize overrides the timeout"
                        42
                        (parameterize ((%request-timeout-seconds 42)) (%request-timeout-seconds)))
            (test-assert
              "timeout disabled means unbounded web-client transport"
              (parameterize ((%request-timeout-seconds 0))
                            (not (> (%request-timeout-seconds) 0))))
            ;; End-to-end: a request against a listening-but-silent socket hangs;
            ;; curl --max-time cuts it and model-complete surfaces an HTTP error
            ;; within the bound instead of freezing forever.
            (test-assert
              "hung endpoint surfaces as an error within the timeout"
              (let*
                  ((server (socket AF_INET SOCK_STREAM 0))
                   (_ (setsockopt server SOL_SOCKET SO_REUSEADDR 1))
                   (_2 (bind server AF_INET INADDR_LOOPBACK 0))
                   (_3 (listen server 1))
                   (port (sockaddr:port (getsockname server)))
                   (client
                     (make-model-client #:endpoint
                                        (format #f "http://127.0.0.1:~a/v1" port)
                                        #:model
                                        "m"))
                   (start (get-internal-run-time))
                   (outcome
                     (parameterize ((%request-timeout-seconds 2))
                                   (catch #t
                                     (lambda ()
                                       (model-complete client
                                                       '(((role . "user") (content . "hi")))
                                                       #:max-tokens
                                                       10
                                                       #:raw?
                                                       #t)
                                       'no-error)
                                     (lambda args
                                       args)))))
                (close-port server)
                (format (current-error-port) "hung outcome: ~s~%" outcome)
                (and (pair? outcome)
                     (< (- (get-internal-run-time) start) (* 10 internal-time-units-per-second))))))

;;;
;;; 9. Streamed Tool-Call Fragments
;;;
(test-group "streamed-tool-call-fragments"
            (let
                ((chunk
                   (json-string->scm
                     "{\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"call_1\", \"type\": \"function\", \"function\": {\"name\": \"read_file\", \"arguments\": \"{}\"}}]}}]}")))
              (test-equal
                "tool-call fragments extracted from chunk"
                1
                (length (extract-tool-call-deltas chunk)))
              (test-equal
                "chunks without tool_calls yield nothing"
                '()
                (extract-tool-call-deltas
                  (json-string->scm "{\"choices\": [{\"delta\": {\"content\": \"hi\"}}]}")))
              (test-equal "string chunks are parsed too"
                          1
                          (length
                            (extract-tool-call-deltas
                              "{\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0}]}}]}"))))
            (let*
                ((f1
                   (json-string->scm
                     "{\"index\": 0, \"id\": \"call_9\", \"function\": {\"name\": \"write_file\", \"arguments\": \"abc\"}}"))
                 (f2 (json-string->scm "{\"index\": 0, \"function\": {\"arguments\": \"def\"}}"))
                 (f3
                   (json-string->scm
                     "{\"index\": 1, \"id\": \"call_x\", \"function\": {\"name\": \"bash\", \"arguments\": \"{\\\"cmd\\\":\"}}"))
                 (f4 (json-string->scm "{\"index\": 1, \"function\": {\"arguments\": \"1}\"}}"))
                 (acc1 (merge-tool-call-fragment #f f1))
                 (acc2 (merge-tool-call-fragment acc1 f2))
                 (acc3 (merge-tool-call-fragment acc2 f3))
                 (acc4 (merge-tool-call-fragment acc3 f4)))
              (test-assert "first fragment creates the accumulator" (pair? acc1))
              (test-equal
                "argument pieces concatenate in arrival order"
                '("def" "abc")
                (caddr (cdr (assv 0 acc4))))
              (test-equal
                "second index accumulates independently"
                "bash"
                (cadr (cdr (assv 1 acc4))))
              (test-equal "missing index defaults to 0"
                          0
                          (caar
                            (merge-tool-call-fragment #f
                                                      (json-string->scm "{\"function\": {\"arguments\": \"x\"}}"))))
              (test-equal "missing id defaults to call_0"
                          "call_0"
                          (car
                            (cdr
                              (assv 0
                                    (merge-tool-call-fragment #f
                                                              (json-string->scm "{\"index\": 0, \"function\": {\"name\": \"t\"}}"))))))
              (let
                  ((final (finalize-tool-call-fragments acc4)))
                (test-equal "two calls finalized in index order" 2 (length final))
                (test-equal "id preserved" "call_9" (assoc-ref (car final) 'id))
                (test-equal "name preserved" "write_file" (assoc-ref (car final) 'name))
                (test-assert "arguments parsed to an alist"
                             (equal? (assoc-ref (cadr final) 'arguments) '(("cmd" . 1))))
                (test-equal
                  "empty accumulator finalizes to nothing"
                  '()
                  (finalize-tool-call-fragments #f)))))

;;;
;;; 10. model-stream with tools
;;;
(test-group "model-stream-tools"
            (let* ((client (make-model-client #:endpoint "http://t/v1/chat/completions" #:model "m"))
                   (sse
                     (string-append
                       "data: {\"choices\": [{\"delta\": {\"content\": \"Plan\"}}]}\n\n"
                       "data: {\"choices\": [{\"delta\": {\"tool_calls\": [{\"index\": 0, \"id\": \"c1\", \"function\": {\"name\": \"ping\", \"arguments\": \"{}\"}}]}}]}\n\n"
                       "data: [DONE]\n"))
                   (events '())
                   (captured-req #f)
                   (mock-poster
                     (lambda* (uri #:key body headers (streaming? #f))
                              (set! captured-req (capture-request uri body headers streaming?))
                              (values (build-response #:code 200) (open-input-string sse)))))
              (parameterize ((current-http-post mock-poster))
                            (let ((status (model-stream client
                                                        "go"
                                                        (lambda (payload type)
                                                          (set! events (cons (list type payload) events)))
                                                        #:tools
                                                        '(((type . "function")
                                                           (function . ((name . "ping")
                                                                        (description . "ping")
                                                                        (parameters . ((type . "object") (properties . ())))))))
                                                        #:tool-choice
                                                        "auto")))
                              (test-equal "stream completes" 'done status)
                              (test-assert "request carried the tools"
                                           (string-contains (assq-ref captured-req 'body) "ping"))
                              (test-assert "request carried tool_choice"
                                           (string-contains (assq-ref captured-req 'body) "tool_choice"))
                              (test-assert "request asked for streaming"
                                           (string-contains (assq-ref captured-req 'body) "\"stream\":true"))
                              (test-equal "content and fragment delivered" 2 (length events))
                              (test-equal "tool-call fragment typed correctly"
                                          'tool-call (car (car events)))
                              (test-assert "fragment carries the function name"
                                           (string-contains
                                             (object->string (cadr (car events))) "ping"))))))

(test-group "extract-usage"
            (let ((response (json-string->scm
                              "{\"choices\":[],\"usage\":{\"prompt_tokens\":12,\"completion_tokens\":34,\"total_tokens\":46}}")))
              (test-equal "extracts prompt and completion tokens"
                          12 (assoc-ref (extract-usage response) 'prompt))
              (test-equal "extracts completion tokens"
                          34 (assoc-ref (extract-usage response) 'completion)))

            (test-equal "missing usage block yields #f"
                        #f (extract-usage (json-string->scm "{\"choices\":[]}")))
            (test-equal "non-numeric usage fields yield #f"
                        #f (extract-usage (json-string->scm "{\"usage\":{\"prompt_tokens\":\"many\"}}")))
            (test-equal "empty usage object yields #f"
                        #f (extract-usage (json-string->scm "{\"usage\":{}}")))
            (test-equal "non-alist response yields #f" #f (extract-usage "not json"))
            (test-equal "raw string response yields #f" #f (extract-usage "plain text")))

(test-group "model-entry-context-limit"
            (let
                ((entry (json-string->scm "{\"id\":\"gpt-4\",\"max_context_length\":131072}")))
              (test-equal "max_context_length 131072 -> 131072"
                          131072
                          (model-entry-context-limit entry)))
            (let
                ((entry (json-string->scm "{\"id\":\"gpt-4\",\"context_window\":8192}")))
              (test-equal "only context_window -> that value"
                          8192
                          (model-entry-context-limit entry)))
            (let
                ((entry
                   (json-string->scm
                     "{\"id\":\"gpt-4\",\"max_model_context_length\":16384,\"context_length\":4096}")))
              (test-equal
                "priority order: max_model_context_length before context_length"
                16384
                (model-entry-context-limit entry)))
            (let
                ((entry (json-string->scm "{\"id\":\"gpt-4\"}")))
              (test-equal "no known keys -> #f" #f (model-entry-context-limit entry)))
            (let
                ((entry (json-string->scm "{\"id\":\"gpt-4\",\"max_context_length\":131072.5}")))
              (test-equal "float floors to exact int"
                          131072
                          (model-entry-context-limit entry)))
            (test-equal "non-pair entry -> #f"
                        #f
                        (model-entry-context-limit "not an alist"))
            (let
                ((entry
                   (json-string->scm
                     "{\"name\":\"models/gemini-4-hydrogen\",\"inputTokenLimit\":1048576,\"outputTokenLimit\":65536}")))
              (test-equal "Gemini inputTokenLimit -> 1048576"
                          1048576
                          (model-entry-context-limit entry)))
            (test-equal "null entry -> #f" #f (model-entry-context-limit '())))

(test-group "parse-models-context-limits"
            (let
                ((response
                   "{\"data\":[{\"id\":\"a\",\"max_context_length\":131072},{\"id\":\"b\"}]}"))
              (test-equal
                "two models (one with limit one without) -> alist with #f for missing"
                '(("a" . 131072) ("b" . #f))
                (parse-models-context-limits response)))
            (test-equal "malformed -> '()" '() (parse-models-context-limits "not json"))
            (test-equal "empty data -> '()"
                        '()
                        (parse-models-context-limits "{\"data\":[]}"))
            (test-equal
              "single Gemini model object -> single-entry alist"
              '(("models/gemini-4-hydrogen" . 1048576))
              (parse-models-context-limits
                "{\"name\":\"models/gemini-4-hydrogen\",\"inputTokenLimit\":1048576,\"outputTokenLimit\":65536}"))
            (test-equal
              "parsed alist equals raw string input"
              '(("a" . 131072))
              (parse-models-context-limits
                (json-string->scm "{\"data\":[{\"id\":\"a\",\"max_context_length\":131072}]}"))))

(test-group "fetch-model-context-limit"
            (let*
                ((canned-response
                   "{\"data\":[{\"id\":\"gpt-4\",\"max_context_length\":131072},{\"id\":\"gpt-3\",\"context_length\":4096}]}")
                 (fake-getter
                   (lambda* (uri #:key (headers '()))
                            (values (build-response #:code 200) canned-response)))
                 (client
                   (make-model-client #:endpoint
                                      "https://api.example.com"
                                      #:api-key
                                      "test-key"
                                      #:model
                                      "gpt-4"))
                 (throwing-getter (lambda* (uri #:key (headers '())) (error "network error")))
                 (malformed-getter
                   (lambda* (uri #:key (headers '()))
                            (values (build-response #:code 200) "not json"))))
              (test-equal
                "canned response returns matching limit for explicit model"
                131072
                (fetch-model-context-limit client #:model "gpt-4" #:http-getter fake-getter))
              (test-equal
                "canned response returns matching limit for client model"
                131072
                (fetch-model-context-limit client #:http-getter fake-getter))
              (test-equal "unknown model -> #f"
                          #f
                          (fetch-model-context-limit client #:model "unknown" #:http-getter fake-getter))
              (test-equal
                "getter that throws -> #f (no escape)"
                #f
                (fetch-model-context-limit client #:http-getter throwing-getter))
              (let*
                  ((gem-client
                     (make-model-client #:endpoint
                                        "https://generativelanguage.googleapis.com/v1beta/openai/"
                                        #:api-key
                                        "gem-key"
                                        #:model
                                        "models/gemini-4-hydrogen"))
                   (short-client
                     (make-model-client #:endpoint
                                        "https://generativelanguage.googleapis.com/v1beta/openai/"
                                        #:api-key
                                        "gem-key"
                                        #:model
                                        "gemini-4-hydrogen"))
                   (gem-getter
                     (lambda* (uri #:key (headers '()))
                              (let ((path (uri-path uri)))
                                (cond
                                  ((string=? path "/v1beta/openai/models")
                                    (values (build-response #:code 200)
                                            "{\"object\":\"list\",\"data\":[{\"id\":\"models/gemini-4-hydrogen\",\"object\":\"model\"}]}"))
                                  ((string=? path "/v1beta/models/gemini-4-hydrogen")
                                    (if
                                        (and
                                          (equal? (assoc-ref headers 'x-goog-api-key) "gem-key")
                                          (not (assoc-ref headers 'authorization)))
                                      (values (build-response #:code 200)
                                              "{\"name\":\"models/gemini-4-hydrogen\",\"inputTokenLimit\":1048576,\"outputTokenLimit\":65536}")
                                      (values (build-response #:code 401) "unauthorized")))
                                  (else (values (build-response #:code 404) "not found")))))))
                (test-equal
                  "Gemini bridge falls back to native v1beta model with x-goog-api-key"
                  1048576
                  (fetch-model-context-limit gem-client #:http-getter gem-getter))
                (test-equal
                  "Gemini bare model id matches models/-prefixed metadata"
                  1048576
                  (fetch-model-context-limit short-client #:http-getter gem-getter)))
              (test-equal "malformed response -> #f"
                          #f
                          (fetch-model-context-limit client #:http-getter malformed-getter))))

(test-group "context-limit-server-variants"
            ;; vLLM max_model_len & llama.cpp meta.n_ctx_train
            (test-equal "vLLM max_model_len -> 262144"
                        262144
                        (model-entry-context-limit
                          (json-string->scm "{\"id\":\"qwen3.6-35b-a3b\",\"max_model_len\":262144}")))
            (test-equal
              "llama.cpp meta.n_ctx_train -> 262144"
              262144
              (model-entry-context-limit
                (json-string->scm
                  "{\"id\":\"qwen3.6-35b-a3b\",\"meta\":{\"n_ctx_train\":262144}}")))
            (test-equal
              "max_completion_tokens is not treated as context window"
              #f
              (model-entry-context-limit
                (json-string->scm
                  "{\"id\":\"qwen3.6-35b-a3b\",\"max_completion_tokens\":16384}")))
            ;; LM Studio /api/v1/models with publisher-prefixed key and loaded_instances id
            (let*
                ((lms-client
                   (make-model-client #:endpoint
                                      "http://127.0.0.1:10100/inference/v1"
                                      #:model
                                      "qwen3.6-35b-a3b"))
                 (lms-getter
                   (lambda* (uri #:key (headers '()))
                            (let ((path (uri-path uri)))
                              (cond
                                ((string=? path "/inference/v1/models")
                                  (values (build-response #:code 200) "{\"data\":[{\"id\":\"qwen3.6-35b-a3b\"}]}"))
                                ((string=? path "/inference/api/v1/models")
                                  (values (build-response #:code 200)
                                          "{\"models\":[{\"key\":\"qwen/qwen3.6-35b-a3b\",\"max_context_length\":262144,\"loaded_instances\":[{\"id\":\"qwen3.6-35b-a3b\",\"config\":{\"context_length\":262144}}]}]}"))
                                (else (values (build-response #:code 404) "not found")))))))
              (test-equal
                "LM Studio /inference/api/v1/models resolves 262144 for qwen3.6-35b-a3b"
                262144
                (fetch-model-context-limit lms-client #:http-getter lms-getter)))
            ;; llama.cpp /props fallback
            (let*
                ((llama-client
                   (make-model-client #:endpoint
                                      "http://127.0.0.1:8080/v1"
                                      #:model
                                      "qwen3.6-35b-a3b"))
                 (llama-getter
                   (lambda* (uri #:key (headers '()))
                            (let ((path (uri-path uri)))
                              (cond
                                ((string=? path "/props")
                                  (values (build-response #:code 200)
                                          "{\"default_generation_settings\":{\"n_ctx\":262144}}"))
                                (else (values (build-response #:code 404) "not found")))))))
              (test-equal
                "llama.cpp /props default_generation_settings.n_ctx -> 262144"
                262144
                (fetch-model-context-limit llama-client #:http-getter llama-getter))))

(test-group "cache-control-markers"
            ;; client flag
            (test-assert
              "cache markers default to #f on new clients"
              (not (model-client-cache-markers? (make-model-client))))
            (test-assert
              "cache markers can be enabled per client"
              (model-client-cache-markers? (make-model-client #:cache-markers? #t)))
            (test-assert
              "positional constructor leaves markers off"
              (not (model-client-cache-markers? (make-model-client "http://x:1/v1" "k" "m"))))
            ;; marker value
            (test-equal "ephemeral cache_control value"
                        (list (cons "type" "ephemeral"))
                        (ephemeral-cache-control))
            ;; apply-cache-breakpoints
            (let
                ((msgs
                   (vector
                     (list (cons "role" "system") (cons "content" "You are badb."))
                     (list (cons "role" "user") (cons "content" "hello")))))
              (let ((marked (apply-cache-breakpoints msgs)))
                (test-assert "shapes are preserved on vectors" (vector? marked))
                (let*
                    ((sys (vector-ref marked 0)) (content (assoc-ref sys "content")))
                  (test-assert "system content wrapped into blocks" (vector? content))
                  (let ((block (vector-ref content 0)))
                    (test-equal "block text preserved" "You are badb." (assoc-ref block "text"))
                    (test-equal "block cache_control is ephemeral"
                                "ephemeral"
                                (assoc-ref (assoc-ref block "cache_control") "type"))))
                (let ((user (vector-ref marked 1)))
                  (test-assert "non-system message untouched"
                               (string? (assoc-ref user "content")))))
              ;; strip round trip
              (let
                  ((stripped (strip-cache-markers (apply-cache-breakpoints msgs))))
                (test-equal
                  "strip-cache-markers collapses blocks back to text"
                  "You are badb."
                  (assoc-ref (vector-ref stripped 0) "content"))
                (test-assert "strip keeps user content a string"
                             (string? (assoc-ref (vector-ref stripped 1) "content"))))
              ;; no system prefix: no-op
              (let
                  ((user-only (vector (list (cons "role" "user") (cons "content" "hi")))))
                (test-equal
                  "messages without system prefix pass through unchanged"
                  "hi"
                  (assoc-ref (vector-ref (apply-cache-breakpoints user-only) 0) "content"))))
            ;; list input: default breakpoint at end of system run
            (let
                ((marked
                   (apply-cache-breakpoints
                     (list
                       (list (cons "role" "system") (cons "content" "S1"))
                       (list (cons "role" "system") (cons "content" "S2"))
                       (list (cons "role" "user") (cons "content" "u"))))))
              (test-assert "list input accepted" (list? marked))
              (test-assert
                "default breakpoint lands on last system message of the run"
                (vector? (assoc-ref (cadr marked) "content")))
              (test-assert "first system message stays plain"
                           (string? (assoc-ref (car marked) "content"))))
            ;; explicit prefix breakpoint between static and dynamic system halves
            (let
                ((marked
                   (apply-cache-breakpoints
                     (list
                       (list (cons "role" "system") (cons "content" "S1"))
                       (list (cons "role" "system") (cons "content" "volatile tail"))
                       (list (cons "role" "user") (cons "content" "u")))
                     1)))
              (test-assert
                "explicit prefix-count marks the static half"
                (vector? (assoc-ref (car marked) "content")))
              (test-assert
                "explicit prefix-count leaves the dynamic half plain"
                (string? (assoc-ref (cadr marked) "content"))))
            ;; wire format via format-chat-request
            (let*
                ((json-str
                   (format-chat-request
                     (list
                       (list (cons "role" "system") (cons "content" "SYS"))
                       (list (cons "role" "user") (cons "content" "hi")))
                     #:model
                     "m"
                     #:cache-markers?
                     #t))
                 (parsed (json-string->scm json-str))
                 (messages (assoc-ref parsed "messages"))
                 (sys (vector-ref messages 0))
                 (blocks (assoc-ref sys "content"))
                 (b0 (vector-ref blocks 0)))
              (test-assert "wire system content is a block array" (vector? blocks))
              (test-equal "wire block text" "SYS" (assoc-ref b0 "text"))
              (test-equal "wire cache_control type"
                          "ephemeral"
                          (assoc-ref (assoc-ref b0 "cache_control") "type")))
            (let*
                ((json-str
                   (format-chat-request
                     (list (list (cons "role" "system") (cons "content" "SYS")))
                     #:model
                     "m"))
                 (parsed (json-string->scm json-str)))
              (test-assert
                "markers are opt-in: default payload keeps plain string content"
                (string? (assoc-ref (vector-ref (assoc-ref parsed "messages") 0) "content"))))
            ;; client flag flows through model-complete onto the wire
            (let*
                ((client
                   (make-model-client #:endpoint
                                      "http://test-server/v1"
                                      #:api-key
                                      "k"
                                      #:model
                                      "test-model"
                                      #:cache-markers?
                                      #t
                                      #:allow-missing-thinking?
                                      #f))
                 (captured-req #f)
                 (mock-poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (set! captured-req (capture-request uri body headers streaming?))
                     (values
                       (build-response #:code
                                       200
                                       #:headers
                                       '((content-type application/json (charset . "utf-8"))))
                       "{\"choices\": [{\"message\": {\"content\": \"ok\"}}]}"))))
              (model-complete client
                              (list
                                (list (cons "role" "system") (cons "content" "SYS"))
                                (list (cons "role" "user") (cons "content" "hello")))
                              #:http-poster
                              mock-poster)
              (let*
                  ((body-json (json-string->scm (assq-ref captured-req 'body)))
                   (messages (assoc-ref body-json "messages"))
                   (sys (vector-ref messages 0))
                   (blocks (assoc-ref sys "content"))
                   (b0 (and (vector? blocks) (vector-ref blocks 0))))
                (test-assert
                  "model-complete emits cache-marked system blocks"
                  (and b0 (assoc-ref b0 "cache_control")))
                (test-assert
                  "strict client profile sends no allow_missing_thinking field"
                  (not (assoc-ref body-json "allow_missing_thinking"))))))

(test-group "provider-profiles"
            ;; endpoints
            (test-equal "ollama default endpoint"
                        "http://localhost:11434/v1"
                        (ollama-endpoint))
            (test-equal "vllm default endpoint" "http://localhost:8000/v1" (vllm-endpoint))
            (test-equal
              "gemini endpoint points at the OpenAI-compat bridge"
              "https://generativelanguage.googleapis.com/v1beta/openai"
              (gemini-endpoint))
            (test-equal "mistral endpoint" "https://api.mistral.ai/v1" (mistral-endpoint))
            (test-equal "anthropic endpoint"
                        "https://api.anthropic.com/v1"
                        (anthropic-endpoint))
            ;; env overrides
            (let ((old (getenv "OLLAMA_HOST")))
              (dynamic-wind
                (lambda _
                  (setenv "OLLAMA_HOST" "myhost:11434"))
                (lambda _
                  (test-equal
                    "OLLAMA_HOST without scheme is normalized to an http base URL"
                    "http://myhost:11434/v1"
                    (ollama-endpoint)))
                (lambda _
                  (if old
                    (setenv "OLLAMA_HOST" old)
                    (unsetenv "OLLAMA_HOST")))))
            ;; client presets
            (let
                ((ollama (make-ollama-client #:model "qwen3:8b")))
              (test-equal
                "ollama preset keeps endpoint default"
                "http://localhost:11434/v1"
                (model-client-endpoint ollama))
              (test-equal "ollama preset model override"
                          "qwen3:8b"
                          (model-client-model ollama))
              (test-assert
                "ollama preset allows missing thinking"
                (model-client-allow-missing-thinking? ollama))
              (test-assert "ollama preset has no cache markers"
                           (not (model-client-cache-markers? ollama))))
            (let
                ((vllm (make-vllm-client #:endpoint "http://gpu-box:8000/v1" #:api-key "EMPTY")))
              (test-equal "vllm preset endpoint override"
                          "http://gpu-box:8000/v1"
                          (model-client-endpoint vllm))
              (test-assert "vllm preset is strict"
                           (not (model-client-allow-missing-thinking? vllm)))
              (test-assert "vllm preset has no cache markers"
                           (not (model-client-cache-markers? vllm))))
            (let
                ((gemini (make-gemini-client #:api-key "g-key")))
              (test-equal "gemini preset model default"
                          "gemini-2.0-flash"
                          (model-client-model gemini))
              (test-equal "gemini preset api key" "g-key" (model-client-api-key gemini))
              (test-assert "gemini preset is strict"
                           (not (model-client-allow-missing-thinking? gemini))))
            (let
                ((mistral (make-mistral-client #:api-key "m-key" #:model "codestral-latest")))
              (test-equal "mistral preset model"
                          "codestral-latest"
                          (model-client-model mistral))
              (test-assert "mistral preset is strict"
                           (not (model-client-allow-missing-thinking? mistral))))
            (let
                ((anthropic (make-anthropic-client #:api-key "a-key" #:model "claude-x")))
              (test-equal "anthropic preset model" "claude-x" (model-client-model anthropic))
              (test-assert
                "anthropic preset enables cache markers"
                (model-client-cache-markers? anthropic))
              (test-assert "anthropic preset is strict"
                           (not (model-client-allow-missing-thinking? anthropic))))
            ;; dispatcher
            (test-equal
              "make-provider-client dispatches ollama to the preset endpoint"
              "http://localhost:11434/v1"
              (model-client-endpoint (make-provider-client 'ollama)))
            (test-equal
              "make-provider-client accepts keyword overrides"
              "gpt-proxy"
              (model-client-model (make-provider-client 'vllm #:model "gpt-proxy")))
            (test-assert
              "make-provider-client gemini defaults model"
              (string? (model-client-model (make-provider-client 'gemini #:api-key "x"))))
            (test-equal
              "known-provider-profiles lists every profile"
              '(ollama vllm gemini mistral anthropic)
              known-provider-profiles)
            (test-assert
              "make-provider-client rejects unknown profiles"
              (catch #t
                (lambda ()
                  (make-provider-client 'unknown-provider)
                  #f)
                (lambda _
                  #t))))

(test-group "format-chat-request-tool-dedup"
            ;; Strict endpoints (Gemini) reject duplicate function declarations with 400.
            ;; format-chat-request deduplicates by function name, keeping the first entry.
            (let*
                ((t1
                   '((type . "function")
                     (function . ((name . "find_symbol") (description . "First")))))
                 (t2
                   '(("type" . "function")
                     ("function" . (("name" . "find_symbol") ("description" . "Duplicate")))))
                 (t3 '((name . "read_file") (description . "Flat unique")))
                 (parsed
                   (json-string->scm (format-chat-request "x" #:model "m" #:tools (list t1 t2 t3))))
                 (tools-v (assoc-ref parsed "tools")))
              (test-equal "duplicate tool declaration dropped" 2 (vector-length tools-v))
              (test-equal "first declaration preserved"
                          "First"
                          (assoc-ref (assoc-ref (vector-ref tools-v 0) "function") "description"))
              (test-equal "second unique tool preserved"
                          "read_file"
                          (assoc-ref (assoc-ref (vector-ref tools-v 1) "function") "name"))))

(test-group
  "strict-tool-field-allowlist-and-indexless-stream"
  ;; Regression for Gemini 400 Unknown name "category" at tools[N].function
  ;; and concatenated parallel tool-call arguments when SSE omits "index".
  (let*
      ((wrapped-cat
         '((type . "function") (extra_top . "drop-me")
           (function .
            ((name . "spec_lock") (description . "Lock spec")
             (parameters . ((type . "object") (properties . ())))
             (category . "spec-gate")
             (_badb_defer . #t)))))
       (flat-cat
         '((name . "geis_index")
           (description . "List geasa")
           (category . "spec-gate")
           (_badb_source . "registry")))
       (parsed
         (json-string->scm
           (format-chat-request "x" #:model "m" #:tools (list wrapped-cat flat-cat))))
       (tools-v (assoc-ref parsed "tools"))
       (t0 (vector-ref tools-v 0))
       (t1 (vector-ref tools-v 1)))
    (test-assert "top-level extra key stripped" (not (assoc-ref t0 "extra_top")))
    (test-assert
      "function category stripped from wrapped tool"
      (not (assoc-ref (assoc-ref t0 "function") "category")))
    (test-assert
      "function category stripped from flat tool"
      (not (assoc-ref (assoc-ref t1 "function") "category")))
    (test-equal "wrapped tool preserves name"
                "spec_lock"
                (assoc-ref (assoc-ref t0 "function") "name")))
  (let*
      ((g1
         (json-string->scm
           "{\"id\":\"call_a\",\"type\":\"function\",\"function\":{\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"a.md\\\"}\"}}"))
       (g2
         (json-string->scm
           "{\"id\":\"call_b\",\"type\":\"function\",\"function\":{\"name\":\"tool_search\",\"arguments\":\"{\\\"query\\\":\\\"file_search\\\"}\"}}"))
       (acc (merge-tool-call-fragment (merge-tool-call-fragment #f g1) g2))
       (final (finalize-tool-call-fragments acc)))
    (test-equal "indexless parallel fragments produce two calls" 2 (length final))
    (test-equal "first call keeps read_file"
                "read_file"
                (assoc-ref (car final) 'name))
    (test-equal "first call parses own arguments"
                '(("path" . "a.md"))
                (assoc-ref (car final) 'arguments))
    (test-equal "second call keeps tool_search"
                "tool_search"
                (assoc-ref (cadr final) 'name))
    (test-equal "second call parses own arguments"
                '(("query" . "file_search"))
                (assoc-ref (cadr final) 'arguments))))

(test-group
  "tool-call-extra-content-preservation"
  ;; Gemini requires extra_content.google.thought_signature echoed back on
  ;; assistant tool_calls turns in both streamed and non-streamed paths.
  (let*
      ((raw-tc
         "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"read_a\",\"arguments\":\"{}\"},\"extra_content\":{\"google\":{\"thought_signature\":\"sig123\"}}}]}}]}")
       (parsed (extract-chat-tool-calls raw-tc))
       (ec (assoc-ref (car parsed) 'extra_content)))
    (test-assert "non-streaming tool call keeps extra_content" (pair? ec))
    (test-equal
      "non-streaming thought_signature preserved"
      "sig123"
      (assoc-ref (assoc-ref ec "google") "thought_signature")))
  (let*
      ((frag
         (json-string->scm
           "{\"id\":\"c2\",\"type\":\"function\",\"function\":{\"name\":\"read_a\",\"arguments\":\"{}\"},\"extra_content\":{\"google\":{\"thought_signature\":\"sig456\"}}}"))
       (final (finalize-tool-call-fragments (merge-tool-call-fragment #f frag)))
       (ec (assoc-ref (car final) 'extra_content)))
    (test-assert "streaming tool call keeps extra_content" (pair? ec))
    (test-equal
      "streaming thought_signature preserved"
      "sig456"
      (assoc-ref (assoc-ref ec "google") "thought_signature"))))

(test-group
  "conversation-validation-and-429-recovery"
  (call-with-values
    (lambda ()
      (validate-conversation-messages '(((role . "user") (content . "hi")))))
    (lambda (ok? reason)
      (test-assert "user-ending conversation is valid" ok?)
      (test-equal "valid conversation has no reason" #f reason)))
  (call-with-values
    (lambda ()
      (validate-conversation-messages
        '(((role . "user") (content . "hi")) ((role . "assistant") (content . "hello")))))
    (lambda (ok? reason)
      (test-assert "conversation ending with assistant turn is invalid" (not ok?))
      (test-assert
        "reason mentions assistant/model turn"
        (string-contains reason "assistant/model"))))
  (call-with-values
    (lambda ()
      (validate-conversation-messages
        '(((role . "user") (content . "hi"))
          ((role . "tool") (tool_call_id . "c1") (name . "x") (content . "orphan")))))
    (lambda (ok? _reason)
      (test-assert "orphaned tool message is invalid" (not ok?))))
  (let
      ((repaired
         (repair-conversation-messages
           '(((role . "user") (content . "hi"))
             ((role . "tool") (tool_call_id . "orphan") (name . "x") (content . "bad"))
             ((role . "assistant") (content . "")
              (tool_calls .
               #(((id . "c1") (type . "function")
                  (function . ((name . "read_file") (arguments . "{}")))))))))))
    (test-equal
      "repaired conversation has user + assistant + synthetic tool"
      3
      (length repaired))
    (test-equal "last message after repair is tool"
                "tool"
                (assoc-ref (car (reverse repaired)) 'role)))
  (let
      ((gem-429
         (scm->json-string
           #((("error" .
               (("code" . 429)
                ("message" . "Quota exceeded. Please retry in 19.073524811s.")
                ("status" . "RESOURCE_EXHAUSTED")
                ("details" .
                 #((("@type" . "type.googleapis.com/google.rpc.RetryInfo") ("retryDelay" . "19s")))))))))))
    (test-equal "extracts RetryInfo retryDelay"
                19
                (parse-retry-delay-seconds '() gem-429))
    (call-with-values
      (lambda ()
        (classify-http-error 429 '() gem-429))
      (lambda (retryable? kind delay _msg)
        (test-assert "Gemini 429 with RetryInfo is retryable" retryable?)
        (test-equal "classified as transient-rate-limit" 'transient-rate-limit kind)
        (test-equal "delay is 19s" 19 delay))))
  (call-with-values
    (lambda ()
      (classify-http-error 429
                           '((retry-after . "7"))
                           (scm->json-string '(("error" . (("message" . "rate limit")))))))
    (lambda (retryable? kind delay _msg)
      (test-assert "Retry-After header parsed" retryable?)
      (test-equal "Retry-After 7s" 7 delay)))
  (call-with-values
    (lambda ()
      (classify-http-error 429
                           '()
                           (scm->json-string
                             '(("error" . (("message" . "insufficient_quota: prepaid credit balance is 0")))))))
    (lambda (retryable? kind _delay _msg)
      (test-assert "billing exhaustion is NOT retryable" (not retryable?))
      (test-equal "classified as billing-exhausted" 'billing-exhausted kind)))
  (let*
      ((client (make-model-client #:endpoint "http://test-server/v1" #:model "m"))
       (calls 0)
       (slept '())
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! calls (+ calls 1))
                  (if (= calls 1)
                    (values (build-response #:code 429)
                            (open-input-string
                              (scm->json-string '(("error" . (("message" . "Please retry in 2s.")))))))
                    (values (build-response #:code 200)
                            (open-input-string
                              (string-append "data: "
                                             (scm->json-string '((choices . #(((delta . ((content . "ok"))))))))
                                             "

data: [DONE]
"))))))
       (chunks '()))
    (parameterize
      ((current-http-retry-sleeper
         (lambda (s)
           (set! slept (cons s slept)))))
      (model-stream client
                    "hi"
                    (lambda (d . _)
                      (set! chunks (cons d chunks)))
                    #:http-poster
                    poster
                    #:max-retries
                    2
                    #:retry-delay-sec
                    1))
    (test-equal "model-stream retried once on 429" 2 calls)
    (test-equal "slept respecting provider 2s delay" 1 (length slept))
    (test-assert "provider delay >= 2s respected" (>= (car slept) 2))
    (test-equal "streamed content delivered after retry" '("ok") chunks)))

(test-group "endpoint-uri-validation"
            (test-assert "valid http endpoint URI accepted"
                         (valid-endpoint-uri? "http://127.0.0.1:1234/v1"))
            (test-assert "valid https endpoint URI accepted"
                         (valid-endpoint-uri? "https://api.openai.com/v1"))
            (test-assert
              "bare preset name rejected as endpoint URI"
              (not (valid-endpoint-uri? "lmstudio")))
            (test-assert
              "empty string rejected as endpoint URI"
              (not (valid-endpoint-uri? "")))
            (test-assert "#f rejected as endpoint URI" (not (valid-endpoint-uri? #f)))
            (test-assert
              "list-models returns descriptive error on non-URI endpoint instead of struct-vtable"
              (let
                  ((bad-client (make-model-client #:endpoint "lmstudio" #:model "test")))
                (call-with-values
                  (lambda ()
                    (list-models bad-client))
                  (lambda (ids err)
                    (and (not ids) (string? err) (string-contains err "Invalid model endpoint URI"))))))
            (test-assert
              "model-complete raises descriptive error on non-URI endpoint instead of struct-vtable"
              (let
                  ((bad-client (make-model-client #:endpoint "lmstudio" #:model "test")))
                (catch #t
                  (lambda ()
                    (model-complete bad-client '(((role . "user") (content . "hi"))))
                    #f)
                  (lambda (key . args)
                    (eq? key 'misc-error))))))

(test-group
  "streaming-tool-call-delta-and-http-error"
  ;; 1. O(N) chunked accumulation + finalization of many tool-call fragments
  (let*
      ((chunks
         (append
           (list
             `((index . 0) (id . "call_big")
               (function .
                         ((name . "write_file") (arguments . ,(string-append "{\"" "data" "\":\""))))))
           (map
             (lambda (_)
               '((index . 0) (function . ((arguments . "a")))))
             (iota 100))
           (list `((index . 0) (function . ((arguments . ,(string-append "\"" "}"))))))))
       (acc
         (let loop
           ((rest chunks) (a #f))
           (if (null? rest)
             a
             (loop (cdr rest) (merge-tool-call-fragment a (car rest))))))
       (calls (finalize-tool-call-fragments acc)))
    (test-equal "one finalized tool call" 1 (length calls))
    (test-equal "tool call id preserved" "call_big" (assoc-ref (car calls) 'id))
    (test-equal "tool call name preserved"
                "write_file"
                (assoc-ref (car calls) 'name))
    (test-equal
      "tool call arguments parsed accurately"
      (make-string 100 #\a)
      (assoc-ref (assoc-ref (car calls) 'arguments) "data")))
  ;; 2. Streaming HTTP 4xx/5xx surfaces error instead of empty turn
  (let
      ((client
         (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
       (err-poster
         (lambda* (uri #:key body headers streaming?)
                  (values (build-response #:code 401)
                          (open-input-string "{\"error\":{\"message\":\"invalid api key\"}}")))))
    (test-error "model-stream raises on HTTP 401"
                #t
                (model-stream client
                              '(((role . "user") (content . "hi")))
                              (lambda (_ __)
                                #t)
                              #:http-poster
                              err-poster
                              #:max-retries
                              0))))

(test-group "structured-payloads"
            (let
                ((blocks
                   (json-string->scm
                     "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"THINK\"},{\"type\":\"text\",\"text\":\"ANSWER\"}]}}]}"))
                 (trace
                   (json-string->scm "[{\"closed\":true,\"thinking\":[{\"text\":\"TRACE\"}]}]")))
              (test-assert
                "structured-payload? matches decoded arrays"
                (structured-payload? trace))
              (test-assert
                "structured-payload? rejects plain strings"
                (not (structured-payload? "plain")))
              (call-with-values
                (lambda ()
                  (decode-structured-payload trace))
                (lambda (text think)
                  (test-equal "GLM-style trace decodes to reasoning" "TRACE" think)
                  (test-equal "GLM-style trace yields no content" "" text)))
              (test-equal
                "extract-chat-content decodes block-array content"
                "ANSWER"
                (extract-chat-content blocks))
              (test-equal
                "clean-json-string refuses structured values"
                #f
                (clean-json-string trace))
              (test-equal "extract-finish-reason reads length"
                          "length"
                          (extract-finish-reason
                            (json-string->scm "{\"choices\":[{\"finish_reason\":\"length\"}]}")))
              (test-equal
                "extract-finish-reason returns #f when absent"
                #f
                (extract-finish-reason
                  (json-string->scm "{\"choices\":[{\"delta\":{\"content\":\"x\"}}]}")))))

(test-group "model-stream-structured"
            (let*
                ((client
                   (make-model-client #:endpoint
                                      "http://test-server/v1/chat/completions"
                                      #:api-key
                                      "test-stream-key"
                                      #:model
                                      "stream-model"))
                 (stream-data
                   (string-append
                     "data: {\"choices\": [{\"delta\": {\"content\": \"Hello \"}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {\"content\": [{\"type\": \"text\", \"text\": \"world\"}]}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {\"reasoning_content\": [{\"closed\": true, \"thinking\": [{\"text\": \"THINK\"}]}]}}]}\n\n"
                     "data: {\"choices\": [{\"delta\": {}, \"finish_reason\": \"length\"}]}\n\n"
                     "data: [DONE]\n"))
                 (mock-poster
                   (lambda*
                     (uri #:key (body #f) (headers '()) (streaming? #f))
                     (values
                       (build-response #:code 200 #:headers '((content-type text/event-stream)))
                       (open-input-string stream-data))))
                 (events '())
                 (final-status
                   (model-stream client
                                 "test"
                                 (lambda (payload . type-args)
                                   (set! events
                                         (cons
                                           (cons payload
                                                 (if (pair? type-args)
                                                   (car type-args)
                                                   'content))
                                           events)))
                                 #:http-poster
                                 mock-poster)))
              (test-equal "structured stream returns 'done" 'done final-status)
              (test-equal
                "structured deltas decode and finish_reason surfaces"
                '(("Hello " . content) ("world" . content)
                  ("THINK" . thought)
                  ("length" . finish))
                (reverse events))))

(test-group "json-control-char-escaping"
            (let*
                ((raw-esc (string #\esc #\[ #\3 #\2 #\m #\nul #\bel #\newline #\tab))
                 (payload
                   (format-chat-request
                     (list
                       (list (cons 'role "tool")
                             (cons 'tool_call_id "tc_1")
                             (cons 'name "bash")
                             (cons 'content raw-esc)))
                     #:model
                     "m")))
              (test-assert
                "no raw ASCII control chars remain in JSON payload"
                (not
                  (string-any
                    (lambda (ch)
                      (< (char->integer ch) 32))
                    payload)))
              (test-assert "escaped ESC sequence uses \\u001b"
                           (string-contains payload "\\u001b"))
              (test-assert "escaped NUL sequence uses \\u0000"
                           (string-contains payload "\\u0000"))
              (let*
                  ((decoded (json-string->scm payload))
                   (msgs (assoc-ref decoded "messages"))
                   (msg0 (vector-ref msgs 0)))
                (test-equal
                  "decoded content round-trips control chars"
                  raw-esc
                  (assoc-ref msg0 "content")))))

(test-group "reasoning-effort-budget"
            (let*
                ((default-json
                   (parameterize ((current-reasoning-effort #f))
                                 (format-chat-request "hi" #:model "m")))
                 (default-parsed (json-string->scm default-json))
                 (explicit-json (format-chat-request "hi" #:model "m" #:reasoning-effort "low"))
                 (explicit-parsed (json-string->scm explicit-json))
                 (param-json
                   (parameterize
                     ((current-reasoning-effort 'medium))
                     (format-chat-request "hi" #:model "m")))
                 (param-parsed (json-string->scm param-json)))
              (test-assert
                "reasoning_effort omitted when unset"
                (not (assoc-ref default-parsed "reasoning_effort")))
              (test-equal
                "explicit reasoning_effort string serialized"
                "low"
                (assoc-ref explicit-parsed "reasoning_effort"))
              (test-equal
                "parameterized symbol reasoning_effort serialized"
                "medium"
                (assoc-ref param-parsed "reasoning_effort"))))

(test-group "empty-http-error-body"
            (call-with-values
              (lambda ()
                (classify-http-error 502 '() (read-char (open-input-string ""))))
              (lambda (retryable? kind delay msg)
                (test-assert "empty EOF body on 502 is not retryable" (not retryable?))
                (test-equal "classified as http-error" 'http-error kind)
                (test-equal "no delay" #f delay)
                (test-equal "fallback error message" "HTTP 502 error" msg)))
            (call-with-values
              (lambda ()
                (classify-http-error 503 '() #f))
              (lambda (retryable? kind _delay msg)
                (test-assert "empty #f body on 503 is retryable" retryable?)
                (test-equal "classified as server-unavailable" 'server-unavailable kind)
                (test-equal "fallback 503 message" "HTTP 503 error" msg)))
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                 (calls 0)
                 (poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! calls (+ calls 1))
                            (if (= calls 1)
                              (values (build-response #:code 429) (open-input-string ""))
                              (values (build-response #:code 200)
                                      (open-input-string
                                        (string-append "data: "
                                                       (scm->json-string '((choices . #(((delta . ((content . "ok"))))))))
                                                       "\n\ndata: [DONE]\n"))))))
                 (chunks '()))
              (parameterize
                ((current-http-retry-sleeper
                   (lambda (_s)
                     #t)))
                (model-stream client
                              '(((role . "user") (content . "hi")))
                              (lambda (d . _)
                                (set! chunks (cons d chunks)))
                              #:http-poster
                              poster
                              #:max-retries
                              1))
              (test-equal "empty 429 body retries and completes" 2 calls)
              (test-equal "streamed chunk received after empty 429" '("ok") (reverse chunks))))

(test-group "stream-interrupt-watchdog"
            (test-assert
              "a triggered watchdog kills the registered stream transport"
              (let
                  ((killed? (list #f)) (last-activity (list (get-internal-real-time))))
                (register-stream-killer! (current-thread)
                                         (lambda ()
                                           (set-car! killed? #t)))
                (let
                    ((watchdog
                       (spawn-stream-watchdog
                         (lambda ()
                           #t)
                         #f
                         last-activity
                         (current-thread))))
                  (let wait
                    ((n 0))
                    (unless (or (car killed?) (> n 100))
                      (sleep 1)
                      (wait (+ n 1))))
                  (stop-stream-watchdog watchdog)
                  (unregister-stream-killer! (current-thread))
                  (car killed?))))
            (test-assert
              "a stopped watchdog never kills the transport"
              (let
                  ((killed? (list #f)) (last-activity (list (get-internal-real-time))))
                (register-stream-killer! (current-thread)
                                         (lambda ()
                                           (set-car! killed? #t)))
                (let
                    ((watchdog
                       (spawn-stream-watchdog
                         (lambda ()
                           #f)
                         #f
                         last-activity
                         (current-thread))))
                  (stop-stream-watchdog watchdog)
                  (sleep 1)
                  (unregister-stream-killer! (current-thread))
                  (not (car killed?)))))
            (test-assert "a disabled watchdog is inert"
                         (not
                           (spawn-stream-watchdog #f #f (list (get-internal-real-time)) (current-thread))))
            (test-assert
              "killing the stream transport unblocks a stalled curl read"
              (let* ((server (socket AF_INET SOCK_STREAM 0))
                     (_ (setsockopt server SOL_SOCKET SO_REUSEADDR 1))
                     (_2 (bind server AF_INET INADDR_LOOPBACK 0))
                     (_3 (listen server 1))
                     (port (sockaddr:port (getsockname server)))
                     (uri (format #f "http://127.0.0.1:~a/v1" port))
                     (me (current-thread))
                     (_4 (call-with-new-thread
                           (lambda ()
                             (sleep 2)
                             (kill-stream-subprocesses! me))))
                     (start (get-internal-run-time))
                     (outcome
                       (catch #t
                         (lambda ()
                           (call-with-values
                             (lambda ()
                               (curl-http-post uri
                                               #:body
                                               "{}"
                                               #:headers
                                               '((content-type . "application/json"))
                                               #:streaming?
                                               #t))
                             (lambda (response body-port)
                               (when (port? body-port)
                                 (close-port body-port))
                               (response-code response))))
                         (lambda args
                           args))))
                (close-port server)
                (and (number? outcome)
                     (< (- (get-internal-run-time) start) (* 30 internal-time-units-per-second))))))

(spec-end)
(spec-exit)
