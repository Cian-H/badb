;;; test-react.scm — Tests for Autonomous ReAct Engine (geasa runtimes-react plugin)
;;;
;;; Verifies tool schema conversion, tool call parsing, guardrail enforcement,
;;; tool dispatch (registry and MCP), provenance logging, and multi-turn ReAct loops.

(define-module (test test-react) #:use-module
               (srfi srfi-64)
               #:use-module
               (badb spec)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (json)
               #:use-module
               (web response)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model openai)
               #:use-module
               (geasa providers-model mock)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (badb kernel registry)
               #:use-module
               (badb kernel journal)
               #:use-module
               (badb kernel transaction)
               #:use-module
               (geasa capabilities-mcp plugin)
               #:use-module
               (geasa runtimes-context plugin)
               #:use-module
               (geasa runtimes-react plugin)
               #:use-module
               (ice-9 optargs))

(spec-begin "runtimes-react")

;;;
;;; 1. Tool Schema Conversion
;;;
(test-group "react-tool-schemas"
            (let*
                ((reg (make-registry))
                 (_
                   (registry-attach! reg
                                     "calc.add"
                                     (lambda (a b)
                                       (+ a b))
                                     '((description . "Add two numbers")
                                       (parameters .
                                        ((type . "object")
                                         (properties . ((a . ((type . "number"))) (b . ((type . "number")))))
                                         (required . #("a" "b")))))))
                 (features (registry-list reg))
                 (feat-spec (registry-feature->tool-spec (car features))))
              (test-equal "tool spec type is function" "function" (assoc-ref feat-spec 'type))
              (let ((fn (assoc-ref feat-spec 'function)))
                (test-equal "normalized name replaces dots" "calc_add" (assoc-ref fn 'name))
                (test-equal "description preserved"
                            "Add two numbers"
                            (assoc-ref fn 'description))
                (test-assert "parameters schema present" (assoc-ref fn 'parameters))))
            ;; MCP Tool Conversion
            (let*
                ((mcp-raw-tool
                   '((name . "read_file")
                     (description . "Read file from disk")
                     (server . "fs")
                     (inputSchema .
                      ((type . "object") (properties . ((path . ((type . "string")))))))))
                 (mcp-spec (mcp-tool->tool-spec mcp-raw-tool)))
              (test-equal "mcp tool spec type is function"
                          "function"
                          (assoc-ref mcp-spec 'type))
              (let ((fn (assoc-ref mcp-spec 'function)))
                (test-equal "mcp tool name preserved" "read_file" (assoc-ref fn 'name))
                (test-equal "mcp tool description preserved"
                            "Read file from disk"
                            (assoc-ref fn 'description))))
            (let*
                ((zero-arg-tool
                   '((name . "no_arg_tool")
                     (description . "Zero args tool")
                     (server . "test")
                     (inputSchema . ((type . "object") (additionalProperties . #f)))))
                 (spec (mcp-tool->tool-spec zero-arg-tool))
                 (fn (assoc-ref spec 'function))
                 (params (assoc-ref fn 'parameters)))
              (test-equal "mcp zero-arg tool gets object type"
                          "object"
                          (or (assoc-ref params "type") (assoc-ref params 'type)))
              (test-assert
                "mcp zero-arg tool injects empty properties"
                (or (assoc-ref params "properties") (assoc-ref params 'properties)))))

;;;
;;; 2. Tool Call Parsing (Native & XML)
;;;
(test-group "react-tool-parsing"
            ;; Native OpenAI format
            (let* ((native-raw
                     '((choices . #(((message . ((role . "assistant")
                                                 (content . #f)
                                                 (tool_calls . #(((id . "call_123")
                                                                  (type . "function")
                                                                  (function . ((name . "git_status")
                                                                               (arguments . "{\"repo\":\"badb\"}")))))))))))))
                   (parsed (parse-tool-calls native-raw "")))
              (test-equal "parses 1 native tool call" 1 (length parsed))
              (let ((c (car parsed)))
                (test-equal "call id matches" "call_123" (assoc-ref c 'id))
                (test-equal "call name matches" "git_status" (assoc-ref c 'name))
                (test-equal "call argument matches" "badb" (assoc-ref (assoc-ref c 'arguments) "repo"))))

            ;; Embedded XML format fallback
            (let* ((content-xml "I will check the status now.\n<tool_call>{\"name\": \"git_status\", \"arguments\": {\"repo\": \"badb\"}}</tool_call>\nWaiting for output.")
                   (parsed (parse-tool-calls #f content-xml)))
              (test-equal "parses 1 xml tool call" 1 (length parsed))
              (let ((c (car parsed)))
                (test-equal "parsed xml tool name" "git_status" (assoc-ref c 'name))
                (test-equal "parsed xml arguments" "badb" (assoc-ref (assoc-ref c 'arguments) "repo"))))

            ;; Content without tool calls
            (let ((no-calls (parse-tool-calls '((choices . #(((message . ((role . "assistant") (content . "Hello world")))))))
                                              "Hello world")))
              (test-assert "empty list when no tool calls" (null? no-calls))))

;;;
;;; 3. Guardrail Enforcement & Execution
;;;
(test-group "react-guardrails"
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "danger.delete"
                                        (lambda (target) (string-append "Deleted " target))
                                        '((description . "Delete target"))))
                   (tool-call '((id . "c1")
                                (name . "danger_delete")
                                (arguments . (("target" . "/tmp/important"))))))

              ;; Denied by guardrail
              (call-with-values
                (lambda ()
                  (execute-tool-call tool-call reg #f
                                     #:guardrail (lambda (name args)
                                                   (if (string-prefix? "danger" name)
                                                     'deny
                                                     #t))))
                (lambda (res err?)
                  (test-assert "denied call returns error true" err?)
                  (test-assert "error mentions guardrail" (string-contains (assoc-ref res 'error) "guardrail"))))

              ;; Allowed by guardrail
              (call-with-values
                (lambda ()
                  (execute-tool-call tool-call reg #f
                                     #:guardrail (lambda (name args) #t)))
                (lambda (res err?)
                  (test-assert "allowed call executes successfully" (not err?))
                  (test-equal "execution result" "Deleted /tmp/important" res)))))

;;;
;;; 4. Tool Execution with Provenance Logging
;;;
(test-group "react-tool-dispatch-and-journal"
            (let* ((reg (make-registry))
                   (jrn-path "/tmp/badb-test-react-jrn.jsonl")
                   (_ (when (file-exists? jrn-path) (delete-file jrn-path)))
                   (jrn (make-journal jrn-path))
                   (_2 (registry-attach! reg "math.mul"
                                         (lambda (x y) (* x y))
                                         '((description . "Multiply two numbers"))))
                   (tool-call '((id . "c2")
                                (name . "math_mul")
                                (arguments . (("x" . 6) ("y" . 7))))))

              (call-with-values
                (lambda ()
                  (execute-tool-call tool-call reg #f #:jrn jrn))
                (lambda (res err?)
                  (test-assert "multiplication succeeds" (not err?))
                  (test-equal "multiplication result" 42 res)))

              ;; Verify journal recorded the tool execution
              (test-equal "journal count is 1" 1 (journal-count jrn))
              (let ((entry (car (journal-entries jrn))))
                (test-equal "journal status is success" "success" (assoc-ref entry "status"))
                (test-equal "journal feature is math_mul" "math_mul" (assoc-ref entry "feature-id")))))

;;;
;;; 5. Multi-turn Autonomous ReAct Loop
;;;
(test-group "react-autonomous-loop"
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "get.weather"
                                        (lambda (city) (format #f "The weather in ~a is sunny and 22C" city))
                                        '((description . "Get current weather"))))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                   (turn 0)
                   ;; Mock poster simulating multi-turn ReAct:
                   ;; Turn 1: Model issues tool call get_weather("Dublin")
                   ;; Turn 2: Model sees observation and outputs final answer
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! turn (+ turn 1))
                              (if (= turn 1)
                                ;; Turn 1 response: Tool call
                                (let ((resp-body (scm->json-string
                                                   '((choices . #(((message . ((role . "assistant")
                                                                               (content . "Let me check the weather.")
                                                                               (tool_calls . #(((id . "call_w1")
                                                                                                (type . "function")
                                                                                                (function . ((name . "get_weather")
                                                                                                             (arguments . "{\"city\":\"Dublin\"}")))))))))))))))
                                  (values (build-response #:code 200) resp-body))
                                ;; Turn 2 response: Final answer
                                (let ((resp-body (scm->json-string
                                                   '((choices . #(((message . ((role . "assistant")
                                                                               (content . "The weather in Dublin is sunny and 22C."))))))))))
                                  (values (build-response #:code 200) resp-body))))))

              (parameterize ((current-http-post mock-poster))
                            (let* ((session (make-react-session client
                                                                #:initial-messages '(((role . "user") (content . "What's the weather in Dublin?")))
                                                                #:reg reg
                                                                #:max-iterations 5)))

                              ;; Step 1: Model invokes tool
                              (call-with-values (lambda () (react-step! session))
                                                (lambda (status results)
                                                  (test-equal "turn 1 status is continue" 'continue status)
                                                  (test-equal "1 tool call executed" 1 (length results))))

                              ;; Messages should now contain user + assistant(tool_calls) + tool observation
                              (test-equal "messages count is 3" 3 (length (react-session-messages session)))

                              (test-equal "assistant message has effective reasoning_content"
                                          "Invoking get_weather..." (assoc-ref (cadr (react-session-messages session)) 'reasoning_content))

                              ;; Step 2: Model provides final answer
                              (call-with-values (lambda () (react-step! session))
                                                (lambda (status answer)
                                                  (test-equal "turn 2 status is completed" 'completed status)
                                                  (test-equal "final answer matches" "The weather in Dublin is sunny and 22C." answer)))

                              (test-equal "session status is completed" 'completed (react-session-status session))))))

;;;
;;; 6. Reasoning-only model completion fallback
;;;
(test-group "react-reasoning-only-completion"
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "reasoning-llm"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (let ((resp-body (scm->json-string
                                                 '((choices . #(((message . ((role . "assistant")
                                                                             (content . :null)
                                                                             (reasoning_content . "Detailed chain of thought."))))))))))
                                (values (build-response #:code 200) resp-body)))))
              (parameterize ((current-http-post mock-poster))
                            (let ((session (make-react-session client
                                                               #:initial-messages '(((role . "user") (content . "Analyze.")))
                                                               #:reg (make-registry))))
                              (call-with-values (lambda () (react-step! session))
                                                (lambda (status answer)
                                                  (test-equal "reasoning-only turn completed" 'completed status)
                                                  (test-assert "answer contains reasoning in think block"
                                                               (string-contains answer "<think>Detailed chain of thought.</think>"))))))))

;;;
;;; 6. Safety Bound: Max Iterations Reached
;;;
(test-group "react-unlimited-by-default"
            ;; No explicit #:max-iterations -> no cap: the loop keeps stepping
            ;; past the old default of 10 instead of tripping max-iterations.
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (let ((resp-body (scm->json-string
                                                 '((choices . #(((message . ((role . "assistant")
                                                                             (content . "Looping...")
                                                                             (tool_calls . #(((id . "call_loop")
                                                                                              (type . "function")
                                                                                              (function . ((name . "ping")
                                                                                                           (arguments . "{}")))))))))))))) )
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry))
                   (_ (registry-attach! reg "ping" (lambda () "pong"))))
              (test-assert "default session carries no iteration cap"
                           (not (react-session-max-iterations
                                  (make-react-session client #:reg reg))))
              (parameterize ((current-http-post mock-poster))
                            (let* ((session (make-react-session client
                                                                #:initial-messages '(((role . "user") (content . "infinite loop")))
                                                                #:reg reg)))
                              (let loop ((n 0) (ever-reached? #f))
                                        (if (>= n 12)
                                          (begin
                                            (test-assert "12 steps never trip max-iterations-reached"
                                                         (not ever-reached?))
                                            (test-equal "session iteration counted past the old default"
                                                        12 (react-session-iteration session)))
                                          (let ((verdict (catch #t
                                                           (lambda ()
                                                             (call-with-values
                                                               (lambda () (react-step! session))
                                                               (lambda (v . _) v)))
                                                           (lambda args 'error))))
                                            (loop (+ n 1)
                                                  (or ever-reached?
                                                      (eq? verdict 'max-iterations-reached))))))))))

(test-group "react-max-iterations"
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (let ((resp-body (scm->json-string
                                                 '((choices . #(((message . ((role . "assistant")
                                                                             (content . "Looping...")
                                                                             (tool_calls . #(((id . "call_loop")
                                                                                              (type . "function")
                                                                                              (function . ((name . "ping")
                                                                                                           (arguments . "{}")))))))))))))))
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry))
                   (_ (registry-attach! reg "ping" (lambda () "pong"))))

              (parameterize ((current-http-post mock-poster))
                            (let* ((session (make-react-session client
                                                                #:initial-messages '(((role . "user") (content . "infinite loop")))
                                                                #:reg reg
                                                                #:max-iterations 3)))
                              (call-with-values (lambda () (react-run! session))
                                                (lambda (status final-text sess)
                                                  (test-equal "status hits max-iterations-reached" 'max-iterations-reached status)
                                                  (test-equal "iteration count matches limit" 3 (react-session-iteration sess))
                                                  ;; Verify that all tool messages in the session transcript have valid non-empty tool_call_id
                                                  (let* ((msgs (react-session-messages sess))
                                                         (tool-msgs (filter (lambda (m) (equal? (assoc-ref m 'role) "tool")) msgs)))
                                                    (test-assert "tool messages are present in transcript" (pair? tool-msgs))
                                                    (test-assert "every tool message has non-empty tool_call_id" (every (lambda (m)
                                                                                                                          (let ((tid (assoc-ref m 'tool_call_id)))
                                                                                                                            (and (string? tid) (not (string-null? tid)))))
                                                                                                                        tool-msgs)))

                                                  ;; Now simulate typing 'Continue': create a new session resuming with full transcript
                                                  (let* ((continued-msgs (append (react-session-messages sess)
                                                                                 '(((role . "user") (content . "Continue")))))
                                                         (completer-poster
                                                           (lambda* (uri #:key body headers streaming?)
                                                                    (let ((resp-body (scm->json-string
                                                                                       '((choices . #(((message . ((role . "assistant")
                                                                                                                   (content . "Continued and finished!"))))))))))
                                                                      (values (build-response #:code 200) resp-body))))
                                                         (cont-session (parameterize ((current-http-post completer-poster))
                                                                                     (make-react-session client
                                                                                                         #:initial-messages continued-msgs
                                                                                                         #:reg reg
                                                                                                         #:max-iterations 3))))
                                                    (parameterize ((current-http-post completer-poster))
                                                                  (call-with-values (lambda () (react-run! cont-session))
                                                                                    (lambda (c-status c-final c-sess)
                                                                                      (test-equal "resumed session completes successfully" 'completed c-status)
                                                                                      (test-equal "resumed final text matches" "Continued and finished!" c-final)))))))))))

;;;
;;; 7. Flexible Keyword Session Construction
;;;
(test-group "react-session-keyword-construction"
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                   (reg (make-registry))
                   (guard-called #f)
                   (guard-fn (lambda (n a) (set! guard-called #t) #t))
                   (session (make-react-session
                              #:client client
                              #:messages '(((role . "user") (content . "test message")))
                              #:registry reg
                              #:max-iterations 8
                              #:max-tokens 2048
                              #:guardrail guard-fn)))
              (test-assert "session record created" (react-session? session))
              (test-equal "messages retrieved" 1 (length (react-session-messages session)))
              (test-equal "reg matches" reg (react-session-reg session))
              (test-equal "max-iterations matches" 8 (react-session-max-iterations session))
              (test-equal "max-tokens matches" 2048 (react-session-max-tokens session))
              (test-assert "guardrail registered in hooks"
                           (procedure? (assoc-ref (react-session-hooks session) 'guardrail)))))

;;;
;;; 8. Steering Queue Unit Tests
;;;
(test-group "react-steering-queue"
            (let ((q (make-steering-queue)))
              (test-assert "new queue is a steering-queue" (steering-queue? q))
              (test-assert "new queue is empty" (steering-empty? q))
              (test-equal "new queue count is 0" 0 (steering-count q))
              (steering-push! q "first instruction")
              (steering-push! q "second instruction")
              (steering-push! q 'interrupt)
              (test-equal "count is 3 after pushes" 3 (steering-count q))
              (test-assert "loaded queue is not empty" (not (steering-empty? q)))
              (test-equal "drain preserves FIFO order"
                          (list "first instruction" "second instruction" 'interrupt)
                          (steering-drain! q))
              (test-assert "drain empties the queue" (steering-empty? q))
              (test-equal "count is 0 after drain" 0 (steering-count q))
              (test-equal "draining empty queue yields nil" '() (steering-drain! q))
              ;; Push after drain works again (queue remains usable)
              (steering-push! q "post-drain instruction")
              (test-equal "queue reusable after drain" 1 (steering-count q))
              (test-equal "second drain returns new entry"
                          (list "post-drain instruction")
                          (steering-drain! q))))

;;;
;;; 9. Steering Mid-Loop: Injected Course Correction
;;;
(test-group "react-steering-mid-loop"
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "get.weather"
                                        (lambda (city) (format #f "The weather in ~a is sunny and 22C" city))
                                        '((description . "Get current weather"))))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                   (queue (make-steering-queue))
                   (request-bodies '())
                   (turn 0)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! turn (+ turn 1))
                              (set! request-bodies (cons body request-bodies))
                              (if (= turn 1)
                                ;; Turn 1: tool call
                                (let ((resp-body (scm->json-string
                                                   '((choices . #(((message . ((role . "assistant")
                                                                               (content . "Let me check the weather.")
                                                                               (tool_calls . #(((id . "call_st1")
                                                                                                (type . "function")
                                                                                                (function . ((name . "get_weather")
                                                                                                             (arguments . "{\"city\":\"Dublin\"}")))))))))))))))
                                  (values (build-response #:code 200) resp-body))
                                ;; Turn 2: final answer
                                (let ((resp-body (scm->json-string
                                                   '((choices . #(((message . ((role . "assistant")
                                                                               (content . "Steered final answer."))))))))))
                                  (values (build-response #:code 200) resp-body))))))
              (parameterize ((current-http-post mock-poster))
                            (let* ((hooks `((on-step . ,(lambda (iter phase)
                                                          (when (eq? phase 'tools-executed)
                                                            (steering-push! queue "Prefer metric units."))))))
                                   (session (make-react-session client
                                                                #:initial-messages '(((role . "user") (content . "What's the weather in Dublin?")))
                                                                #:reg reg
                                                                #:max-iterations 5
                                                                #:steering-queue queue
                                                                #:hooks hooks)))
                              (call-with-values (lambda () (react-run! session))
                                                (lambda (status final-text sess)
                                                  (test-equal "steered run still completes" 'completed status)
                                                  (test-equal "steered final text matches" "Steered final answer." final-text)
                                                  (test-equal "exactly two LLM calls made" 2 turn)
                                                  ;; The second LLM call must see the injected steering user message
                                                  (let* ((second-msgs (vector->list
                                                                        (assoc-ref (json-string->scm (car request-bodies)) "messages")))
                                                         (steer-msgs (filter (lambda (m)
                                                                               (and (equal? (assoc-ref m "role") "user")
                                                                                    (equal? (assoc-ref m "content") "Prefer metric units.")))
                                                                             second-msgs)))
                                                    (test-assert "steering user message visible to second LLM call"
                                                                 (pair? steer-msgs)))
                                                  ;; The steering message is also persisted in the session transcript
                                                  (test-assert "steering message persisted in session transcript"
                                                               (any (lambda (m)
                                                                      (and (equal? (assoc-ref m 'role) "user")
                                                                           (equal? (assoc-ref m 'content) "Prefer metric units.")))
                                                                    (react-session-messages sess)))
                                                  (test-assert "steering queue fully drained after run" (steering-empty? queue))))))))

;;;
;;; 10. Steering Interrupt: Halt the Running Loop
;;;
(test-group "react-steering-interrupt"
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "get.weather"
                                        (lambda (city) (format #f "The weather in ~a is sunny and 22C" city))
                                        '((description . "Get current weather"))))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                   (queue (make-steering-queue))
                   (llm-calls 0)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! llm-calls (+ llm-calls 1))
                              ;; Every turn issues a tool call; only the interrupt stops the loop
                              (let ((resp-body (scm->json-string
                                                 '((choices . #(((message . ((role . "assistant")
                                                                             (content . "Let me check the weather.")
                                                                             (tool_calls . #(((id . "call_in1")
                                                                                              (type . "function")
                                                                                              (function . ((name . "get_weather")
                                                                                                           (arguments . "{\"city\":\"Dublin\"}")))))))))))))))
                                (values (build-response #:code 200) resp-body)))))
              (parameterize ((current-http-post mock-poster))
                            (let* ((hooks `((on-step . ,(lambda (iter phase)
                                                          (when (eq? phase 'tools-executed)
                                                            (steering-push! queue 'interrupt))))))
                                   (session (make-react-session client
                                                                #:initial-messages '(((role . "user") (content . "What's the weather in Dublin?")))
                                                                #:reg reg
                                                                #:max-iterations 5
                                                                #:steering-queue queue
                                                                #:hooks hooks)))
                              (call-with-values (lambda () (react-run! session))
                                                (lambda (status final-text sess)
                                                  (test-equal "interrupt returns interrupted verdict" 'interrupted status)
                                                  (test-equal "no LLM call after interrupt" 1 llm-calls)
                                                  (test-equal "session status is interrupted" 'interrupted (react-session-status sess))
                                                  (test-equal "final content is last assistant content"
                                                              "Let me check the weather."
                                                              final-text)
                                                  (test-equal "loop stopped after first iteration" 1 (react-session-iteration sess))
                                                  (test-assert "queue drained on interrupt" (steering-empty? queue)))))

                            ;; Interrupt queued before the run starts halts before the first LLM call
                            (let* ((pre-queue (make-steering-queue))
                                   (_ (steering-push! pre-queue 'interrupt))
                                   (pre-session (make-react-session client
                                                                    #:initial-messages '(((role . "user") (content . "What's the weather in Dublin?")))
                                                                    #:reg reg
                                                                    #:max-iterations 5
                                                                    #:steering-queue pre-queue)))
                              (call-with-values (lambda () (react-run! pre-session))
                                                (lambda (status final-text sess)
                                                  (test-equal "pre-queued interrupt verdict is interrupted" 'interrupted status)
                                                  (test-equal "still no additional LLM call" 1 llm-calls)
                                                  (test-equal "no content accumulated before first call" #f final-text)
                                                  (test-equal "iteration untouched by pre-run interrupt" 0 (react-session-iteration sess))))))))

;;;
;;; 11. Backward Compatibility: No Steering Queue
;;;
(test-group "react-no-steering-queue"
            (let* ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-llm"))
                   (session (make-react-session client
                                                #:initial-messages '(((role . "user") (content . "hello")))
                                                #:max-iterations 2)))
              (test-equal "session without steering queue has #f queue"
                          #f
                          (react-session-steering-queue session))
              (test-equal "iteration starts at 0" 0 (react-session-iteration session))))

(test-group "react-hook-failure-isolation"
            ;; A crashing on-tool-call / on-tool-result hook must never abort the
            ;; ReAct loop: the failure is reported and the tool observation is still
            ;; fed back to the next model call.
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "hook-test"))
                 (call-count 0)
                 (turn1
                   (scm->json-string
                     '((choices .
                        #(((message .
                            ((role . "assistant") (content . "Calling.")
                             (tool_calls .
                              #(((id . "call_h1") (type . "function")
                                 (function . ((name . "ping") (arguments . "{}"))))))))))))))
                 (turn2
                   (scm->json-string
                     '((choices . #(((message . ((role . "assistant") (content . "Recovered.")))))))))
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! call-count (1+ call-count))
                            (values (build-response #:code 200)
                                    (if (= call-count 1)
                                      turn1
                                      turn2))))
                 (reg (make-registry)))
              (registry-attach! reg
                                "ping"
                                (lambda ()
                                  "pong")
                                '((description . "Ping")))
              (parameterize ((current-http-post mock-poster))
                            (let*
                                ((session
                                   (make-react-session client
                                                       #:initial-messages
                                                       '(((role . "user") (content . "call it")))
                                                       #:reg
                                                       reg
                                                       #:max-iterations
                                                       5
                                                       #:hooks
                                                       (list
                                                         (cons 'on-tool-result
                                                               (lambda (tc res err?)
                                                                 (error "hook explosion"))))))
                                 (verdict-result
                                   (call-with-values
                                     (lambda ()
                                       (react-run! session))
                                     (lambda (verdict content sess)
                                       (list verdict content sess)))))
                              (test-equal "loop completes despite failing hook"
                                          'completed
                                          (car verdict-result))
                              (test-equal "final answer produced" "Recovered." (cadr verdict-result))
                              (test-equal "both LLM calls happened" 2 call-count)
                              (test-assert "tool observation still recorded"
                                           (any
                                             (lambda (m)
                                               (and (equal? (assoc-ref m 'role) "tool")
                                                    (string-contains (assoc-ref m 'content) "pong")))
                                             (react-session-messages (caddr verdict-result))))))))

;;;
;;; 9. Agentic Tool Call Through a Spawned Dummy MCP Server
;;;
;;; Spawns test/dummy-mcp-server.scm as a real subprocess via the MCP
;;; manager (the same spawn/initialize/discover path production uses),
;;; then runs the full ReAct loop with a mock model: turn 1 issues a
;;; native tool call for the server's echo tool, the loop must execute
;;; it over stdio JSON-RPC, and turn 2 must receive the observation
;;; back as a tool message before the model answers.
;;;
(test-group "react-mcp-agentic-tool-call"
            (let* ((script-path
                     (or (search-path %load-path "test/dummy-mcp-server.scm")
                         "test/dummy-mcp-server.scm"))
                   (cfg (make-badb-config))
                   (_ (badb-config-add-mcp-server!
                        cfg "dummy-mcp" "guile" (list "--no-auto-compile" script-path)))
                   (mgr (make-mcp-manager cfg))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100"
                                              #:model "mock-llm"))
                   (turn 0)
                   (model-saw-echo-tool #f)
                   (model-saw-observation #f))
              (call-with-values (lambda () (mcp-manager-start-server! mgr "dummy-mcp"))
                                (lambda (srv-client tools error)
                                  (test-assert "dummy MCP server started without error"
                                               (and srv-client (not error)))
                                  (test-equal "server advertises 2 tools" 2 (length tools))
                                  (test-assert "echo tool advertised"
                                               (any (lambda (t) (equal? (assoc-ref t "name") "echo")) tools))

                                  (when srv-client
                                    ;; Direct tool call on the spawned server, bypassing the model.
                                    (let ((content (mcp-manager-call-tool mgr "add"
                                                                          '(("a" . 19) ("b" . 23)))))
                                      (test-equal "direct add call via dummy server returns 42"
                                                  "42" (assoc-ref (car (tools->list content)) "text")))

                                    ;; Mock model: turn 1 calls the echo tool over MCP; turn 2
                                    ;; receives the observation and produces the final answer.
                                    (let ((mock-poster
                                            (lambda* (uri #:key body headers streaming?)
                                                     (set! turn (+ turn 1))
                                                     (if (= turn 1)
                                                       (let* ((parsed (json-string->scm body))
                                                              (tools-offered
                                                                (or (assoc-ref parsed "tools") #())))
                                                         (set! model-saw-echo-tool
                                                               (any (lambda (t)
                                                                      (equal?
                                                                        (assoc-ref
                                                                          (assoc-ref t "function") "name")
                                                                        "echo"))
                                                                    (vector->list tools-offered)))
                                                         (values
                                                           (build-response #:code 200)
                                                           (scm->json-string
                                                             '((choices
                                                                .
                                                                #(((message
                                                                    .
                                                                    ((role . "assistant")
                                                                     (content . "Let me echo that.")
                                                                     (tool_calls
                                                                      .
                                                                      #(((id . "call_m1")
                                                                         (type . "function")
                                                                         (function
                                                                          .
                                                                          ((name . "echo")
                                                                           (arguments
                                                                            .
                                                                            "{\"text\":\"hello from dummy mcp\"}")))))))))))))))
                                                       (let* ((parsed (json-string->scm body))
                                                              (msgs
                                                                (vector->list
                                                                  (or (assoc-ref parsed "messages") #())))
                                                              (tool-msgs
                                                                (filter (lambda (m)
                                                                          (equal? (assoc-ref m "role") "tool"))
                                                                        msgs)))
                                                         (set! model-saw-observation
                                                               (and (= 1 (length tool-msgs))
                                                                    (equal? (assoc-ref (car tool-msgs)
                                                                                       "tool_call_id")
                                                                            "call_m1")
                                                                    (equal? (assoc-ref (car tool-msgs) "name")
                                                                            "echo")
                                                                    (string-contains
                                                                      (assoc-ref (car tool-msgs) "content")
                                                                      "echo: hello from dummy mcp")))
                                                         (values
                                                           (build-response #:code 200)
                                                           (scm->json-string
                                                             '((choices
                                                                .
                                                                #(((message
                                                                    .
                                                                    ((role . "assistant")
                                                                     (content
                                                                      .
                                                                      "The dummy MCP server replied: echo: hello from dummy mcp."))))))))))))))

                                      (parameterize ((current-http-post mock-poster))
                                                    (let* ((session
                                                             (make-react-session client
                                                                                 #:initial-messages
                                                                                 '(((role . "user")
                                                                                    (content . "Echo 'hello from dummy mcp' through the dummy MCP server.")))
                                                                                 #:mcp-manager mgr
                                                                                 #:max-iterations 5))
                                                           (verdict-result
                                                             (call-with-values
                                                               (lambda () (react-run! session))
                                                               (lambda (verdict content sess)
                                                                 (list verdict content sess)))))
                                                      (test-equal "agentic loop completed" 'completed
                                                                  (car verdict-result))
                                                      (test-equal "final answer reflects dummy MCP observation"
                                                                  "The dummy MCP server replied: echo: hello from dummy mcp."
                                                                  (cadr verdict-result))
                                                      (test-assert "model was offered the MCP echo tool"
                                                                   model-saw-echo-tool)
                                                      (test-assert "model received the dummy server's observation"
                                                                   model-saw-observation)
                                                      (test-equal "both model turns happened" 2 turn)
                                                      (let ((msgs (react-session-messages (caddr verdict-result))))
                                                        (test-equal "transcript has 4 messages" 4 (length msgs))
                                                        (let ((tool-msg (caddr msgs)))
                                                          (test-equal "tool message name is echo" "echo"
                                                                      (assoc-ref tool-msg 'name))
                                                          (test-assert "tool message carries server response"
                                                                       (string-contains (assoc-ref tool-msg 'content)
                                                                                        "echo: hello from dummy mcp"))))))))

                                  ;; Release the spawned server process in every outcome.
                                  (mcp-manager-stop-all! mgr)))))

(test-group "react-loop-detector"
            ;; Regression (dogfood round 1): a live agent re-issued one identical
            ;; tool call dozens of times after compaction evicted its own memory;
            ;; the opt-in detector warns once, then halts the run.
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (let
                                ((resp-body
                                   (scm->json-string
                                     '((choices .
                                        #(((message .
                                            ((role . "assistant") (content . "Looping...")
                                             (tool_calls .
                                              #(((id . "call_loop") (type . "function")
                                                 (function . ((name . "ping") (arguments . "{}")))))))))))))))
                              (values (build-response #:code 200) resp-body))))
                 (reg (make-registry))
                 (_
                   (registry-attach! reg
                                     "ping"
                                     (lambda ()
                                       "pong"))))
              (test-assert
                "default session carries no loop detector"
                (not (react-session-loop-detector (make-react-session client #:reg reg))))
              (parameterize ((current-http-post mock-poster))
                            (let*
                                ((session
                                   (make-react-session client
                                                       #:initial-messages
                                                       '(((role . "user") (content . "infinite loop")))
                                                       #:reg
                                                       reg
                                                       #:loop-detector
                                                       (make-loop-detector #:window 10 #:warn-after 3 #:halt-after 5))))
                              (call-with-values
                                (lambda ()
                                  (react-run! session))
                                (lambda (verdict payload sess)
                                  (test-equal "verdict is loop-detected" 'loop-detected verdict)
                                  (test-equal "session status is loop-detected"
                                              'loop-detected
                                              (react-session-status sess))
                                  (test-equal "halted on the 5th identical call" 5 (react-session-iteration sess))
                                  (test-assert
                                    "warning message was injected before the halt"
                                    (any
                                      (lambda (m)
                                        (string-contains (or (assoc-ref m 'content) "") "[badb loop-detector]"))
                                      (react-session-messages sess)))))))))

(test-group "react-exploration-checkpoint"
            (let
                ((make-session
                   (lambda (hooks)
                     (make-react-session #:messages
                                         '(((role . "user") (content . "explore the tree")))
                                         #:hooks
                                         hooks
                                         #:loop-detector
                                         (make-loop-detector))))
                 (trip!
                   (lambda (session)
                     (for-each
                       (lambda (i)
                         (detect-step-loops! session
                                             (list `((name . "read_file") (arguments . ((path . ,(format #f "f~a" i))))))))
                       '(1 2 3)))))
              (let ((session (make-session '())))
                (trip! session)
                (test-assert
                  "no hook injects the hardcoded checkpoint message"
                  (any
                    (lambda (m)
                      (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                    (react-session-messages session))))
              (let*
                  ((seen (list #f))
                   (session
                     (make-session
                       (list
                         (cons 'exploration-checkpoint
                               (lambda (sess)
                                 (set-car! seen sess)
                                 #t))))))
                (trip! session)
                (test-assert "the hook receives the session" (eq? session (car seen)))
                (test-assert
                  "a handled checkpoint suppresses the hardcoded message"
                  (not
                    (any
                      (lambda (m)
                        (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                      (react-session-messages session)))))
              (let
                  ((session
                     (make-session
                       (list
                         (cons 'exploration-checkpoint
                               (lambda (sess)
                                 #f))))))
                (trip! session)
                (test-assert
                  "a #f hook falls back to the hardcoded message"
                  (any
                    (lambda (m)
                      (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                    (react-session-messages session))))
              (let
                  ((session
                     (make-session
                       (list
                         (cons 'exploration-checkpoint
                               (lambda (sess)
                                 (error "hook boom")))))))
                (trip! session)
                (test-assert
                  "a throwing hook falls back to the hardcoded message"
                  (any
                    (lambda (m)
                      (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                    (react-session-messages session))))
              (let ((session (make-session '())))
                (detect-step-loops! session
                                    (list '((name . "edit_file") (arguments . ((path . "a.scm"))))))
                (trip! session)
                (test-assert
                  "post-edit verification turns do not trigger exploration checkpoint"
                  (not
                    (any
                      (lambda (m)
                        (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                      (react-session-messages session)))))))

(test-group "react-mutation-tool-names-ast"
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-model"))
                 (make-sess
                   (lambda ()
                     (make-react-session client
                                         #:messages
                                         '(((role . "user") (content . "edit scheme")))
                                         #:loop-detector
                                         (make-loop-detector)))))
              (for-each
                (lambda (tool-name)
                  (let ((sess (make-sess)))
                    (detect-step-loops! sess (list `((name . "read_node") (arguments . ()))))
                    (detect-step-loops! sess (list `((name . ,tool-name) (arguments . ()))))
                    (detect-step-loops! sess (list `((name . "read_node") (arguments . ()))))
                    (test-assert
                      (format #f "~a suppresses exploration checkpoint" tool-name)
                      (not
                        (any
                          (lambda (m)
                            (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                          (react-session-messages sess))))))
                '("ast_modify" "ast_remove"
                  "ast_relocate"
                  "ast_rename"
                  "ast_replace_pattern"
                  "commit_workspace"))))

(test-group "react-bash-progress-checkpoint"
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-model"))
                 (make-sess
                   (lambda ()
                     (make-react-session client
                                         #:messages
                                         '(((role . "user") (content . "commit changes")))
                                         #:loop-detector
                                         (make-loop-detector)))))
              ;; Git write/reset/test bash commands suppress the exploration checkpoint
              (for-each
                (lambda (cmd)
                  (let ((sess (make-sess)))
                    (detect-step-loops! sess
                                        (list `((name . "read_file") (arguments . ((path . "scripts/commit-feature"))))))
                    (detect-step-loops! sess
                                        (list `((name . "bash") (arguments . ((command . "git log --oneline -5"))))))
                    (detect-step-loops! sess
                                        (list `((name . "bash") (arguments . ((command . ,cmd))))))
                    (test-assert
                      (format #f "bash ~s suppresses exploration checkpoint" cmd)
                      (not
                        (any
                          (lambda (m)
                            (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                          (react-session-messages sess))))))
                '("git reset" "git add src/" "git commit -m 'fix'" "./scripts/test"))
              ;; Passive bash exploration still triggers the checkpoint after 3 turns
              (let ((sess (make-sess)))
                (detect-step-loops! sess
                                    (list `((name . "read_file") (arguments . ((path . "a.scm"))))))
                (detect-step-loops! sess
                                    (list `((name . "bash") (arguments . ((command . "git log --oneline -5"))))))
                (detect-step-loops! sess
                                    (list `((name . "bash") (arguments . ((command . "ls -la"))))))
                (test-assert
                  "passive bash still triggers exploration checkpoint"
                  (any
                    (lambda (m)
                      (string-contains (or (assoc-ref m 'content) "") "[Exploration checkpoint]"))
                    (react-session-messages sess))))))

(test-group "react-result-offloading"
            (let*
                ((large-content (make-string 2500 #\a))
                 (result
                   (offload-tool-result!
                     "/tmp/badb-react-offload-test"
                     "registry"
                     large-content
                     2000)))
              (test-assert "result is shorter" (< (string-length result) 1500))
              (test-assert "contains offloaded" (string-contains result "offloaded to")))
            (let
                ((result
                   (offload-tool-result!
                     "/tmp/badb-react-offload-test"
                     "small"
                     "small result"
                     2000)))
              (test-equal "small result unchanged" "small result" result))
            (let*
                ((large-content (make-string 2500 #\a))
                 (result (offload-tool-result! #f "test" large-content 2000)))
              (test-equal "large result unchanged when dir is #f" large-content result))
            (let*
                ((large-content (make-string 2500 #\a))
                 (result
                   (offload-tool-result! "/tmp/badb-react-offload-test" "test" large-content 3000)))
              (test-equal "large result unchanged when below threshold" large-content result))
            (let*
                ((virt
                   (string-append (make-string 2500 #\a)
                                  "\n[Output virtualized by context-mode bash hook. Use ctx_search(...)]"))
                 (result (offload-tool-result! "/tmp/badb-react-offload-test" "bash" virt 2000)))
              (test-equal "ctx-virtualized bash output is not offloaded again" virt result))
            (let*
                ((large-ctx (make-string 2500 #\c))
                 (res-ctx
                   (offload-tool-result!
                     "/tmp/badb-react-offload-test"
                     "ctx_search"
                     large-ctx
                     2000))
                 (res-read
                   (offload-tool-result! "/tmp/badb-react-offload-test" "read_file" large-ctx 2000))
                 (ptr-virt
                   (string-append (make-string 2500 #\d)
                                  "\n[Output virtualized to .badb/ctx/foo.txt (2500 bytes). Query via ctx_search]"))
                 (res-ptr
                   (offload-tool-result! "/tmp/badb-react-offload-test" "bash" ptr-virt 2000)))
              (test-equal "ctx_search output is not offloaded" large-ctx res-ctx)
              (test-equal "read_file output is not offloaded" large-ctx res-read)
              (test-equal
                "already-virtualized offload pointer is not offloaded again"
                ptr-virt
                res-ptr))
            (let*
                ((medium-content (make-string 3000 #\e))
                 (boundary-content (make-string 8192 #\f))
                 (over-content (make-string 8500 #\g)))
              (for-each
                (lambda (tool-name)
                  (test-equal
                    (string-append tool-name " 3KB output is not offloaded")
                    medium-content
                    (offload-tool-result!
                      "/tmp/badb-react-offload-test"
                      tool-name
                      medium-content
                      2000))
                  (test-equal
                    (string-append tool-name " 8KB boundary output is not offloaded")
                    boundary-content
                    (offload-tool-result!
                      "/tmp/badb-react-offload-test"
                      tool-name
                      boundary-content
                      2000)))
                '("file_search" "investigate" "investigate_parallel" "scheme_eval"))
              (let
                  ((over-res
                     (offload-tool-result!
                       "/tmp/badb-react-offload-test"
                       "file_search"
                       over-content
                       2000)))
                (test-assert
                  "file_search >8KB output is offloaded"
                  (string-contains over-res "offloaded to")))))

(test-group "react-recitation"
            (let*
                ((session
                   (make-react-session #:recitation?
                                       #t
                                       #:initial-messages
                                       '(((role . "user") (content . "What is the weather today?")))
                                       #:iteration
                                       5))
                 (text (react-recitation-text session)))
              (test-assert "contains recitation header"
                           (string-contains text "[badb task recitation]"))
              (test-assert "contains iteration number 5"
                           (string-contains text "ReAct iteration 5"))
              (test-assert "contains primary task"
                           (string-contains text "Primary task: What is the weather today?"))))

(test-group "react-recitation-no-msgs"
            (let*
                ((session (make-react-session #:recitation? #t #:iteration 3))
                 (text (react-recitation-text session)))
              (test-assert "contains recitation header"
                           (string-contains text "[badb task recitation]"))
              (test-assert "contains iteration number 3"
                           (string-contains text "ReAct iteration 3"))
              (test-assert "contains none for primary task"
                           (string-contains text "Primary task: (none)"))))

(test-group "react-recitation-integration"
            ;; Verify recitation is sent on the wire, but NOT stored in session messages,
            ;; keeping history append-only and preserving KV-cache prefix sharing.
            (let*
                ((captured-bodies '())
                 (client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! captured-bodies (cons body captured-bodies))
                            (let
                                ((resp-body
                                   (scm->json-string
                                     '((choices .
                                        #(((message .
                                            ((role . "assistant") (content . "Looping...")
                                             (tool_calls .
                                              #(((id . "call_loop") (type . "function")
                                                 (function . ((name . "ping") (arguments . "{}")))))))))))))))
                              (values (build-response #:code 200) resp-body))))
                 (reg (make-registry))
                 (_
                   (registry-attach! reg
                                     "ping"
                                     (lambda ()
                                       "pong"))))
              (test-assert
                "default session carries no recitation"
                (not (react-session-recitation? (make-react-session client #:reg reg))))
              (parameterize ((current-http-post mock-poster))
                            (let*
                                ((session
                                   (make-react-session client
                                                       #:initial-messages
                                                       '(((role . "user") (content . "infinite loop")))
                                                       #:reg
                                                       reg
                                                       #:recitation?
                                                       #t)))
                              (call-with-values
                                (lambda ()
                                  (react-step! session))
                                (lambda (status _results)
                                  (test-equal "step 1 stays continue" 'continue status)
                                  (let ((msgs (react-session-messages session)))
                                    ;; History remains clean and append-only: no recitation in session messages!
                                    (test-assert
                                      "recitation NOT stored in session messages"
                                      (not (any
                                             (lambda (m)
                                               (and (equal? (assoc-ref m 'role) "user")
                                                    (string-prefix? "[badb task recitation]" (or (assoc-ref m 'content) ""))))
                                             msgs)))
                                    ;; Outbound wire request DOES contain recitation
                                    (let* ((req-body (car captured-bodies))
                                           (req-data (json-string->scm req-body))
                                           (wire-msgs (vector->list (or (assoc-ref req-data "messages") #()))))
                                      (test-assert
                                        "recitation present on the wire"
                                        (any
                                          (lambda (m)
                                            (and (equal? (assoc-ref m "role") "user")
                                                 (string-prefix? "[badb task recitation]" (or (assoc-ref m "content") ""))))
                                          wire-msgs))))))))))

(test-group "react-deferred-tools-partition"
            (let*
                ((make-tool
                   (lambda (n)
                     `((name . ,n) (description . ,(string-append "Tool " n)))))
                 (tool-names
                   '("tool_search" "bash"
                     "read_file"
                     "write_file"
                     "edit_file"
                     "ctx_exec"
                     "ctx_search"
                     "run_tests"
                     "checkpoint_create"
                     "checkpoint_rollback"
                     "custom_1"
                     "custom_2"))
                 (all-tools (map make-tool tool-names))
                 (core-names
                   '("tool_search" "bash"
                     "read_file"
                     "write_file"
                     "edit_file"
                     "ctx_exec"
                     "ctx_search"
                     "run_tests"
                     "checkpoint_create"
                     "checkpoint_rollback"))
                 (active '("custom_1")))
              ;; When deferred? is #t and total tools > 10:
              (call-with-values
                (lambda ()
                  (partition-tools-for-step all-tools core-names active #t))
                (lambda (active-tools deferred-tools)
                  (test-assert "tool_search exists in hydrated"
                               (any
                                 (lambda (t)
                                   (equal? (prop-ref t 'name) "tool_search"))
                                 active-tools))
                  (test-equal "custom_2 is deferred" 1 (length deferred-tools))
                  (test-equal "deferred tool is custom_2"
                              "custom_2"
                              (prop-ref (car deferred-tools) 'name))))
              ;; When deferred? is #f:
              (call-with-values
                (lambda ()
                  (partition-tools-for-step all-tools core-names active #f))
                (lambda (active-tools deferred-tools)
                  (test-equal "all 12 tools active" 12 (length active-tools))
                  (test-equal "no deferred tools" 0 (length deferred-tools)))))
            ;; When >15 deferred tools exist, tool_search groups them with 1-line summaries:
            (let*
                ((make-tool
                   (lambda (n)
                     `((name . ,n) (description . ,(string-append "Tool " n)))))
                 (many-deferred
                   '("read_node" "read_slice"
                     "ast_modify"
                     "ast_lint"
                     "commit_workspace"
                     "git_status"
                     "git_diff"
                     "lsp_diag"
                     "ctx_index"
                     "skill_list"
                     "custom_a"
                     "custom_b"
                     "custom_c"
                     "custom_d"
                     "custom_e"
                     "custom_f"))
                 (all-tools (map make-tool (append '("bash" "read_file") many-deferred))))
              (call-with-values
                (lambda ()
                  (partition-tools-for-step all-tools '("bash" "read_file") '() #t))
                (lambda (active-tools _deferred)
                  (let*
                      ((ts
                         (find
                           (lambda (t)
                             (equal? (prop-ref t 'name) "tool_search"))
                           active-tools))
                       (desc (prop-ref ts 'description)))
                    (test-assert
                      "grouped structural-editing summary present"
                      (string-contains desc
                                       "- structural-editing (AST inspect/edit/lint/workspace for Scheme/Lisp): read_node, read_slice, ast_modify, ast_lint, commit_workspace"))
                    (test-assert "grouped git summary present"
                                 (string-contains desc
                                                  "- git (repository status, diff, log, commit, and branch): git_status, git_diff"))
                    (test-assert "grouped other summary present"
                                 (string-contains desc "- other (additional tools): custom_a")))))))

(test-group
  "react-auto-hydrate-structural-editing"
  (let*
      ((reg (make-registry))
       (client
         (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "mock-model"))
       (_
         (registry-attach! reg
                           "edit_lines"
                           (lambda (_args)
                             "Edit aborted: verification failed: (syntax-error)\nHint: For Scheme/Lisp files, prefer structural-editing tools (read_node -> ast_modify -> commit_workspace) instead of raw text edits.")))
       (sess (make-react-session client #:reg reg #:deferred-tools? #t))
       (deferred-tools
         (map
           (lambda (n)
             `((name . ,n) (description . ,n)))
           '("read_node" "ast_modify" "ast_lint" "commit_workspace" "git_status")))
       (tc `((id . "call_edit") (name . "edit_lines") (arguments . "{}")))
       (pairs
         (execute-step-tools (list tc)
                             reg
                             #f
                             #f
                             #f
                             #f
                             #f
                             #f
                             #:session
                             sess
                             #:deferred-tools
                             deferred-tools))
       (obs (or (assoc-ref (cdar pairs) 'content) ""))
       (active (react-session-active-tools sess)))
    (test-assert "auto-hydrate notice appended"
                 (string-contains obs
                                  "[Auto-hydrated structural-editing tools for next turn: read_node, ast_modify, ast_lint, commit_workspace]"))
    (test-assert "read_node hydrated" (and (member "read_node" active) #t))
    (test-assert "ast_modify hydrated" (and (member "ast_modify" active) #t))
    (test-assert "ast_lint hydrated" (and (member "ast_lint" active) #t))
    (test-assert "commit_workspace hydrated"
                 (and (member "commit_workspace" active) #t))
    (test-assert
      "unrelated deferred tool not hydrated"
      (not (member "git_status" active)))))

(test-group "react-offload-hook"
            (let* ((hook-called #f)
                   (custom-hook
                     (lambda (file name content)
                       (set! hook-called #t)
                       (format #f "[custom hook pointer for ~a in ~a]" name file)))
                   (large-content (make-string 2500 #\b))
                   (res (offload-tool-result! "/tmp/badb-react-offload-test" "bash" large-content 2000 #:offload-hook custom-hook)))
              (test-assert "offload hook called" hook-called)
              (test-assert "contains custom hook pointer"
                           (string-contains res "[custom hook pointer for bash in"))))

;;;
;;; Seam-test fixture responses as plain JSON strings (no vector literals,
;;; so paren balance is trivially local).
;;;
(define %seam-tool-call-response
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Calling ping.\",\"tool_calls\":[{\"id\":\"call_seam\",\"type\":\"function\",\"function\":{\"name\":\"ping\",\"arguments\":\"{}\"}}]}}]}")

(define %seam-loop-response
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Looping...\",\"tool_calls\":[{\"id\":\"call_l\",\"type\":\"function\",\"function\":{\"name\":\"ping\",\"arguments\":\"{}\"}}]}}]}")

(define %seam-text-response
        "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Seam text answer.\"}}]}")

(test-group "react-intercept-hook"
            (let* ((reg (make-registry))
                   (exec-count 0)
                   (_ (registry-attach! reg "ping"
                                        (lambda () (set! exec-count (+ exec-count 1)) "pong")
                                        '((description . "Ping"))))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "seam-test"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (values (build-response #:code 200) %seam-tool-call-response)))
                   (session
                     (make-react-session client
                                         #:initial-messages '(((role . "user") (content . "call it")))
                                         #:reg reg
                                         #:max-iterations 5
                                         #:hooks (list (cons 'intercept-tool-call
                                                             (lambda (tc _sess)
                                                               (and (equal? (assoc-ref tc 'name) "ping")
                                                                    "already executed in turn 1 (seam test)")))))))
              (parameterize ((current-http-post mock-poster))
                            (call-with-values (lambda () (react-step! session))
                                              (lambda (status results)
                                                (test-equal "vetoed step still continues" 'continue status)
                                                (test-equal "vetoed tool never executes" 0 exec-count)
                                                (test-assert "tool role carries the structured ERROR envelope"
                                                             (string-contains (assoc-ref (cdr (car results)) 'content)
                                                                              "DuplicateToolCallException"))
                                                (test-assert "block reason embedded in the envelope"
                                                             (string-contains (assoc-ref (cdr (car results)) 'content)
                                                                              "seam test")))))))

(test-group "react-completion-hook"
            (let*
                ((client
                   (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "seam-test"))
                 (bodies '())
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! bodies (cons body bodies))
                            (values (build-response #:code 200) %seam-text-response)))
                 (session
                   (make-react-session client
                                       #:initial-messages
                                       '(((role . "user") (content . "seam test")))
                                       #:max-iterations
                                       3
                                       #:hooks
                                       (list
                                         (cons 'completion
                                               (lambda (base messages tools)
                                                 (call-with-values
                                                   (lambda ()
                                                     (base messages tools #:temperature 0.9))
                                                   (lambda (c r t)
                                                     (values c r t (list `((role . "user") (content . "pre-turn marker"))))))))))))
              (parameterize ((current-http-post mock-poster))
                            (call-with-values
                              (lambda ()
                                (react-step! session))
                              (lambda (status content)
                                (test-equal "completion hook drives the turn" 'completed status)
                                (test-equal
                                  "hook-set temperature reaches the wire"
                                  0.9
                                  (assoc-ref (json-string->scm (car bodies)) "temperature"))
                                (let ((msgs (react-session-messages session)))
                                  (test-equal
                                    "pre-turns persisted before the final assistant turn"
                                    3
                                    (length msgs))
                                  (test-equal "pre-turn message stored in order"
                                              "pre-turn marker"
                                              (assoc-ref (cadr msgs) 'content))
                                  (test-equal "final assistant turn last"
                                              "assistant"
                                              (assoc-ref (caddr msgs) 'role)))))))
            (test-group
              "react-post-turn-and-detector-ignores-blocked"
              (let*
                  ((client
                     (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                   (post-turn-count 0)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (values (build-response #:code 200) %seam-loop-response)))
                   (session
                     (make-react-session client
                                         #:initial-messages
                                         '(((role . "user") (content . "infinite loop")))
                                         #:max-iterations
                                         6
                                         #:loop-detector
                                         (make-loop-detector #:window 10 #:warn-after 2 #:halt-after 3)
                                         #:hooks
                                         (list
                                           (cons 'intercept-tool-call
                                                 (lambda (tc _sess)
                                                   "blocked duplicate (seam test)"))
                                           (cons 'post-turn
                                                 (lambda (_sess)
                                                   (set! post-turn-count (+ post-turn-count 1))))))))
                (parameterize ((current-http-post mock-poster))
                              (call-with-values
                                (lambda ()
                                  (react-run! session))
                                (lambda (verdict payload sess)
                                  (test-equal
                                    "blocked duplicates never trip the detector halt"
                                    'max-iterations-reached
                                    verdict)
                                  (test-equal "post-turn hook fires once per step" 6 post-turn-count)
                                  (test-assert
                                    "no detector warning injected for blocked calls"
                                    (not
                                      (any
                                        (lambda (m)
                                          (string-contains (or (assoc-ref m 'content) "") "[badb loop-detector]"))
                                        (react-session-messages sess)))))))))
            (test-group "react-multiple-post-turn-hooks"
                        (let*
                            ((reg (make-registry))
                             (_
                               (registry-attach! reg
                                                 "ping"
                                                 (lambda ()
                                                   "pong")
                                                 (quote ((description . "Ping")))))
                             (client
                               (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "looping-llm"))
                             (order (quote ()))
                             (mock-poster
                               (lambda* (uri #:key body headers streaming?)
                                        (values (build-response #:code 200)
                                                "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Calling.\",\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"ping\",\"arguments\":\"{}\"}}]}}]}")))
                             (session
                               (make-react-session client
                                                   #:messages
                                                   (quote (((role . "user") (content . "hi"))))
                                                   #:reg
                                                   reg
                                                   #:hooks
                                                   (list
                                                     (cons (quote post-turn)
                                                           (lambda (_sess)
                                                             (set! order (append order (list (quote first))))))
                                                     (cons (quote post-turn)
                                                           (lambda (_sess)
                                                             (set! order (append order (list (quote second))))))))))
                          (parameterize ((current-http-post mock-poster))
                                        (react-step! session)
                                        (test-equal
                                          "all post-turn hooks fire in alist order"
                                          (quote (first second))
                                          order)))))

;;;
;;; 13. Runtime reliability: premature-stop preservation
;;;
(test-group "react-partial-preservation"
            ;; completion-turn-content: thinking-only turns must never go blank
            (test-equal "content wins when present"
                        "solid answer"
                        (completion-turn-content "solid answer" "ignored trace"))
            (test-assert
              "thinking-only falls back to the rendered trace"
              (string-contains
                (completion-turn-content "" "Partial reasoning.")
                "Partial reasoning."))
            (test-assert
              "thinking-only fallback renders the think block"
              (string-contains (completion-turn-content "  " "Trace text.") "Trace text."))
            ;; commit-partial-step!: executed results kept, never-run calls answered
            (let*
                ((tc-a (list (cons 'name "read_file") (cons 'id "c1")))
                 (tc-b (list (cons 'name "bash") (cons 'id "c2")))
                 (executed
                   (list
                     (cons tc-a
                           `((role . "tool") (tool_call_id . "c1")
                             (name . "read_file")
                             (content . "FILE DATA")))))
                 (msgs
                   (list '((role . "user") (content . "task"))
                         `((role . "assistant")
                           (tool_calls .
                                       ,(list->vector
                                          (list
                                            `((id . "c1") (type . "function")
                                              (function . ((name . "read_file") (arguments . "{}"))))))))))
                 (session (make-react-session #:messages msgs)))
              (test-assert "tool-call partial turn committed"
                           (commit-partial-step! session
                                                 "partial thinking"
                                                 ""
                                                 (list tc-a tc-b)
                                                 '()
                                                 executed
                                                 "boom"))
              (let ((out (react-session-messages session)))
                (test-assert
                  "executed result preserved at its call id"
                  (any
                    (lambda (m)
                      (and (equal? (assoc-ref m 'tool_call_id) "c1")
                           (string-contains (assoc-ref m 'content) "FILE DATA")))
                    out))
                (test-assert
                  "never-run call answered by a synthetic abort observation"
                  (any
                    (lambda (m)
                      (and (equal? (assoc-ref m 'role) "tool")
                           (equal? (assoc-ref m 'tool_call_id) "c2")
                           (string-contains (assoc-ref m 'content) "Tool execution aborted")))
                    out))
                (test-assert
                  "assistant tool turn carried the emitted calls"
                  (any
                    (lambda (m)
                      (and (equal? (assoc-ref m 'role) "assistant") (assoc-ref m 'tool_calls)))
                    out)))
              (let*
                  ((think-session
                     (make-react-session #:messages '((role . "user") (content . "task"))))
                   (think-only?
                     (commit-partial-step! think-session "" "Orphan trace." '() '() '() "boom")))
                (test-assert
                  "thinking-only partial step commits the trace"
                  (and think-only?
                       (string-contains
                         (assoc-ref (car (reverse (react-session-messages think-session))) 'content)
                         "Orphan trace.")))
                (let*
                    ((blank-session
                       (make-react-session #:messages '((role . "user") (content . "task"))))
                     (blank? (commit-partial-step! blank-session "" "" '() '() '() "boom")))
                  (test-equal "an empty partial wastes no transcript space" #f blank?)))))

(test-group "react-progress-cell"
            ;; execute-step-tools streams completed (tc . msg) pairs into the progress
            ;; cell even when a later tool errors (tool errors become observations)
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "ok.tool"
                                        (lambda () "fine")
                                        '((description . "ok"))))
                   (_2 (registry-attach! reg "bad.tool"
                                         (lambda () (error "tool explosion"))
                                         '((description . "bad"))))
                   (tcs (list (list (cons 'name "ok_tool") (cons 'id "c1"))
                              (list (cons 'name "bad_tool") (cons 'id "c2"))))
                   (cell (cons '() #f)))
              (let ((results (execute-step-tools tcs reg #f #f #f #f #f #f #:progress-cell cell)))
                (test-equal "both results returned to the caller" 2 (length results))
                (test-equal "progress cell mirrors every completed pair" 2 (length (car cell)))
                (test-assert "exploding tool degraded into an error observation"
                             (string-contains (assoc-ref (cdr (cadr (reverse (car cell)))) 'content)
                                              "tool explosion")))))

(test-group "react-precommitted-turn-not-duplicated"
            ;; A hook error AFTER the step's turn was committed must not duplicate it:
            ;; the error path skips re-committing an already-landed turn.
            (let* ((reg (make-registry))
                   (_ (registry-attach! reg "ping" (lambda () "pong") '((description . "Ping"))))
                   (client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "hook-err"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (values (build-response #:code 200) "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Calling.\",\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"ping\",\"arguments\":\"{}\"}}]}}]}")))
                   (session
                     (make-react-session client
                                         #:initial-messages '(((role . "user") (content . "call")))
                                         #:reg reg
                                         #:max-iterations 5
                                         ;; repositories with a `json` import parse the plain
                                         ;; JSON-string body above just fine
                                         #:hooks (list (cons 'on-step
                                                             (lambda (iter phase)
                                                               (when (eq? phase 'tools-executed)
                                                                 (error "hook explosion after commit"))))))))
              (parameterize ((current-http-post mock-poster))
                            (call-with-values (lambda () (react-step! session))
                                              (lambda (status payload)
                                                (test-equal "commit-then-explode surfaces as error" 'error status)
                                                (let* ((msgs (react-session-messages session))
                                                       (matches (filter (lambda (m)
                                                                          (and (equal? (assoc-ref m 'role) "tool")
                                                                               (string-contains (assoc-ref m 'content) "pong")))
                                                                        msgs)))
                                                  (test-equal "committed tool result appears exactly once" 1 (length matches))
                                                  (test-assert "the committed assistant tool turn survives"
                                                               (any (lambda (m) (and (equal? (assoc-ref m 'role) "assistant") (assoc-ref m 'tool_calls)))
                                                                    msgs))))))))

(test-group "collect-available-tools-dedup"
            ;; Registry tools take precedence over MCP tools and extra-tools with the
            ;; same normalized name, matching execute-tool-call dispatch order.
            (let*
                ((reg (make-registry))
                 (_
                   (registry-attach! reg
                                     "find_symbol"
                                     (lambda ()
                                       "reg-impl")
                                     '((description . "Registry find_symbol"))))
                 (extra-dup
                   '((type . "function")
                     (function . ((name . "find_symbol") (description . "Extra find_symbol")))))
                 (extra-new
                   '((type . "function")
                     (function . ((name . "custom_extra") (description . "Custom extra")))))
                 (tools (collect-available-tools reg #f (list extra-dup extra-new)))
                 (find-specs
                   (filter
                     (lambda (t)
                       (equal? (tool-spec-name t) "find_symbol"))
                     tools))
                 (extra-specs
                   (filter
                     (lambda (t)
                       (equal? (tool-spec-name t) "custom_extra"))
                     tools)))
              (test-equal "find_symbol appears once" 1 (length find-specs))
              (test-equal
                "registry definition wins on collision"
                "Registry find_symbol"
                (tool-spec-description (car find-specs)))
              (test-equal "non-colliding extra tool preserved" 1 (length extra-specs))))

(test-group
  "assistant-tool-turn-preserves-extra-content"
  (let*
      ((reg (make-registry))
       (_
         (registry-attach! reg
                           "ping"
                           (lambda ()
                             "pong")
                           '((description . "Ping"))))
       (client
         (make-model-client #:endpoint
                            "http://127.0.0.1:10100"
                            #:model
                            "gemini-extra-test"))
       (turn-num 0)
       (second-body #f)
       (mock-poster
         (lambda* (uri #:key body headers streaming?)
                  (set! turn-num (+ turn-num 1))
                  (if (= turn-num 1)
                    (values (build-response #:code 200)
                            "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"ping\",\"arguments\":\"{}\"},\"extra_content\":{\"google\":{\"thought_signature\":\"sig789\"}}}]}}]}")
                    (begin (set! second-body body)
                           (values (build-response #:code 200)
                                   "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"done\"}}]}")))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "go")))
                             #:reg
                             reg
                             #:max-iterations
                             4)))
    (parameterize ((current-http-post mock-poster)) (react-run! session))
    (let*
        ((req2 (json-string->scm second-body))
         (msgs (assoc-ref req2 "messages"))
         (asst (vector-ref msgs 1))
         (tc0 (vector-ref (assoc-ref asst "tool_calls") 0))
         (ec (assoc-ref tc0 "extra_content")))
      (test-assert "assistant tool_calls entry preserves extra_content" (pair? ec))
      (test-equal
        "thought_signature reaches wire payload"
        "sig789"
        (assoc-ref (assoc-ref ec "google") "thought_signature")))))

(test-group "react-validation-and-429-resilience"
            (let*
                ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "m"))
                 (http-called? #f)
                 (poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! http-called? #t)
                            (values (build-response #:code 200) "{}")))
                 (session
                   (make-react-session client
                                       #:initial-messages
                                       '(((role . "user") (content . "hi"))
                                         ((role . "assistant") (content . "model turn"))))))
              (parameterize ((current-http-post poster))
                            (call-with-values
                              (lambda ()
                                (react-step! session))
                              (lambda (status payload)
                                (test-equal "malformed history returns 'error locally" 'error status)
                                (test-assert "no HTTP request made for malformed history" (not http-called?))
                                (test-assert
                                  "error mentions invalid-conversation-history"
                                  (string-contains payload "invalid-conversation-history"))))))
            (let*
                ((client (make-model-client #:endpoint "http://127.0.0.1:10100" #:model "m"))
                 (attempts 0)
                 (poster
                   (lambda* (uri #:key body headers streaming?)
                            (set! attempts (+ attempts 1))
                            (if (= attempts 1)
                              (values (build-response #:code 429)
                                      (open-input-string
                                        (scm->json-string
                                          #((("error" .
                                              (("code" . 429)
                                               ("message" . "Please retry in 1s.")
                                               ("details" .
                                                #((("@type" . "type.googleapis.com/google.rpc.RetryInfo") ("retryDelay" . "1s")))))))))))
                              (values (build-response #:code 200)
                                      (open-input-string
                                        (string-append "data: "
                                                       (scm->json-string '((choices . #(((delta . ((content . "Recovered!"))))))))
                                                       "

data: [DONE]
"))))))
                 (session
                   (make-react-session client
                                       #:initial-messages
                                       '(((role . "user") (content . "go"))))))
              (parameterize
                ((current-http-post poster)
                 (current-http-retry-sleeper
                   (lambda (_s)
                     #t)))
                (call-with-values
                  (lambda ()
                    (react-run! session))
                  (lambda (verdict content _sess)
                    (test-equal "react-run! recovers from transient 429" 'completed verdict)
                    (test-equal "recovered content matches" "Recovered!" content)
                    (test-equal "took 2 HTTP attempts" 2 attempts))))))

(test-group "react-structured-content"
            (let
                ((block-resp
                   (json-string->scm
                     "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"THINK\"},{\"type\":\"text\",\"text\":\"ANSWER\"}]}}]}"))
                 (trace-resp
                   (json-string->scm
                     "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"\",\"reasoning_content\":[{\"closed\":true,\"thinking\":[{\"text\":\"TRACE\"}]}]}}]}")))
              (call-with-values
                (lambda ()
                  (determine-step-content block-resp))
                (lambda (content reasoning)
                  (test-equal "block-array content decodes text blocks" "ANSWER" content)
                  (test-equal "block-array thinking decodes to reasoning" "THINK" reasoning)))
              (call-with-values
                (lambda ()
                  (determine-step-content trace-resp))
                (lambda (content reasoning)
                  (test-equal
                    "structured reasoning_content decodes to reasoning"
                    "TRACE"
                    reasoning)
                  (test-equal
                    "thinking-only response keeps think-block content fallback"
                    (reasoning-fallback-content "TRACE")
                    content)))))

(test-group
  "react-incomplete-completion-recovery"
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10101" #:model "m"))
       (attempts 0)
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! attempts (+ attempts 1))
                  (let
                      ((body-str
                         (if streaming?
                           (string-append "data: "
                                          (scm->json-string
                                            `((choices .
                                                       #(((delta .
                                                                 ((content .
                                                                           ,(if (= attempts 1)
                                                                              ""
                                                                              "Recovered empty")))))))))
                                          "\n\ndata: [DONE]\n")
                           (scm->json-string
                             `((choices .
                                        #(((message .
                                                    ((role . "assistant")
                                                     (content .
                                                              ,(if (<= attempts 2)
                                                                 ""
                                                                 "Recovered empty"))))))))))))
                    (values (build-response #:code 200)
                            (if streaming?
                              (open-input-string body-str)
                              body-str)))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "go"))))))
    (parameterize ((current-http-post poster))
                  (call-with-values
                    (lambda ()
                      (react-run! session))
                    (lambda (verdict content sess)
                      (test-equal "empty response retries to completion" 'completed verdict)
                      (test-equal "empty response recovered content" "Recovered empty" content)
                      (test-assert
                        "no blank assistant turn left in session history"
                        (not
                          (any
                            (lambda (m)
                              (and (equal? (assoc-ref m 'role) "assistant")
                                   (string-null? (string-trim-both (or (assoc-ref m 'content) "")))))
                            (react-session-messages sess))))))))
  ;; 2. finish_reason: length auto-continues
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10102" #:model "m"))
       (attempts 0)
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! attempts (+ attempts 1))
                  (let
                      ((sse
                         (if (= attempts 1)
                           (string-append "data: "
                                          (scm->json-string '((choices . #(((delta . ((content . "Part 1"))))))))
                                          "\n\n"
                                          "data: "
                                          (scm->json-string '((choices . #(((delta . ()) (finish_reason . "length"))))))
                                          "\n\n"
                                          "data: [DONE]\n")
                           (string-append "data: "
                                          (scm->json-string '((choices . #(((delta . ((content . "Part 2"))))))))
                                          "\n\n"
                                          "data: "
                                          (scm->json-string '((choices . #(((delta . ()) (finish_reason . "stop"))))))
                                          "\n\n"
                                          "data: [DONE]\n"))))
                    (values (build-response #:code 200) (open-input-string sse)))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "go"))))))
    (parameterize ((current-http-post poster))
                  (call-with-values
                    (lambda ()
                      (react-run! session))
                    (lambda (verdict content _sess)
                      (test-equal "finish_reason length auto-continues" 'completed verdict)
                      (test-equal "finish_reason length reaches Part 2" "Part 2" content)
                      (test-equal "finish_reason length took 2 attempts" 2 attempts)))))
  ;; 3. Reasoning-only turn auto-continues
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10103" #:model "m"))
       (attempts 0)
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! attempts (+ attempts 1))
                  (let
                      ((sse
                         (if (= attempts 1)
                           (string-append "data: "
                                          (scm->json-string
                                            '((choices . #(((delta . ((reasoning_content . "Thinking..."))))))))
                                          "\n\n"
                                          "data: "
                                          (scm->json-string '((choices . #(((delta . ()) (finish_reason . "stop"))))))
                                          "\n\n"
                                          "data: [DONE]\n")
                           (string-append "data: "
                                          (scm->json-string '((choices . #(((delta . ((content . "Final answer"))))))))
                                          "\n\n"
                                          "data: [DONE]\n"))))
                    (values (build-response #:code 200) (open-input-string sse)))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "go"))))))
    (parameterize ((current-http-post poster))
                  (call-with-values
                    (lambda ()
                      (react-run! session))
                    (lambda (verdict content _sess)
                      (test-equal "reasoning-only turn auto-continues" 'completed verdict)
                      (test-equal "reasoning-only reaches final answer" "Final answer" content)
                      (test-equal "reasoning-only took 2 attempts" 2 attempts)))))
  ;; 4. Trailing-colon stalled turn auto-continues
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10104" #:model "m"))
       (attempts 0)
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! attempts (+ attempts 1))
                  (let
                      ((sse
                         (if (= attempts 1)
                           (string-append "data: "
                                          (scm->json-string
                                            '((choices . #(((delta . ((content . "Now let me check the tests:"))))))))
                                          "\n\n"
                                          "data: [DONE]\n")
                           (string-append "data: "
                                          (scm->json-string '((choices . #(((delta . ((content . "All tests pass."))))))))
                                          "\n\n"
                                          "data: [DONE]\n"))))
                    (values (build-response #:code 200) (open-input-string sse)))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "go"))))))
    (parameterize ((current-http-post poster))
                  (call-with-values
                    (lambda ()
                      (react-run! session))
                    (lambda (verdict content _sess)
                      (test-equal "trailing-colon turn auto-continues" 'completed verdict)
                      (test-equal "trailing-colon reaches completion" "All tests pass." content)
                      (test-equal "trailing-colon took 2 attempts" 2 attempts))))))

(test-group "investigate-offload-threshold"
            (let*
                ((tmp-dir (mkdtemp "/tmp/badb-react-inv-offload-XXXXXX"))
                 (summary-5500 (make-string 5500 #\a))
                 (huge-12000 (make-string 12000 #\b)))
              (test-equal
                "investigate ~5.5KB summary stays inline at 2KB base threshold"
                summary-5500
                (offload-tool-result! tmp-dir "investigate" summary-5500 2000))
              (test-assert
                "investigate >10KB output is still offloaded"
                (string-contains
                  (offload-tool-result! tmp-dir "investigate" huge-12000 2000)
                  "Full output offloaded"))
              (test-assert
                "regular tool ~5.5KB is still offloaded"
                (string-contains
                  (offload-tool-result! tmp-dir "bash" summary-5500 2000)
                  "Full output offloaded"))
              (system* "rm" "-rf" tmp-dir)))

(test-group
  "react-truncated-reasoning-mitigation"
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10105" #:model "m"))
       (attempts 0)
       (seen-bodies '())
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! attempts (+ attempts 1))
                  (set! seen-bodies (cons body seen-bodies))
                  (let
                      ((sse
                         (if (= attempts 1)
                           (string-append "data: "
                                          (scm->json-string
                                            '((choices . #(((delta . ((reasoning_content . "Deeply pondering..."))))))))
                                          "\n\n"
                                          "data: "
                                          (scm->json-string '((choices . #(((delta . ()) (finish_reason . "length"))))))
                                          "\n\n"
                                          "data: [DONE]\n")
                           (string-append "data: "
                                          (scm->json-string '((choices . #(((delta . ((content . "Done now"))))))))
                                          "\n\n"
                                          "data: "
                                          (scm->json-string '((choices . #(((delta . ()) (finish_reason . "stop"))))))
                                          "\n\n"
                                          "data: [DONE]\n"))))
                    (values (build-response #:code 200) (open-input-string sse)))))
       (session
         (make-react-session client
                             #:initial-messages
                             '(((role . "user") (content . "solve"))))))
    (parameterize ((current-http-post poster))
                  (call-with-values
                    (lambda ()
                      (react-run! session))
                    (lambda (verdict content _sess)
                      (test-equal
                        "truncated-reasoning auto-continues to completion"
                        'completed
                        verdict)
                      (test-equal "truncated-reasoning reaches final answer" "Done now" content)
                      (test-equal "truncated-reasoning took 2 attempts" 2 attempts)
                      (test-assert
                        "retry nudge instructs concise reasoning instead of generic continue"
                        (string-contains (car seen-bodies) "Keep internal reasoning brief"))))))
  (let*
      ((client (make-model-client #:endpoint "http://127.0.0.1:10106" #:model "m"))
       (seen-body #f)
       (poster
         (lambda* (uri #:key body headers streaming?)
                  (set! seen-body body)
                  (values (build-response #:code 200)
                          (open-input-string
                            (string-append "data: "
                                           (scm->json-string '((choices . #(((delta . ((content . "OK"))))))))
                                           "\n\n"
                                           "data: [DONE]\n")))))
       (compactor
         (make-context-compactor #:max-tokens 200 #:reserve-tokens 50 #:watermark 10.0))
       (big-msg (make-string 540 #\a))
       (session
         (make-react-session client
                             #:compactor
                             compactor
                             #:initial-messages
                             `(((role . "user") (content . ,big-msg))))))
    (parameterize ((current-http-post poster))
                  (react-step! session)
                  (test-assert
                    "approaching token limit appends budget notice to outbound request"
                    (and (string? seen-body)
                         (string-contains seen-body "Budget notice: context/output tokens are tight"))))))

(spec-end)
(spec-exit)
