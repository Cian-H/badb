;;; badb — Autonomous ReAct Tool-Calling Engine
;;;
;;; Implements the multi-turn Thought -> Action -> Observation -> Thought
;;; execution loop. Dynamically inspects available tools across both the
;;; kernel registry and active MCP servers, parses tool calls from both
;;; native API schemas and embedded text/XML formats, enforces guardrails,
;;; logs execution provenance to the journal, and drives agent tasks to completion.

(define-module (geasa runtimes-react plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model openai)
               #:use-module
               (geasa runtimes-context plugin)
               #:use-module
               (badb kernel registry)
               #:use-module
               (badb kernel journal)
               #:use-module
               (geasa capabilities-mcp plugin)
               #:use-module
               (ice-9 format)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-9)
               #:use-module
               (uuid generate)
               #:use-module
               (uuid utils)
               #:re-export
               (validate-conversation-messages repair-conversation-messages)
               #:export
               (<react-session> <steering-queue>
                                <react-agent>
                                make-react-agent
                                react-agent?
                                react-step
                                react-run
                                make-react-session
                                react-session?
                                current-react-session
                                react-session-messages
                                react-session-status
                                react-session-iteration
                                react-session-max-iterations
                                react-session-client
                                react-session-reg
                                react-session-mcp-mgr
                                react-session-jrn
                                react-session-mgr
                                react-session-hooks
                                react-session-steering-queue
                                react-session-max-tokens
                                react-session-compactor
                                react-session-loop-detector
                                react-session-result-offload-dir
                                react-session-result-offload-chars
                                react-session-recitation?
                                react-session-deferred-tools?
                                react-session-core-tool-names
                                react-session-active-tools
                                react-session-offload-hook
                                set-react-session-messages!
                                set-react-session-status!
                                set-react-session-iteration!
                                set-react-session-max-tokens!
                                set-react-session-compactor!
                                set-react-session-steering-queue!
                                set-react-session-deferred-tools?!
                                set-react-session-core-tool-names!
                                set-react-session-active-tools!
                                set-react-session-offload-hook!
                                make-steering-queue
                                steering-queue?
                                steering-push!
                                steering-drain!
                                steering-empty?
                                steering-count
                                steering-has-interrupt?
                                collect-available-tools
                                partition-tools-for-step
                                tool-spec-name
                                tool-spec-description
                                tool-spec-entry-alist
                                %default-core-tools
                                registry-feature->tool-spec
                                mcp-tool->tool-spec
                                sanitize-tool-parameters
                                offload-tool-result!
                                react-recitation-text
                                parse-tool-calls
                                determine-step-content
                                reasoning-fallback-content
                                stream-model-completion
                                execute-step-tools
                                parse-xml-tool-calls
                                execute-tool-call
                                %duplicate-blocked-marker
                                blocked-tool-payload
                                session-intercept-tool-call
                                tool-result-blocked?
                                tool-result-blocked-payload?
                                aborted-tool-msg
                                completion-turn-content
                                commit-partial-step!
                                make-loop-detector
                                loop-detector?
                                loop-detector-window
                                loop-detector-warn-after
                                loop-detector-halt-after
                                loop-detector-exploratory-turns
                                set-loop-detector-exploratory-turns!
                                tool-call-signature
                                loop-detector-observe!
                                detect-step-loops!
                                react-step!
                                react-run!))

;;;
;;; Tool Schema Translators
;;;
(define (normalize-tool-name str)
        "Convert dots and dashes to underscores for strict tool name compatibility."
        (string-map (lambda (c) (if (or (char=? c #\.) (char=? c #\-)) #\_ c)) str))

(define (denormalize-tool-name str)
        "Return candidate feature IDs for STR (e.g. math_mul -> '(\"math_mul\" \"math.mul\" \"math-mul\"))."
        (let ((dots (string-map (lambda (c) (if (char=? c #\_) #\. c)) str))
              (dashes (string-map (lambda (c) (if (char=? c #\_) #\- c)) str)))
          (delete-duplicates (list str dots dashes))))

(define (lookup-registry-entry reg name lookup-fn)
        "Look up an entry in REG with LOOKUP-FN using the exact name or a
denormalized variant (dots/dashes for underscores)."
        (if reg
          (let loop
            ((candidates (denormalize-tool-name name)))
            (if (null? candidates)
              #f
              (or (lookup-fn reg (car candidates)) (loop (cdr candidates)))))
          #f))

(define (lookup-registry-feature reg name)
        "Look up procedure in REG using exact name or denormalized variants."
        (lookup-registry-entry reg name registry-lookup))

(define (lookup-registry-metadata reg name)
        "Look up metadata alist in REG using exact name or denormalized variants."
        (lookup-registry-entry reg name registry-metadata))

(define %empty-tool-parameters
        '((type . "object")
          (properties . ())
          (required . #())))

(define (sanitize-tool-parameters params)
        "Ensure PARAMS conforms to strict JSON Schema object specification.
If 'properties' is missing from an object schema, inject an empty properties alist."
        (let*
            ((p
               (if (and (list? params) (pair? params))
                 params
                 %empty-tool-parameters))
             (has-type? (or (assoc-ref p "type") (assoc-ref p 'type)))
             (with-type
               (if has-type?
                 p
                 (cons '(type . "object") p)))
             (has-props?
               (or (assoc-ref with-type "properties") (assoc-ref with-type 'properties))))
          (if has-props?
            with-type
            (cons '(properties . ()) with-type))))

(define (tool-spec-entry-alist t)
        "Extract the inner tool entry alist, whether wrapped in function or flat."
        (let ((fn (or (assoc-ref t 'function) (assoc-ref t "function"))))
          (if (pair? fn) fn t)))

(define (tool-spec-name t)
        "Extract the tool name from either a function wrapper or flat alist."
        (let* ((entry (tool-spec-entry-alist t))
               (name (or (prop-ref entry 'name) (prop-ref t 'name) "")))
          (if (symbol? name) (symbol->string name) name)))

(define (tool-spec-description t)
        "Extract the tool description from either a function wrapper or flat alist."
        (let* ((entry (tool-spec-entry-alist t))
               (desc (or (prop-ref entry 'description) (prop-ref t 'description) "")))
          (if (string? desc) desc (format #f "~a" desc))))

(define (registry-feature->tool-spec feature)
        "Convert a kernel registry feature entry into an OpenAI-compatible tool spec."
        (let*
            ((id (assoc-ref feature 'id))
             (id-str (ensure-string id))
             (meta (or (assoc-ref feature 'metadata) '()))
             (desc
               (or (assoc-ref meta 'description)
                   (assoc-ref meta "description")
                   (format #f "Kernel feature: ~a" id-str)))
             (params
               (sanitize-tool-parameters
                 (or (assoc-ref meta 'parameters)
                     (assoc-ref meta "parameters")
                     %empty-tool-parameters)))
             (defer? (or (assoc-ref meta '_badb_defer) (assoc-ref meta "_badb_defer") #f))
             (category (or (assoc-ref meta 'category) (assoc-ref meta "category") #f)))
          `((type . "function")
            (function .
                      ((name . ,(normalize-tool-name id-str))
                       (description . ,desc)
                       (parameters . ,params)
                       (_badb_source . "registry")
                       (_badb_original_id . ,id-str)
                       ,@(if defer?
                           `((_badb_defer . ,defer?))
                           '())
                       ,@(if category
                           `((category . ,category))
                           '()))))))

(define (mcp-tool->tool-spec tool)
        "Convert an MCP discovered tool entry into an OpenAI-compatible tool spec."
        (let*
            ((name (or (assoc-ref tool "name") (assoc-ref tool 'name)))
             (server (or (assoc-ref tool 'server) (assoc-ref tool "server") "unknown"))
             (desc (or (assoc-ref tool "description") (assoc-ref tool 'description) ""))
             (annotations (or (assoc-ref tool "annotations") (assoc-ref tool 'annotations)))
             (ui-meta (mcp-tool-ui-metadata tool))
             (schema
               (sanitize-tool-parameters
                 (or (assoc-ref tool "inputSchema")
                     (assoc-ref tool 'inputSchema)
                     %empty-tool-parameters))))
          `((type . "function")
            (function .
                      ((name . ,(normalize-tool-name name))
                       (description . ,desc)
                       (parameters . ,schema)
                       (_badb_source . "mcp")
                       (_badb_server . ,server)
                       (_badb_original_id . ,name)
                       ,@(if annotations
                           `((_badb_annotations . ,annotations))
                           '())
                       ,@(if ui-meta
                           `((_badb_ui . ,ui-meta))
                           '()))))))

(define*
  (collect-available-tools reg mcp-mgr #:optional (extra-tools '()))
  "Collect tools from REG, MCP-MGR, and EXTRA-TOOLS, deduplicated by name (first wins)."
  (let*
      ((reg-features
         (if reg
           (registry-list reg)
           '()))
       (reg-tools (map registry-feature->tool-spec reg-features))
       (mcp-tools
         (if mcp-mgr
           (map mcp-tool->tool-spec (mcp-manager-list-tools mcp-mgr))
           '()))
       (seen (make-hash-table)))
    (filter
      (lambda (t)
        (let ((name (tool-spec-name t)))
          (cond
            ((or (not (string? name)) (string-null? name)) #t)
            ((hash-ref seen name) #f)
            (else (hash-set! seen name #t) #t))))
      (append reg-tools mcp-tools extra-tools))))

;;;
;;; Tool Call Parsing (Native API and Text/XML Fallback)
;;;
(define (parse-xml-tool-calls text)
        "Extract tool calls formatted as <tool_call>{...}</tool_call> from text."
        (if (non-empty-string? text)
          (let loop
            ((remaining text) (calls '()) (call-counter 0))
            (let
                ((start-tag (string-contains remaining "<tool_call>")))
              (if start-tag
                (let*
                    ((after-start (substring remaining (+ start-tag (string-length "<tool_call>"))))
                     (end-tag (string-contains after-start "</tool_call>")))
                  (if end-tag
                    (let*
                        ((json-str (string-trim-both (substring after-start 0 end-tag)))
                         (rest (substring after-start (+ end-tag (string-length "</tool_call>"))))
                         (parsed (safe-json-parse json-str #f))
                         (raw-name (and (pair? parsed) (prop-ref parsed 'name))))
                      (if raw-name
                        (let*
                            ((raw-args (or (prop-ref parsed 'arguments) '()))
                             (args (safe-json-parse raw-args raw-args))
                             (call-id (format #f "call_xml_~a" (+ call-counter 1)))
                             (tool-call `((id . ,call-id) (name . ,raw-name) (arguments . ,args))))
                          (loop rest (cons tool-call calls) (+ call-counter 1)))
                        (loop rest calls call-counter)))
                    (reverse calls)))
                (reverse calls))))
          '()))

(define (reasoning-fallback-content reasoning)
        "Render REASONING as step content for models that answer only in the
reasoning trace, matching determine-step-content's fallback policy:
the reasoning wrapped in a closed think block, then a plain note."
        (format #f "<think>~a</think>\n(Response provided in model reasoning trace)" reasoning))

(define-record-type <steering-queue>
                    (%make-steering-queue entries)
                    steering-queue?
                    (entries steering-queue-entries set-steering-queue-entries!))

(define (make-steering-queue)
        "Create a new empty mutable steering queue."
        (%make-steering-queue '()))

(define (steering-push! queue entry)
        "Push ENTRY onto the tail of QUEUE.
ENTRY is either a steering instruction string or the symbol 'interrupt."
        (set-steering-queue-entries! queue (cons entry (steering-queue-entries queue))))

(define (steering-drain! queue)
        "Return all queued entries in FIFO order and empty QUEUE."
        (let ((entries (reverse (steering-queue-entries queue))))
          (set-steering-queue-entries! queue '())
          entries))

(define (steering-empty? queue)
        "Return #t if QUEUE currently holds no entries."
        (null? (steering-queue-entries queue)))

(define (steering-count queue)
        "Return the number of entries currently held in QUEUE."
        (length (steering-queue-entries queue)))

(define (steering-has-interrupt? queue)
        "Return #t if QUEUE currently contains an 'interrupt symbol."
        (and (steering-queue? queue)
             (memq 'interrupt (steering-queue-entries queue))
             #t))

(define*
  (stream-model-completion client
                           messages
                           tools
                           max-tokens
                           on-delta
                           #:key
                           (steering-queue #f)
                           (temperature 0.7)
                           (tool-choice #f)
                           (should-interrupt? #f)
                           (on-wait #f))
  "Run one streamed chat completion for the ReAct loop: accumulate content
and reasoning deltas and assemble streamed tool-call fragments
(merge-tool-call-fragment), invoking (ON-DELTA payload type) for every
chunk - guarded, so a throwing ON-DELTA never aborts the stream. Return
(values content reasoning tool-calls) in the same shapes as the
non-streaming path (finalize-tool-call-fragments matches
parse-single-tool-call). When the endpoint ignored streaming and
delivered nothing, fall back to a single model-complete call. Structured
(block-array/trace) content and reasoning decode to text, and a non-stop
finish_reason annotates truncated content so the cut is visible instead
of silent."
  (let
      ((content-chunks '()) (reasoning-chunks '())
       (frag-acc #f)
       (complete-result #f)
       (interrupted? #f)
       (finish-reason #f))
    (model-stream client
                  messages
                  (lambda (payload . type-opt)
                    (let
                        ((type
                           (if (pair? type-opt)
                             (car type-opt)
                             'content))
                         (int?
                           (and (steering-queue? steering-queue) (steering-has-interrupt? steering-queue))))
                      (if int?
                        (begin (set! interrupted? #t) (set! frag-acc #f) 'stop)
                        (begin
                          (case type
                            ((thought)
                              (when (string? payload) (set! reasoning-chunks (cons payload reasoning-chunks))))
                            ((content)
                              (when (string? payload) (set! content-chunks (cons payload content-chunks))))
                            ((tool-call) (set! frag-acc (merge-tool-call-fragment frag-acc payload)))
                            ((finish)
                              (when
                                  (and (string? payload) (not (string-null? payload)))
                                (set! finish-reason payload)))
                            ((complete-json)
                              (let ((usage (extract-usage payload)))
                                (when (and usage (procedure? on-delta)) (ignore-errors (on-delta usage 'usage))))
                              (let ((fr (extract-finish-reason payload))) (when fr (set! finish-reason fr)))
                              (receive (c r)
                                       (determine-step-content payload)
                                       (set! complete-result (list c r (parse-tool-calls payload c)))))
                            (else #f))
                          (if (procedure? on-delta)
                            (let
                                ((res
                                   (catch #t
                                     (lambda ()
                                       (on-delta payload type))
                                     (lambda _
                                       (catch #t
                                         (lambda ()
                                           (on-delta payload))
                                         (lambda _
                                           #f))))))
                              (if (eq? res 'stop)
                                'stop
                                #t))
                            #t)))))
                  #:tools
                  tools
                  #:max-tokens
                  max-tokens
                  #:temperature
                  temperature
                  #:tool-choice
                  tool-choice
                  #:should-interrupt?
                  should-interrupt?
                  #:on-wait
                  on-wait)
    (let*
        ((content (string-concatenate (reverse content-chunks)))
         (reasoning (string-concatenate (reverse reasoning-chunks)))
         (annotate-truncated
           (lambda (c)
             (if
                 (and finish-reason
                      (not (string=? finish-reason "stop"))
                      (not (string=? finish-reason "tool_calls"))
                      (non-empty-string? c))
               (string-append c
                              "\n\n[Response truncated by the endpoint (finish_reason: "
                              finish-reason
                              "). Type 'Continue' to resume.]")
               c))))
      (if
          (or interrupted?
              (and (steering-has-interrupt? steering-queue)
                   (string-null? (string-trim-both content))))
        (values content reasoning '())
        (if complete-result
          (apply values
                 (cons (annotate-truncated (car complete-result)) (cdr complete-result)))
          (if
              (and (string-null? (string-trim-both content))
                   (string-null? (string-trim-both reasoning))
                   (not (pair? frag-acc)))
            (let
                ((raw-resp
                   (model-complete client
                                   messages
                                   #:tools
                                   tools
                                   #:max-tokens
                                   max-tokens
                                   #:temperature
                                   temperature
                                   #:tool-choice
                                   tool-choice
                                   #:raw?
                                   #t)))
              (let ((usage (extract-usage raw-resp)))
                (when (and usage (procedure? on-delta)) (ignore-errors (on-delta usage 'usage))))
              (let ((fr (extract-finish-reason raw-resp))) (when fr (set! finish-reason fr)))
              (receive (fb-content fb-reasoning)
                       (determine-step-content raw-resp)
                       (values (annotate-truncated fb-content)
                               fb-reasoning
                               (parse-tool-calls raw-resp fb-content))))
            (let
                ((native-calls (finalize-tool-call-fragments frag-acc))
                 (final-content
                   (cond
                     ((not (string-null? (string-trim-both content))) content)
                     ((non-empty-string? reasoning) (reasoning-fallback-content reasoning))
                     (else ""))))
              (values (annotate-truncated final-content)
                      reasoning
                      (if (pair? native-calls)
                        native-calls
                        (parse-xml-tool-calls content))))))))))

(define (parse-tool-calls raw-response content-text)
        "Extract tool calls from RAW-RESPONSE (native OpenAI format) or CONTENT-TEXT (XML tags)."
        (let ((native-calls (extract-chat-tool-calls raw-response)))
          (if (and (pair? native-calls) (not (null? native-calls)))
            native-calls
            (parse-xml-tool-calls content-text))))

;;;
;;; Tool Execution & Guardrail Enforcement
;;;
(define (log-tool-execution! jrn name args status extra-alist)
        "Log tool execution outcome to journal JRN if valid."
        (safe-journal-append! jrn
                              `((feature-id . ,name)
                                (checkpoint . ,(format #f "tool:~a" name))
                                (status . ,status)
                                (arguments . ,args)
                                ,@extra-alist)))

(define
  (invoke-registry-procedure impl meta args)
  "Invoke registry IMPL with ARGS, adapting alist arguments to schema properties if available.
The alist fallback after a positional apply runs ONLY for pre-body dispatch
errors (wrong-number-of-args / wrong-type-arg raised by apply itself, before
IMPL's body starts); any error raised from inside IMPL is rethrown, so a
mutating tool that partially executed and then threw is never run twice."
  (if
      (and (pair? meta)
           (or (assoc-ref meta '_badb_alist_args) (assoc-ref meta "_badb_alist_args")))
    (impl args)
    (cond
      ((null? args) (impl))
      ((and (pair? args) (pair? (car args)))
        (catch #t
          (lambda ()
            (let*
                ((params
                   (and meta (or (assoc-ref meta 'parameters) (assoc-ref meta "parameters"))))
                 (props
                   (and (pair? params)
                        (or (assoc-ref params 'properties) (assoc-ref params "properties"))))
                 (ordered-keys
                   (and (pair? props)
                        (map
                          (lambda (p)
                            (ensure-string (car p)))
                          props))))
              (if (and ordered-keys (pair? ordered-keys))
                (let
                    ((ordered-vals
                       (map
                         (lambda (k)
                           (or (assoc-ref args k) (assoc-ref args (string->symbol k))))
                         ordered-keys)))
                  (apply impl ordered-vals))
                (apply impl (map cdr args)))))
          (lambda (k . a)
            (if
                (memq k '(wrong-number-of-args wrong-type-arg))
              (impl args)
              (apply throw k a)))))
      ((list? args) (apply impl args))
      (else (impl args)))))

(define*
  (execute-tool-call tool-call
                     reg
                     mcp-mgr
                     #:key
                     (jrn #f)
                     (mgr #f)
                     (guardrail #f)
                     (pre-tool-hook #f)
                     (post-tool-hook #f))
  "Execute a single TOOL-CALL alist. Runs PRE-TOOL-HOOK, checks GUARDRAIL,
dispatches to REGISTRY or MCP-MGR, runs POST-TOOL-HOOK, logs execution
provenance to JRN, and returns (values result is-error?)."
  (let*
      ((raw-name (prop-ref tool-call 'name))
       (raw-args (or (prop-ref tool-call 'arguments) '()))
       (pre-res
         (if (procedure? pre-tool-hook)
           (catch #t
             (lambda ()
               (pre-tool-hook raw-name raw-args))
             (lambda _
               #f))
           #f))
       (pre-deny (and (pair? pre-res) (eq? (car pre-res) 'deny) (cdr pre-res)))
       (name
         (if (and (pair? pre-res) (string? (car pre-res)))
           (car pre-res)
           raw-name))
       (args
         (if (and (pair? pre-res) (string? (car pre-res)))
           (cdr pre-res)
           raw-args))
       (permission
         (if pre-deny
           (cons 'deny pre-deny)
           (if (procedure? guardrail)
             (catch #t
               (lambda ()
                 (guardrail name args))
               (lambda (k . a)
                 (cons 'deny (format #f "Guardrail exception (~a): ~s" k a))))
             #t)))
       (apply-post
         (lambda (res err?)
           (if (procedure? post-tool-hook)
             (catch #t
               (lambda ()
                 (post-tool-hook name args res err?))
               (lambda _
                 res))
             res))))
    (cond
      ((or (eq? permission #f) (eq? permission 'deny))
        (let
            ((out
               `((error .
                        ,(format #f "Permission denied for tool '~a' by guardrail policy" name)))))
          (values (apply-post out #t) #t)))
      ((and (pair? permission) (eq? (car permission) 'deny))
        (let ((out `((error . ,(cdr permission))))) (values (apply-post out #t) #t)))
      (else
        (catch #t
          (lambda ()
            (let*
                ((mcp-err? #f)
                 (raw-res
                   (cond
                     ((and reg (lookup-registry-feature reg name)) =>
                                                                   (lambda (impl)
                                                                     (if (procedure? impl)
                                                                       (let ((meta (lookup-registry-metadata reg name)))
                                                                         (invoke-registry-procedure impl meta args))
                                                                       (error "Registry entry is not a procedure" name))))
                     ((and mcp-mgr
                           (find
                             (lambda (t)
                               (let ((tname (prop-ref t 'name)))
                                 (or (string=? tname name) (string=? (normalize-tool-name tname) name))))
                             (mcp-manager-list-tools mcp-mgr)))
                       =>
                       (lambda (matched)
                         (let
                             ((full (mcp-manager-call-tool-result mcp-mgr (prop-ref matched 'name) args)))
                           (when
                               (and (list? full)
                                    (eq? (or (assoc-ref full "isError") (assq-ref full 'isError)) #t))
                             (set! mcp-err? #t))
                           (mcp-format-tool-result full))))
                     (else
                       (error (format #f "Tool '~a' not found in registry or active MCP servers" name)))))
                 (res (apply-post raw-res mcp-err?)))
              (log-tool-execution! jrn
                                   name
                                   args
                                   (if mcp-err?
                                     "error"
                                     "success")
                                   `((result-summary . ,(object->string res))))
              (values res mcp-err?)))
          (lambda (key . err-args)
            (let*
                ((err-msg (format #f "Execution of tool '~a' failed (~a): ~s" name key err-args))
                 (out (apply-post `((error . ,err-msg)) #t)))
              (log-tool-execution! jrn name args "error" `((error . ,err-msg)))
              (values out #t))))))))

;;;
;;; Steering Queue
;;;
;;;
;;; Loop Detector & Thrash Circuit Breaker (opt-in)
;;;
;;; Amnesia-induced tool loops — a model re-issuing the identical tool
;;; call dozens of times after context eviction dropped its own earlier
;;; observations — are the failure mode observed in the first dogfood
;;; round: a session burned 400+ turns re-reading one 4-line file
;;; slice without ever converging. The detector observes executed
;;; tool-call signatures; a repeated signature crosses the warn
;;; threshold once (injecting a corrective user message into the
;;; session) and the halt threshold afterwards (stopping the run).
;;; Additionally, the detector counts consecutive exploratory turns
;;; (searching without writing code or running tests) and injects a
;;; progress checkpoint prompt on the 3rd turn.
(define current-react-session (make-parameter #f))

(define %mutation-tool-names
        '("write_file" "edit_file"
          "edit_lines"
          "replace_symbol_body"
          "ast_modify"
          "ast_remove"
          "ast_relocate"
          "ast_rename"
          "ast_replace_pattern"
          "ast_extract_variable"
          "ast_extract_function"
          "commit_workspace"
          "workspace_create_file"
          "workspace_merge"
          "run_tests"
          "checkpoint_create"
          "checkpoint_rollback"
          "spec.synthesize"
          "spec_synthesize"
          "spec.lock"
          "spec_lock"))

(define %progress-bash-markers
        '("git add" "git commit"
          "git reset"
          "git tag"
          "git checkout"
          "git switch"
          "git rebase"
          "git cherry-pick"
          "git merge"
          "git stash"
          "scripts/commit-feature"
          "scripts/test"
          "scripts/verify-geasa"
          "scripts/format-scheme"
          "badb geis"))

(define (bash-progress-call? tc)
        "Return #t when TC is a bash/execute_command call performing git state,
formatting, or test/verification work rather than passive exploration."
        (let
            ((name (or (assoc-ref tc 'name) (assoc-ref tc "name") "")))
          (and (member name '("bash" "execute_command"))
               (let*
                   ((args (or (assoc-ref tc 'arguments) (assoc-ref tc "arguments")))
                    (cmd
                      (cond
                        ((string? args) args)
                        ((pair? args) (or (assoc-ref args 'command) (assoc-ref args "command") ""))
                        (else ""))))
                 (and (string? cmd)
                      (any
                        (lambda (m)
                          (string-contains cmd m))
                        %progress-bash-markers)
                      #t)))))

(define (mutation-tool-call? tc)
        "Return #t when TC mutates workspace state or runs git/test/format progress commands."
        (let
            ((name (or (assoc-ref tc 'name) (assoc-ref tc "name") "")))
          (or (and (member name %mutation-tool-names) #t) (bash-progress-call? tc))))

(define-record-type <loop-detector>
                    (%make-loop-detector window
                                         warn-after
                                         halt-after
                                         history
                                         warned
                                         exploratory-turns
                                         has-mutated?)
                    loop-detector?
                    (window loop-detector-window)
                    (warn-after loop-detector-warn-after)
                    (halt-after loop-detector-halt-after)
                    (history loop-detector-history set-loop-detector-history!)
                    (warned loop-detector-warned set-loop-detector-warned!)
                    (exploratory-turns
                      loop-detector-exploratory-turns
                      set-loop-detector-exploratory-turns!)
                    (has-mutated? loop-detector-has-mutated? set-loop-detector-has-mutated?!))

(define*
  (make-loop-detector #:key (window 12) (warn-after 3) (halt-after 5))
  "Create a loop detector watching the last WINDOW executed tool calls,
warning on the first signature repeated WARN-AFTER times and halting on
HALT-AFTER repeats."
  (%make-loop-detector window warn-after halt-after '() '() 0 #f))

(define (tool-call-signature tc)
        "Return a canonical identity string for TOOL-CALL: name plus a
sorted rendering of its arguments, so argument order never changes the
identity."
        (let* ((name (or (assoc-ref tc 'name) ""))
               (raw-args (or (assoc-ref tc 'arguments) '()))
               (args (if (list? raw-args)
                       (map cdr
                            (sort (map (lambda (x) (cons (format #f "~s" x) x)) raw-args)
                                  (lambda (a b) (string<=? (car a) (car b)))))
                       raw-args)))
          (format #f "~a|~s" name args)))

(define (loop-detector-observe! det sig)
        "Record SIG in DET's rolling history. Return (verdict . count):
'ok for fresh signatures, '(warn . count) on the first threshold
crossing (the signature is marked warned, subsequent equal counts stay
'ok), and '(halt . count) once the halt threshold is reached."
        (let*
            ((hist (cons sig (loop-detector-history det)))
             (window-len (min (loop-detector-window det) (length hist)))
             (windowed (take hist window-len))
             (count (count (lambda (s) (string= s sig)) windowed)))
          (set-loop-detector-history! det windowed)
          (cond
            ((>= count (loop-detector-halt-after det)) (cons 'halt count))
            ((and (>= count (loop-detector-warn-after det))
                  (not (member sig (loop-detector-warned det))))
              (set-loop-detector-warned! det (cons sig (loop-detector-warned det)))
              (cons 'warn count))
            (else (cons 'ok count)))))

(define (loop-detector-warn-text sig count window)
        "Render the corrective message injected into the session when SIG
repeated COUNT times within WINDOW observed calls."
        (let ((display-sig (if (> (string-length sig) 160)
                             (string-append (substring sig 0 160) "...")
                             sig)))
          (format #f
                  "[badb loop-detector] The identical tool call \"~a\" has now been made ~a times within the last ~a tool calls. You appear to be repeating yourself, possibly because earlier results were compacted away. Change your approach now: call a different tool or use different arguments, summarize what you already know from memory, or give your final answer. Further identical repetition will halt the run."
                  display-sig count window)))

;; Marker emitted by the context-mode bash post-hook (capabilities-context-index)
;; once it has already virtualized an oversized bash result into the ctx index.
(define %ctx-virtualized-marker "[Output virtualized by context-mode bash hook.")

(define %offload-exempt-tools
        '("ctx_search" "ctx_stats" "ctx_index" "read_file"))

(define %ctx-offload-pointer-marker "[Output virtualized to ")

(define %tool-offload-thresholds
        '(("investigate" . 10000) ("investigate_parallel" . 16000)))

(define %high-threshold-offload-tools
        '("file_search" "investigate" "investigate_parallel" "scheme_eval"))

(define %high-offload-threshold-chars 8192)

(define
  (effective-offload-threshold tc-name threshold)
  "Return the effective offload threshold for TC-NAME, enforcing per-tool
thresholds and at least %high-offload-threshold-chars (8KB) for search, eval,
and investigation tools."
  (let ((tool-min (or (assoc-ref %tool-offload-thresholds tc-name) 0))
        (group-min (if (member tc-name %high-threshold-offload-tools)
                     %high-offload-threshold-chars
                     0)))
    (max threshold tool-min group-min)))
(define %result-offload-max-files
        ;; Cap on offload files kept in the result-offload dir (default
        ;; .badb/ctx); oldest are pruned by mtime. BADB_OFFLOAD_MAX_FILES
        ;; overrides.
        (make-parameter
          (or (and=> (getenv "BADB_OFFLOAD_MAX_FILES") string->number) 64)))

(define (offload-file-name? name)
        "Return #t for files written by offload-tool-result!:
<tool>-<uuidv4>.txt (uuid tail is 36 chars after the last dash)."
        (and (string-suffix? ".txt" name)
             (let*
                 ((stem (substring name 0 (- (string-length name) 4)))
                  (dash (string-rindex stem #\-)))
               (and dash (= (- (string-length stem) dash) 37)))))

(define (prune-offload-dir! dir max-files)
        "Delete the oldest offload files in DIR beyond MAX-FILES (by mtime), so
offloaded tool results do not accumulate forever in the offload dir."
        (catch #t
          (lambda ()
            (let*
                ((names (scandir-valid-entries dir offload-file-name?))
                 (statted
                   (filter-map
                     (lambda (n)
                       (catch #t
                         (lambda ()
                           (let ((p (string-append dir "/" n))) (cons p (stat:mtime (stat p)))))
                         (lambda _
                           #f)))
                     names))
                 (sorted
                   (sort statted
                         (lambda (a b)
                           (> (cdr a) (cdr b)))))
                 (to-delete (drop sorted (max 0 max-files))))
              (for-each
                (lambda (entry)
                  (catch #t
                    (lambda ()
                      (delete-file (car entry)))
                    (lambda _
                      #f)))
                to-delete)))
          (lambda _
            #f)))

(define*
  (offload-tool-result! dir tc-name content-str threshold #:key (offload-hook #f))
  "When content-str length exceeds threshold and dir is non-#f:
ensure dir exists (mkdir unless present), write the FULL raw content
to dir/<sanitized-tc-name>-<microsecond-stamp>.txt, return first 800 chars +
pointer line: [<N> chars elided. Full output offloaded to '<file>' —
re-read via read_file with (path <file>, offset 0, limit <lines>) as needed] +
last 400 chars. At/below threshold, dir #f, or any filesystem error:
return content-str unchanged (fail-open). If OFFLOAD-HOOK is given, invoke
(offload-hook filename tc-name content-str) and use returned string as pointer line."
  (if
      (and dir
           (string? dir)
           (not (string-null? dir))
           content-str
           (string? content-str)
           (> (string-length content-str) (effective-offload-threshold tc-name threshold))
           (not (member tc-name %offload-exempt-tools))
           (not (string-contains content-str %ctx-virtualized-marker))
           (not (string-contains content-str %ctx-offload-pointer-marker)))
    (catch #t
      (lambda ()
        (unless (file-exists? dir) (mkdir dir))
        (let*
            ((sanitized-name
               (string-map
                 (lambda (c)
                   (if (or (char=? c #\/) (char=? c #\\))
                     #\_
                     c))
                 tc-name))
             (stamp (uuid->string (generate-uuid 'uuidv4)))
             (filename (string-append dir "/" sanitized-name "-" stamp ".txt"))
             (first-part (substring content-str 0 (min 800 (string-length content-str))))
             (last-part (substring content-str (max 0 (- (string-length content-str) 400))))
             (elided-chars (- (string-length content-str) 800 400))
             (hook-hint
               (and (procedure? offload-hook)
                    (catch #t
                      (lambda ()
                        (offload-hook filename tc-name content-str))
                      (lambda _
                        #f))))
             (pointer-line
               (or (and (string? hook-hint) hook-hint)
                   (format #f
                           "[~a chars elided. Full output offloaded to '~a' — re-read via read_file with (path <file>, offset 0, limit <lines>) as needed]"
                           elided-chars
                           filename))))
          (call-with-output-file filename
                                 (lambda (port)
                                   (display content-str port)))
          (begin
            (prune-offload-dir! dir (%result-offload-max-files))
            (string-append first-part pointer-line last-part))))
      (lambda (key . args)
        content-str))
    content-str))

;;;
;;; ReAct Session Record
;;;
(define-record-type <react-session>
                    (%make-react-session messages
                                         status
                                         iteration
                                         max-iterations
                                         hooks
                                         client
                                         reg
                                         mcp-mgr
                                         jrn
                                         mgr
                                         max-tokens
                                         compactor
                                         steering-queue
                                         loop-detector
                                         result-offload-dir
                                         result-offload-chars
                                         recitation?
                                         deferred-tools?
                                         core-tool-names
                                         active-tools
                                         offload-hook)
                    react-session?
                    (messages react-session-messages set-react-session-messages!)
                    (status react-session-status set-react-session-status!)
                    (iteration react-session-iteration set-react-session-iteration!)
                    (max-iterations react-session-max-iterations set-react-session-max-iterations!)
                    (hooks react-session-hooks set-react-session-hooks!)
                    (client react-session-client)
                    (reg react-session-reg)
                    (mcp-mgr react-session-mcp-mgr)
                    (jrn react-session-jrn)
                    (mgr react-session-mgr)
                    (max-tokens react-session-max-tokens set-react-session-max-tokens!)
                    (compactor react-session-compactor set-react-session-compactor!)
                    (steering-queue react-session-steering-queue set-react-session-steering-queue!)
                    (loop-detector react-session-loop-detector)
                    (result-offload-dir react-session-result-offload-dir)
                    (result-offload-chars react-session-result-offload-chars)
                    (recitation? react-session-recitation?)
                    (deferred-tools? react-session-deferred-tools? set-react-session-deferred-tools?!)
                    (core-tool-names react-session-core-tool-names set-react-session-core-tool-names!)
                    (active-tools react-session-active-tools set-react-session-active-tools!)
                    (offload-hook react-session-offload-hook set-react-session-offload-hook!))

(define %default-core-tools
        '("read_file" "write_file"
          "edit_file"
          "edit_lines"
          "symbols_overview"
          "find_symbol"
          "replace_symbol_body"
          "bash"
          "ctx_exec"
          "ctx_search"
          "run_tests"
          "checkpoint_create"
          "checkpoint_rollback"
          "investigate"
          "scheme_eval"
          "skill_load"
          "memory_read"
          "geis_index"
          "geis.index"
          "geis_activate"
          "geis.activate"
          "geis_deactivate"
          "geis.deactivate"
          "tool_search"))

(define %deferred-tool-groups
        '(("structural-editing"
           "AST inspect/edit/lint/workspace for Scheme/Lisp"
           ("ast_" "read_node" "read_slice" "commit_workspace" "workspace_"))
          ("git" "repository status, diff, log, commit, and branch" ("git_"))
          ("lsp" "language-server diagnostics, symbols, and references" ("lsp_"))
          ("treesitter" "syntax tree queries and symbol outline" ("ts_" "treesitter_"))
          ("mcp" "MCP server lifecycle and tool invocation" ("mcp_" "mcp."))
          ("context-index" "BM25 virtualization index and search" ("ctx_"))
          ("geasa-skills"
           "skill and contract bundle discovery/verification"
           ("skill_" "geis" "spec." "spec_"))
          ("files-search"
           "file reading, writing, editing, and search"
           ("file_" "search_" "grep_" "read_" "write_" "edit_"))
          ("workflows-tui"
           "workflows, TUI, and debug utilities"
           ("workflow" "tui_" "debug_"))))

(define (deferred-tool-group name)
        "Classify deferred tool NAME into (LABEL . SUMMARY) for compact tool_search summaries."
        (let loop
          ((groups %deferred-tool-groups))
          (if (null? groups)
            '("other" . "additional tools")
            (let* ((g (car groups)) (prefixes (caddr g)))
              (if
                  (any
                    (lambda (p)
                      (string-prefix? p name))
                    prefixes)
                (cons (car g) (cadr g))
                (loop (cdr groups)))))))

(define
  (format-deferred-tools-description rev-deferred)
  "Format a compact tool_search description for REV-DEFERRED tool specs.
For <=15 tools, lists each tool with a short description; for >15 tools,
groups tools by capability area with a 1-line summary."
  (if (<= (length rev-deferred) 15)
    (format #f
            "Deferred tools available via tool_search(query):\n~a"
            (string-join
              (map
                (lambda (t)
                  (let*
                      ((n (tool-spec-name t))
                       (d (tool-spec-description t))
                       (d-short
                         (if (> (string-length d) 60)
                           (string-append (substring d 0 60) "...")
                           d)))
                    (format #f "- ~a: ~a" n d-short)))
                rev-deferred)
              "\n"))
    (let ((buckets '()))
      (for-each
        (lambda (t)
          (let*
              ((n (tool-spec-name t))
               (grp (deferred-tool-group n))
               (label (car grp))
               (existing (assoc label buckets)))
            (if existing
              (set-cdr! (cdr existing) (cons n (cddr existing)))
              (set! buckets (cons (list label (cdr grp) n) buckets)))))
        rev-deferred)
      (format #f
              "Deferred tools available via tool_search(query):\n~a"
              (string-join
                (map
                  (lambda (b)
                    (format #f
                            "- ~a (~a): ~a"
                            (car b)
                            (cadr b)
                            (string-join (reverse (cddr b)) ", ")))
                  (reverse buckets))
                "\n")))))

(define*
  (partition-tools-for-step all-tools
                            #:optional
                            (core-names %default-core-tools)
                            (active-names '())
                            (deferred? #f))
  "Partition ALL-TOOLS into hydrated tool specs and deferred tool specs.
When DEFERRED? is true and there are more than 10 tools, any non-core/non-active tool
(or any tool marked with (_badb_defer . #t)) is deferred, and a synthetic 'tool_search'
tool is added to hydrated tools."
  (if
      (or (not deferred?) (<= (length all-tools) 10))
    (values all-tools '())
    (let
        ((norm-core (map normalize-tool-name core-names))
         (norm-active (map normalize-tool-name active-names)))
      (let loop
        ((rest all-tools) (hydrated '()) (deferred '()))
        (if (null? rest)
          (if (null? deferred)
            (values (reverse hydrated) '())
            (let*
                ((rev-deferred (reverse deferred))
                 (desc (format-deferred-tools-description rev-deferred))
                 (tool-search-tool
                   `((name . "tool_search") (description . ,desc)
                     (parameters .
                                 ((type . "object")
                                  (properties .
                                              ((query . ((type . "string") (description . "Tool name, keyword, or 'all'")))))
                                  (required . #("query")))))))
              (values (append (reverse hydrated) (list tool-search-tool)) rev-deferred)))
          (let*
              ((t (car rest)) (entry (tool-spec-entry-alist t))
               (name (tool-spec-name t))
               (defer-pair
                 (or (assoc '_badb_defer entry)
                     (assoc "_badb_defer" entry)
                     (assoc '_badb_defer t)
                     (assoc "_badb_defer" t)))
               (norm-name (normalize-tool-name name))
               (is-core? (and (or (member name core-names) (member norm-name norm-core)) #t))
               (is-active?
                 (and (or (member name active-names) (member norm-name norm-active)) #t))
               (explicit-defer? (and defer-pair (eq? (cdr defer-pair) #t)))
               (explicit-nodefer? (and defer-pair (eq? (cdr defer-pair) #f))))
            (cond
              (explicit-nodefer? (loop (cdr rest) (cons t hydrated) deferred))
              (is-active? (loop (cdr rest) (cons t hydrated) deferred))
              ((or explicit-defer? (not is-core?))
                (loop (cdr rest) hydrated (cons t deferred)))
              (else (loop (cdr rest) (cons t hydrated) deferred)))))))))

;;; Duplicate-call interception seam.  An 'intercept-tool-call hook on the
;;; session may veto execution of a tool call before it runs; the vetoed
;;; call is answered with a structured ERROR payload inside the tool role
;;; (instruction-tuned models react to structured tool failures far more
;;; reliably than to prose warnings), and is excluded from loop detection.
;;; NOTE: these helpers live AFTER the <react-session> record definition —
;;; in-module functions defined before it resolve srfi-9 accessors as
;;; syntax transformers at the call site.
(define %duplicate-blocked-marker "DuplicateToolCallException")

(define (blocked-tool-payload _name message)
        "Render the structured exception payload returned in the tool role
when an execution-interception hook vetoed the call to NAME; MESSAGE is
the hook's block reason."
        `((status . "ERROR")
          (error_type . ,%duplicate-blocked-marker)
          (message . ,message)))

(define (session-intercept-tool-call sess tc)
        "Consult session SESS's 'intercept-tool-call hook ((FN TC SESS) ->
block-reason-string | (cached . result) | #f). Return the block reason
string or (cached . result) pair when the hook intercepts TC, #f
otherwise. Never raises: a throwing hook degrades to a pass-through."
        (let*
            ((hooks (and sess (react-session-hooks sess)))
             (fn (and hooks (assoc-ref hooks 'intercept-tool-call))))
          (if (procedure? fn)
            (catch #t
              (lambda ()
                (let
                    ((verdict
                       (fn tc
                           sess)))
                  (cond
                    ((string? verdict) verdict)
                    ((and (pair? verdict) (eq? (car verdict) 'cached)) verdict)
                    (else #f))))
              (lambda _
                #f))
            #f)))

(define (tool-result-blocked? result-pair)
        "Return #t when RESULT-PAIR's tool message carries the structured
duplicate-blocked ERROR payload rather than a real execution result."
        (let ((content (assoc-ref (cdr result-pair) 'content)))
          (and (string? content)
               (string-contains content %duplicate-blocked-marker))))



(define (tool-result-blocked-payload? res)
        "Return #t when RES is a structured DuplicateToolCallException blocked
payload alist (or JSON string containing it)."
        (cond
          ((pair? res)
            (equal?
              (or (assoc-ref res 'error_type) (assoc-ref res "error_type"))
              %duplicate-blocked-marker))
          ((string? res) (string-contains res %duplicate-blocked-marker))
          (else #f)))

(define (session-exploration-checkpoint! sess)
        "Consult SESS's 'exploration-checkpoint hook ((FN SESS) -> handled?).
Return #t only when the hook is present, receives the session, and returns
#t; a missing or throwing hook degrades to #f so the caller can fall back
to the hardcoded checkpoint message.  Keeps runtimes-react generic: the
gate bundle is never imported here."
        (let*
            ((hooks (and sess (react-session-hooks sess)))
             (fn (and hooks (assoc-ref hooks 'exploration-checkpoint))))
          (if (procedure? fn)
            (catch #t
              (lambda ()
                (eq? #t (fn sess)))
              (lambda _
                #f))
            #f)))

(define*
  (detect-step-loops! session tool-calls #:key (jrn #f))
  "Observe TOOL-CALLS signatures against SESSION's loop detector (a
no-op without one). Returns 'halt once the halt threshold trips, 'warn
when a corrective user message was injected this step, else #f.  The
exploration tripwire delegates to an 'exploration-checkpoint hook when
present; otherwise it injects the hardcoded checkpoint message."
  (let
      ((det (react-session-loop-detector session)))
    (if (loop-detector? det)
      (begin
        ;; Track exploratory turn thrashing without workspace mutations
        (let
            ((has-mutation? (any mutation-tool-call? tool-calls)))
          (if has-mutation?
            (begin (set-loop-detector-has-mutated?! det #t)
                   (set-loop-detector-exploratory-turns! det 0))
            (unless (loop-detector-has-mutated? det)
              (let
                  ((count (+ (or (loop-detector-exploratory-turns det) 0) 1)))
                (set-loop-detector-exploratory-turns! det count)
                (when (= count 3)
                  (unless (session-exploration-checkpoint! session)
                    (set-react-session-messages! session
                                                 (append (react-session-messages session)
                                                         (list
                                                           `((role . "user")
                                                             (content .
                                                                      "[Exploration checkpoint] You've spent three tool turns investigating without an edit or test. Briefly summarize what you've learned and name the next question or action. If more exploration is needed, continue with a specific question to resolve; don't make an edit or create a geis bundle just to satisfy this reminder. Check 'geis.index' only if a relevant project capability could help.")))))))))))
        ;; Track identical tool call repetitions
        (let loop
          ((rest tool-calls) (outcome #f))
          (if (null? rest)
            outcome
            (let
                ((verdict (loop-detector-observe! det (tool-call-signature (car rest)))))
              (cond
                ((eq? (car verdict) 'halt) 'halt)
                ((eq? (car verdict) 'warn)
                  (set-react-session-messages! session
                                               (append (react-session-messages session)
                                                       (list
                                                         `((role . "user")
                                                           (content .
                                                                    ,(loop-detector-warn-text
                                                                       (tool-call-signature (car rest))
                                                                       (cdr verdict)
                                                                       (loop-detector-window det)))))))
                  (loop (cdr rest) 'warn))
                (else (loop (cdr rest) outcome)))))))
      #f)))

(define (make-react-session . args)
        "Construct a new <react-session> record.
Supports positional client: (make-react-session client #:initial-messages ...)
and pure keyword style: (make-react-session #:client client #:messages ... #:registry ...)"
        (let*
            ((has-pos-client? (and (pair? args) (not (keyword? (car args)))))
             (pos-client
               (if has-pos-client?
                 (car args)
                 #f))
             (kw-args
               (if has-pos-client?
                 (cdr args)
                 args))
             (get-kw
               (lambda (kw-list default)
                 (let loop
                   ((kws kw-list))
                   (if (null? kws)
                     default
                     (let*
                         ((target (car kws))
                          (probe
                            (let find-arg
                              ((rest kw-args))
                              (cond
                                ((or (null? rest) (null? (cdr rest))) #f)
                                ((eq? (car rest) target) (cadr rest))
                                (else (find-arg (cddr rest)))))))
                       (if probe
                         probe
                         (loop (cdr kws))))))))
             (client (or pos-client (get-kw '(#:client) #f)))
             (msgs (get-kw '(#:initial-messages #:messages) '()))
             (reg (get-kw '(#:reg #:registry) #f))
             (mcp-mgr (get-kw '(#:mcp-mgr #:mcp-manager) #f))
             (jrn (get-kw '(#:jrn #:journal) #f))
             (mgr (get-kw '(#:mgr #:transaction-manager) #f))
             (max-iter (get-kw '(#:max-iterations) #f))
             (max-tokens (get-kw '(#:max-tokens) 4096))
             (compactor
               (or (get-kw '(#:compactor) #f) (make-context-compactor #:max-tokens max-tokens)))
             (raw-hooks (get-kw '(#:hooks) '()))
             (guardrail-fn (get-kw '(#:guardrail) #f))
             (hooks
               (if
                   (and guardrail-fn (not (assoc-ref raw-hooks 'guardrail)))
                 (cons (cons 'guardrail guardrail-fn) raw-hooks)
                 raw-hooks))
             (steering-queue (get-kw '(#:steering-queue) #f))
             (loop-detector (get-kw '(#:loop-detector) #f))
             (result-offload-dir (get-kw '(#:result-offload-dir) ".badb/ctx"))
             (result-offload-chars (get-kw '(#:result-offload-chars) 2000))
             (recitation? (get-kw '(#:recitation?) #f))
             (deferred-tools? (get-kw '(#:deferred-tools?) #f))
             (core-tool-names (get-kw '(#:core-tool-names) %default-core-tools))
             (active-tools (get-kw '(#:active-tools) '()))
             (offload-hook (get-kw '(#:offload-hook) #f))
             (iteration (get-kw '(#:iteration) 0)))
          (%make-react-session
            (if (list? msgs)
              msgs
              (list msgs))
            'idle
            iteration
            max-iter
            hooks
            client
            reg
            mcp-mgr
            jrn
            mgr
            max-tokens
            compactor
            steering-queue
            loop-detector
            result-offload-dir
            result-offload-chars
            recitation?
            deferred-tools?
            core-tool-names
            active-tools
            offload-hook)))

(define (react-recitation-text session)
        "Return the recitation text for SESSION: '[badb task recitation] ReAct iteration <N>. Primary task: <first 200 chars of the FIRST user message content in (react-session-messages session), or (none)>.' with N = (react-session-iteration session)."
        (let* ((msgs (react-session-messages session))
               (user-msgs (filter (lambda (m) (equal? (assoc-ref m 'role) "user")) msgs))
               (first-user-msg (and (pair? user-msgs) (car user-msgs)))
               (first-user-content (and first-user-msg (assoc-ref first-user-msg 'content)))
               (primary-task (if (and first-user-content (string? first-user-content))
                               (substring first-user-content 0 (min 200 (string-length first-user-content)))
                               "(none)"))
               (iteration (react-session-iteration session)))
          (format #f "[badb task recitation] ReAct iteration ~a. Primary task: ~a" iteration primary-task)))

;;;
;;; Step & Run Cycle
;;;
(define (determine-step-content raw-resp)
        "Extract normalized content and reasoning trace from model RAW-RESP.
Returns (values content reasoning). Structured content/reasoning payloads
(OpenAI-style block arrays, GLM-style thinking traces) decode to text
instead of being dropped or serialized as raw alists."
        (let*
            ((choices (json-ref raw-resp "choices"))
             (c0
               (and (vector? choices) (> (vector-length choices) 0) (vector-ref choices 0)))
             (orig-msg (and (pair? c0) (json-ref c0 "message")))
             (raw-reasoning
               (and (pair? orig-msg)
                    (or (json-ref orig-msg "reasoning_content") (json-ref orig-msg "reasoning"))))
             (reasoning
               (cond
                 ((non-empty-string? raw-reasoning) raw-reasoning)
                 ((and raw-reasoning (structured-payload? raw-reasoning))
                   (call-with-values
                     (lambda ()
                       (decode-structured-payload raw-reasoning 'thinking))
                     (lambda (_text think)
                       (and (non-empty-string? think) think))))
                 (else #f)))
             (raw-content (extract-chat-content raw-resp))
             (orig-content (and (pair? orig-msg) (json-ref orig-msg "content"))))
          (receive (block-text block-thinking)
                   (if (structured-payload? orig-content)
                     (decode-structured-payload orig-content)
                     (values #f #f))
                   (let*
                       ((combined-thinking
                          (cond
                            ((and (non-empty-string? reasoning) (non-empty-string? block-thinking))
                              (string-append reasoning "\n" block-thinking))
                            ((non-empty-string? block-thinking) block-thinking)
                            ((non-empty-string? reasoning) reasoning)
                            (else #f)))
                        (content
                          (cond
                            ((and (string? orig-content)
                                  (not (member orig-content '("null" ":null")))
                                  (not (string-null? (string-trim-both orig-content))))
                              orig-content)
                            ((non-empty-string? block-text) block-text)
                            ((non-empty-string? combined-thinking)
                              (reasoning-fallback-content combined-thinking))
                            ((and (non-empty-string? raw-content)
                                  (not (member raw-content '("null" ":null"))))
                              raw-content)
                            (else ""))))
                     (values content combined-thinking)))))

(define
  (build-assistant-tool-turn tool-calls content reasoning)
  "Construct the assistant message turn representing TOOL-CALLS with CONTENT and REASONING."
  (let*
      ((tool-calls-vec
         (list->vector
           (map
             (lambda (tc)
               (let*
                   ((tc-id (or (prop-ref tc 'id) "call_0"))
                    (tc-name (or (prop-ref tc 'name) ""))
                    (raw-args (or (prop-ref tc 'arguments) '()))
                    (args-str (safe-json-string raw-args))
                    (extra (prop-ref tc 'extra_content)))
                 `((id . ,tc-id) (type . "function")
                   (function . ((name . ,tc-name) (arguments . ,args-str)))
                   ,@(if (pair? extra)
                       `((extra_content . ,extra))
                       '()))))
             tool-calls)))
       (eff-reasoning
         (if (non-empty-string? reasoning)
           reasoning
           (format #f
                   "Invoking ~a..."
                   (or
                     (and (pair? tool-calls)
                          (let ((first-tc (car tool-calls))) (or (prop-ref first-tc 'name) "")))
                     "tool")))))
    `((role . "assistant")
      (reasoning_content . ,eff-reasoning)
      (content .
               ,(if
                    (and (string? content)
                         (not (string-null? content))
                         (not (string-contains content "(Response provided in model reasoning trace)")))
                  content
                  ""))
      (tool_calls . ,tool-calls-vec))))

(define* (run-isolated-hook! fn label #:rest hook-args)
         "Invoke FN with HOOK-ARGS when it is a procedure, reporting a failure on
stderr as a warning instead of letting it abort the caller."
         (catch #t
           (lambda () (when (procedure? fn) (apply fn hook-args)))
           (lambda (key . err-args)
             (format (current-error-port)
                     "warning: ~a hook failed (~a): ~s~%" label key err-args))))

(define %structural-editing-core-tools
        '("read_node" "ast_modify" "ast_lint" "commit_workspace"))

(define
  (maybe-hydrate-structural-editing! session name res deferred-tools)
  "When an edit tool fails on a Scheme/Lisp file with the structural-editing hint,
auto-hydrate core structural-editing tools from DEFERRED-TOOLS into SESSION so they
are immediately available on the next turn. Returns the updated result string."
  (if
      (and session
           (member name '("edit_lines" "edit_file" "write_file"))
           (string? res)
           (string-contains res "prefer structural-editing tools"))
    (let*
        ((deferred-names (map tool-spec-name deferred-tools))
         (to-hydrate
           (filter
             (lambda (t)
               (member t deferred-names))
             %structural-editing-core-tools)))
      (if (null? to-hydrate)
        res
        (begin
          (set-react-session-active-tools! session
                                           (delete-duplicates (append (react-session-active-tools session) to-hydrate)))
          (string-append res
                         (format #f
                                 "\n[Auto-hydrated structural-editing tools for next turn: ~a]"
                                 (string-join to-hydrate ", "))))))
    res))

(define*
  (execute-step-tools tool-calls
                      reg
                      mcp-mgr
                      jrn
                      mgr
                      guardrail-fn
                      on-tool-call-fn
                      on-tool-result-fn
                      #:key
                      (result-offload-dir #f)
                      (result-offload-chars 2000)
                      (offload-hook #f)
                      (deferred-tools '())
                      (session #f)
                      (progress-cell #f))
  "Execute TOOL-CALLS sequentially, invoking callbacks and returning pairs of (tool-call . tool-msg).
Hook exceptions are isolated: a failing on-tool-call or on-tool-result
callback is reported on stderr and skipped, never aborting the loop.
A session 'intercept-tool-call hook may veto execution of a call before
it runs (returning a string reason -> DuplicateToolCallException ERROR),
or return (cached . result) to reuse a cached result without re-running.
When a non-#f PROGRESS-CELL (a mutable pair) is supplied, its car is
updated with the reversed list of completed (tool-call . tool-msg) pairs
after every tool, so a crashing step can still preserve finished results.
When the tool message's content exceeds the threshold and dir is set,
its content becomes (offload-tool-result! dir name content-str threshold #:offload-hook offload-hook) —
applied AFTER log-tool-execution!."
  (let loop
    ((rest tool-calls) (acc '()))
    (if (null? rest)
      (reverse acc)
      (let*
          ((tc (car rest))
           (sess (or session (current-react-session)))
           (interrupted?
             (and sess (steering-has-interrupt? (react-session-steering-queue sess)))))
        (if interrupted?
          (let
              ((cancelled-msgs
                 (map
                   (lambda (unrun-tc)
                     (let
                         ((tc-id (or (prop-ref unrun-tc 'id) "call_0"))
                          (tc-name (or (prop-ref unrun-tc 'name) "")))
                       (cons unrun-tc
                             `((role . "tool") (tool_call_id . ,tc-id)
                               (name . ,tc-name)
                               (content . "Tool execution aborted: user requested interrupt.")))))
                   rest)))
            (append (reverse acc) cancelled-msgs))
          (begin
            (run-isolated-hook! on-tool-call-fn "on-tool-call" tc)
            (let
                ((name (prop-ref tc 'name)) (args (or (prop-ref tc 'arguments) '())))
              (call-with-values
                (lambda ()
                  (let
                      ((verdict (session-intercept-tool-call sess tc)))
                    (cond
                      ((and (pair? verdict) (eq? (car verdict) 'cached))
                        (log-tool-execution! jrn name args "cached" '((cached . #t)))
                        (values (cdr verdict) #f))
                      ((and (string? verdict) (not (string-null? verdict)))
                        (log-tool-execution! jrn name args "blocked" '((blocked . "duplicate")))
                        (values (blocked-tool-payload name verdict) #t))
                      ((string=? (or name "") "tool_search")
                        (let*
                            ((query (or (assoc-ref args 'query) (assoc-ref args "query") "all"))
                             (q-str
                               (string-downcase
                                 (if (string? query)
                                   query
                                   (format #f "~a" query))))
                             (matches
                               (filter
                                 (lambda (t)
                                   (let
                                       ((n (tool-spec-name t)) (d (tool-spec-description t)))
                                     (or (string=? q-str "all")
                                         (string-contains (string-downcase n) q-str)
                                         (string-contains (string-downcase d) q-str))))
                                 deferred-tools))
                             (matched-names (map tool-spec-name matches)))
                          (when session
                            (let ((cur (react-session-active-tools session)))
                              (set-react-session-active-tools! session
                                                               (delete-duplicates (append cur matched-names)))))
                          (values
                            (if (null? matches)
                              (format #f "No deferred tools matched query '~a'." query)
                              (format #f
                                      "Found ~a deferred tool(s) (schemas hydrated for next turn):\n~a"
                                      (length matches)
                                      (string-join
                                        (map
                                          (lambda (t)
                                            (let ((entry (tool-spec-entry-alist t)))
                                              (format #f
                                                      "### ~a\n~a\nParameters: ~s"
                                                      (tool-spec-name t)
                                                      (tool-spec-description t)
                                                      (or (assoc-ref entry 'parameters) (assoc-ref entry "parameters") '()))))
                                          matches)
                                        "\n\n")))
                            #f)))
                      (else
                        (call-with-values
                          (lambda ()
                            (execute-tool-call tc reg mcp-mgr #:jrn jrn #:mgr mgr #:guardrail guardrail-fn))
                          (lambda (res err?)
                            (when
                                (and session name (not (string-null? name)))
                              (let ((cur (react-session-active-tools session)))
                                (unless (member name cur)
                                  (set-react-session-active-tools! session (cons name cur)))))
                            (values
                              (maybe-hydrate-structural-editing! session name res deferred-tools)
                              err?)))))))
                (lambda (res err?)
                  (run-isolated-hook! on-tool-result-fn "on-tool-result" tc res err?)
                  (let*
                      ((content-str
                         (if (string? res)
                           res
                           (safe-json-string res)))
                       (tc-id (or (prop-ref tc 'id) "call_0"))
                       (tc-name (or (prop-ref tc 'name) ""))
                       (final-content
                         (offload-tool-result! result-offload-dir
                                               tc-name
                                               content-str
                                               result-offload-chars
                                               #:offload-hook
                                               offload-hook))
                       (tool-msg
                         `((role . "tool") (tool_call_id . ,tc-id)
                           (name . ,tc-name)
                           (content . ,final-content)))
                       (pair (cons tc tool-msg)))
                    (when (pair? progress-cell)
                      (set-car! progress-cell (cons pair (car progress-cell))))
                    (loop (cdr rest) (cons pair acc))))))))))))

;;;
;;; Premature-stop preservation: a step that dies mid-flight (stream
;;; failure, tool crash, thrown hook) commits everything it produced to
;;; the session transcript instead of dropping the whole turn, so the
;;; agent sees its own partial outputs, reasoning, and errors on the
;;; next iteration and can recover from them.
;;;
(define (aborted-tool-msg tc reason)
        "Synthetic tool-role observation answering a call that never ran
to completion."
        `((role . "tool")
          (tool_call_id . ,(or (prop-ref tc 'id) "call_0"))
          (name . ,(or (prop-ref tc 'name) ""))
          (content . ,reason)))

(define (completion-turn-content content reasoning)
        "Final text content for a completed step: CONTENT when the model
produced any, else the reasoning trace rendered via the think-block
fallback — a thinking-only turn must never persist as a blank message."
        (cond
          ((and (string? content) (not (string-null? (string-trim-both content)))) content)
          ((non-empty-string? reasoning) (reasoning-fallback-content reasoning))
          (else (if (string? content) content ""))))

(define (commit-partial-step! session content reasoning tool-calls pre-turns results error-msg)
        "Preserve the partial output of a failed step in SESSION's
transcript: the streamed content/reasoning (thinking-only fallbacks render
the reasoning), the emitted assistant tool calls, the RESULTS (ordered
(tool-call . tool-msg) pairs) of tools that finished, and synthetic error
observations for calls that never ran. Return #t when a turn was appended."
        (let* ((tcs (or tool-calls '()))
               (executed (filter pair? (or results '())))
               (executed-ids (map (lambda (r) (or (prop-ref (car r) 'id) "call_0")) executed))
               (missing (filter (lambda (tc)
                                  (not (member (or (prop-ref tc 'id) "call_0")
                                               executed-ids equal?)))
                                tcs))
               (has-content? (and (string? content)
                                  (not (string-null? (string-trim-both content)))))
               (has-reasoning? (non-empty-string? reasoning))
               (asst-msg
                 (if (null? tcs)
                   `((role . "assistant")
                     (content . ,(completion-turn-content content reasoning)))
                   (build-assistant-tool-turn tcs
                                              (if (string? content) content "")
                                              (if (string? reasoning) reasoning ""))))
               (synthetic
                 (map (lambda (tc)
                        (aborted-tool-msg tc
                                          (format #f
                                                  "Tool execution aborted: ReAct step failed (~a)"
                                                  error-msg)))
                      missing))
               (turn (append (or pre-turns '()) (list asst-msg) (map cdr executed) synthetic))
               (any-output? (or (pair? tcs) has-content? has-reasoning?)))
          (when any-output?
            (set-react-session-messages!
              session
              (append (react-session-messages session) turn)))
          (and any-output? #t)))

(define (clear-fs-read-cache!)
        "Clear fs-tools read cache when compaction evicts earlier reads from context."
        (false-if-exception
          (let
              ((mod (resolve-module '(geasa capabilities-fs-tools plugin) #f)))
            (when mod
              (let ((fn (module-ref mod 'read-cache-clear! #f))) (when (procedure? fn) (fn)))))))

(define*
  (compact-step-messages! session compactor #:key (used-tokens #f))
  "Compact SESSION messages when COMPACTOR says so; return the effective messages.
USED-TOKENS, when non-#f, is a precomputed token estimate for the session
messages and skips the estimate inside compaction-needed?."
  (let
      ((raw-msgs (react-session-messages session)))
    (if
        (and compactor
             (compaction-needed? compactor raw-msgs #:used-tokens used-tokens))
      (let
          ((compacted (compact-messages compactor raw-msgs)))
        (set-react-session-messages! session compacted)
        (clear-fs-read-cache!)
        compacted)
      raw-msgs)))

(define
  (make-completion-delta-fn on-delta-fn stream-acc)
  "Return a streaming delta sink accumulating into STREAM-ACC (content . thought)."
  (lambda (payload . type-args)
    (let
        ((type
           (if (pair? type-args)
             (car type-args)
             'content)))
      (when (string? payload)
        (case type
          ((content) (set-car! stream-acc (cons payload (car stream-acc))))
          ((thought) (set-cdr! stream-acc (cons payload (cdr stream-acc)))))))
    (if (procedure? on-delta-fn)
      (catch #t
        (lambda ()
          (apply on-delta-fn payload type-args))
        (lambda _
          #f))
      #t)))

(define (make-interruptible-sleep steering-q)
        "Return a sleep procedure that aborts early on a queued interrupt."
        (let
            ((outer-sleeper (current-http-retry-sleeper)))
          (lambda (seconds)
            (if (steering-queue? steering-q)
              (let
                  ((total-ms (max 0 (inexact->exact (round (* 1000 seconds))))))
                (let sleep-loop
                  ((rem-ms total-ms))
                  (when
                      (and (> rem-ms 0) (not (steering-has-interrupt? steering-q)))
                    (let ((chunk (min rem-ms 100)))
                      (outer-sleeper (/ chunk 1000.0))
                      (sleep-loop (- rem-ms chunk))))))
              (outer-sleeper seconds)))))

(define
  (make-retry-notifier step-n on-step-fn jrn)
  "Return an HTTP-retry notifier that reports rate limiting to on-step hooks
and journals each retry, so throttled or stalled requests stay diagnosable."
  (lambda (attempt wait-sec code kind err-msg)
    (when (procedure? on-step-fn)
      (catch #t
        (lambda ()
          (on-step-fn step-n (cons (quote rate-limited) wait-sec)))
        (lambda _
          #f)))
    (safe-journal-append! jrn
                          (quasiquote
                            ((feature-id . "llm-request")
                             (checkpoint . "llm:retry")
                             (status . "retrying")
                             (attempt . (unquote attempt))
                             (wait-seconds . (unquote wait-sec))
                             (details . (unquote (format #f "HTTP ~a (~a): ~a" code kind err-msg))))))))

(define (make-wait-notifier step-n on-step-fn)
        "Return an idle-wait notifier that reports long stream silences to on-step
hooks, so a stalled request is visible while it is still in flight."
        (lambda (idle-secs)
          (when (procedure? on-step-fn)
            (catch #t
              (lambda ()
                (on-step-fn step-n (cons (quote waiting) idle-secs)))
              (lambda _
                #f)))))

(define
  (make-model-completion-fn client
                            max-tokens
                            steering-q
                            interruptible-sleep
                            retry-notifier
                            completion-delta-fn
                            wait-notifier)
  "Return the core streaming completion procedure for a ReAct step."
  (lambda*
    (eff-msgs eff-tools #:key (temperature #f) (tool-choice #f))
    (receive (valid? reason)
             (validate-conversation-messages eff-msgs)
             (unless valid? (throw 'invalid-conversation-history reason)))
    (parameterize
      ((current-http-retry-sleeper interruptible-sleep)
       (current-on-http-retry retry-notifier))
      (stream-model-completion client
                               eff-msgs
                               eff-tools
                               max-tokens
                               completion-delta-fn
                               #:steering-queue
                               steering-q
                               #:temperature
                               (or temperature 0.7)
                               #:tool-choice
                               tool-choice
                               #:should-interrupt?
                               (lambda ()
                                 (steering-has-interrupt? steering-q))
                               #:on-wait
                               wait-notifier))))

(define
  (react-step-failure! session
                       step-committed?
                       step-content
                       step-reasoning
                       step-tool-calls
                       step-pre-turns
                       step-progress
                       stream-acc
                       key
                       args)
  "Handle a mid-step exception: commit partial work, then report 'error."
  (let
      ((err-msg (format #f "ReAct loop error (~a): ~s" key args))
       (acc-content (string-concatenate (reverse (car stream-acc))))
       (acc-reasoning (string-concatenate (reverse (cdr stream-acc)))))
    (unless step-committed?
      (catch #t
        (lambda ()
          (commit-partial-step! session
                                (or step-content acc-content)
                                (or step-reasoning acc-reasoning)
                                step-tool-calls
                                step-pre-turns
                                (reverse (car step-progress))
                                err-msg))
        (lambda _
          #f)))
    (set-react-session-status! session 'error)
    (safe-journal-append! (react-session-jrn session)
                          (quasiquote
                            ((feature-id . "llm-request")
                             (checkpoint . "llm:error")
                             (status . "error")
                             (details . (unquote err-msg)))))
    (values 'error err-msg)))

(define
  (commit-completed-step! session msgs pre-turns content reasoning)
  "Commit a completed (tool-free) step; return (values 'completed content)."
  (let
      ((final-msg
         (quasiquote
           ((role . "assistant")
            (content . (unquote (completion-turn-content content reasoning)))))))
    (set-react-session-messages! session
                                 (append msgs (append pre-turns (list final-msg))))
    (set-react-session-status! session 'completed)
    (let
        ((on-step-fn (assoc-ref (react-session-hooks session) 'on-step)))
      (when (procedure? on-step-fn)
        (on-step-fn (react-session-iteration session) 'completed)))
    (values 'completed content)))

(define
  (execute-step-tools! session
                       msgs
                       pre-turns
                       tool-calls
                       content
                       reasoning
                       deferred-tools
                       step-progress)
  "Execute the step's tool calls and commit the new turn; return (values results executed-tcs)."
  (set-react-session-status! session 'awaiting-tool)
  (let*
      ((asst-msg (build-assistant-tool-turn tool-calls content reasoning))
       (results
         (execute-step-tools tool-calls
                             (react-session-reg session)
                             (react-session-mcp-mgr session)
                             (react-session-jrn session)
                             (react-session-mgr session)
                             (assoc-ref (react-session-hooks session) 'guardrail)
                             (assoc-ref (react-session-hooks session) 'on-tool-call)
                             (assoc-ref (react-session-hooks session) 'on-tool-result)
                             #:result-offload-dir
                             (react-session-result-offload-dir session)
                             #:result-offload-chars
                             (react-session-result-offload-chars session)
                             #:offload-hook
                             (react-session-offload-hook session)
                             #:deferred-tools
                             deferred-tools
                             #:session
                             session
                             #:progress-cell
                             step-progress))
       (tool-msgs (map cdr results))
       (new-turn (cons asst-msg tool-msgs))
       (executed-tcs
         (map car
              (filter
                (lambda (r)
                  (not (tool-result-blocked? r)))
                (filter pair? results)))))
    (set-react-session-messages! session (append msgs (append pre-turns new-turn)))
    (values results executed-tcs)))

(define
  (resolve-step-outcome! session executed-tcs results)
  "Run loop detection and post-turn hooks; return (values status payload)."
  (let
      ((hooks (react-session-hooks session))
       (on-step-fn (assoc-ref (react-session-hooks session) 'on-step))
       (step-n (react-session-iteration session)))
    (let
        ((loop-outcome
           (detect-step-loops! session executed-tcs #:jrn (react-session-jrn session))))
      (for-each
        (lambda (entry)
          (when
              (and (pair? entry) (eq? (car entry) 'post-turn))
            (run-isolated-hook! (cdr entry) "post-turn" session)))
        (or hooks '()))
      (cond
        ((eq? loop-outcome 'halt)
          (set-react-session-status! session 'loop-detected)
          (when (procedure? on-step-fn) (on-step-fn step-n 'loop-detected))
          (values 'loop-detected
                  (format #f
                          "identical tool calls repeated ~a+ times within the detector window"
                          (loop-detector-halt-after (react-session-loop-detector session)))))
        (else
          (set-react-session-status! session 'running)
          (when (procedure? on-step-fn) (on-step-fn step-n 'tools-executed))
          (values 'continue results))))))

(define*
  (approaching-token-limit? msgs compactor #:key (used-tokens #f))
  "Return #t when MSGS are at or above 85% of COMPACTOR's effective token ceiling.
USED-TOKENS, when non-#f, is a precomputed token estimate for MSGS and skips
the full-conversation token scan."
  (and (context-compactor? compactor)
       (let*
           ((ceiling (context-compactor-effective-ceiling compactor))
            (threshold (inexact->exact (floor (* 0.85 ceiling))))
            (used
              (or used-tokens
                  (estimate-conversation-tokens msgs (context-compactor-estimator compactor)))))
         (>= used threshold))))

(define
  (%react-step-execute! session
                        iter
                        client
                        reg
                        mcp-mgr
                        max-tokens
                        compactor
                        hooks
                        on-step-fn
                        on-delta-fn
                        steering-q
                        step-progress
                        stream-acc
                        set-step-state!
                        mark-committed!)
  (let*
      ((raw-msgs (react-session-messages session))
       (used-tokens
         (and (context-compactor? compactor)
              (estimate-conversation-tokens raw-msgs (context-compactor-estimator compactor))))
       (compacted-msgs
         (compact-step-messages! session compactor #:used-tokens used-tokens))
       (compacted? (not (eq? compacted-msgs raw-msgs)))
       (msgs (repair-conversation-messages compacted-msgs))
       (advisories
         (append
           (if (react-session-recitation? session)
             (list `((role . "user") (content . ,(react-recitation-text session))))
             '())
           ;; one token estimate per step: reuse used-tokens unless compaction
           ;; rewrote the transcript (then re-estimate the compacted messages)
           (if
               (approaching-token-limit? msgs
                                         compactor
                                         #:used-tokens
                                         (and (not compacted?) used-tokens))
             (list
               '((role . "user")
                 (content .
                  "[Budget notice: context/output tokens are tight. Keep internal reasoning minimal and emit your next tool call or final response directly.]")))
             '())))
       (outbound-msgs
         (if (null? advisories)
           msgs
           (append msgs advisories)))
       (completion-delta-fn (make-completion-delta-fn on-delta-fn stream-acc))
       (interruptible-sleep (make-interruptible-sleep steering-q))
       (retry-notifier
         (make-retry-notifier (+ iter 1) on-step-fn (react-session-jrn session)))
       (wait-notifier (make-wait-notifier (+ iter 1) on-step-fn))
       (base-completion
         (make-model-completion-fn client
                                   max-tokens
                                   steering-q
                                   interruptible-sleep
                                   retry-notifier
                                   completion-delta-fn
                                   wait-notifier))
       (completion-fn
         (or (assoc-ref hooks 'completion)
             (lambda (base eff-msgs eff-tools)
               (call-with-values
                 (lambda ()
                   (base eff-msgs eff-tools))
                 (lambda (c r t)
                   (values c r t '())))))))
    (let-values*
      (((tools deferred-tools)
        (partition-tools-for-step
          (collect-available-tools reg mcp-mgr)
          (react-session-core-tool-names session)
          (react-session-active-tools session)
          (react-session-deferred-tools? session)))
       ((content reasoning tool-calls pre-turns)
        (completion-fn base-completion outbound-msgs tools)))
      (set-step-state! content reasoning tool-calls pre-turns)
      (if (null? tool-calls)
        (begin (mark-committed!)
               (commit-completed-step! session msgs pre-turns content reasoning))
        (receive (results executed-tcs)
                 (execute-step-tools! session
                                      msgs
                                      pre-turns
                                      tool-calls
                                      content
                                      reasoning
                                      deferred-tools
                                      step-progress)
                 (mark-committed!)
                 (resolve-step-outcome! session executed-tcs results))))))

(define (react-step! session)
        "Execute a single turn of the ReAct cycle.
Returns:
  (values 'completed content-string)
  (values 'continue list-of-tool-results)
  (values 'loop-detected description-string)
  (values 'max-iterations-reached #f)
  (values 'error error-message)
Optional session hooks extend the cycle: 'completion overrides the model
call (decoding constraints, re-rolls, forced reflection turns),
'intercept-tool-call vetoes duplicate executions pre-dispatch, and
'post-turn runs per-step transcript surgery after history append."
        (parameterize ((current-react-session session))
                      (let*
                          ((iter (react-session-iteration session))
                           (max-iter (react-session-max-iterations session))
                           (client (react-session-client session))
                           (reg (react-session-reg session))
                           (mcp-mgr (react-session-mcp-mgr session))
                           (max-tokens (or (react-session-max-tokens session) 4096))
                           (compactor (react-session-compactor session))
                           (hooks (react-session-hooks session))
                           (on-step-fn (assoc-ref hooks 'on-step))
                           (on-delta-fn (assoc-ref hooks 'on-delta))
                           (steering-q (react-session-steering-queue session)))
                        (if (and (number? max-iter) (>= iter max-iter))
                          (begin
                            (set-react-session-status! session 'max-iterations-reached)
                            (values 'max-iterations-reached #f))
                          (begin
                            (set-react-session-iteration! session (+ iter 1))
                            (set-react-session-status! session 'running)
                            (when (procedure? on-step-fn) (on-step-fn (+ iter 1) 'starting))
                            (let
                                ((step-content #f) (step-reasoning #f)
                                 (step-tool-calls #f)
                                 (step-pre-turns #f)
                                 (step-progress (cons '() #f))
                                 (step-committed? #f)
                                 (stream-acc (cons '() '())))
                              (catch #t
                                (lambda ()
                                  (%react-step-execute! session
                                                        iter
                                                        client
                                                        reg
                                                        mcp-mgr
                                                        max-tokens
                                                        compactor
                                                        hooks
                                                        on-step-fn
                                                        on-delta-fn
                                                        steering-q
                                                        step-progress
                                                        stream-acc
                                                        (lambda (c r tc pt)
                                                          (set! step-content c)
                                                          (set! step-reasoning r)
                                                          (set! step-tool-calls tc)
                                                          (set! step-pre-turns pt))
                                                        (lambda ()
                                                          (set! step-committed? #t))))
                                (lambda (key . args)
                                  (if (memq key '(quit sigint))
                                    ;; user interrupt (C-c / quit): never swallow it as a step failure
                                    (apply throw key args)
                                    (react-step-failure! session
                                                         step-committed?
                                                         step-content
                                                         step-reasoning
                                                         step-tool-calls
                                                         step-pre-turns
                                                         step-progress
                                                         stream-acc
                                                         key
                                                         args))))))))))

(define (latest-assistant-content session)
        "Return the content of the most recent assistant message in SESSION, or #f."
        (let loop
          ((msgs (reverse (react-session-messages session))))
          (cond
            ((null? msgs) #f)
            ((and (pair? (car msgs))
                  (equal? (assoc-ref (car msgs) 'role) "assistant")
                  (string? (assoc-ref (car msgs) 'content)))
              (assoc-ref (car msgs) 'content))
            (else (loop (cdr msgs))))))

(define (apply-steering! session)
        "Drain SESSION's steering queue at an iteration boundary.
Each drained string is appended to the session messages as a user turn;
the symbol 'interrupt halts the loop. Returns 'interrupted or #f."
        (let ((queue (react-session-steering-queue session)))
          (if (steering-queue? queue)
            (let loop
              ((entries (steering-drain! queue)))
              (cond
                ((null? entries) #f)
                ((eq? (car entries) 'interrupt) 'interrupted)
                ((string? (car entries))
                  (set-react-session-messages!
                    session
                    (append
                      (react-session-messages session)
                      (list `((role . "user") (content . ,(car entries))))))
                  (loop (cdr entries)))
                (else (loop (cdr entries)))))
            #f)))

(define (classify-incomplete-completion payload)
        "Classify a tool-free completion PAYLOAD that indicates an incomplete turn:
returns 'empty, 'truncated-reasoning, 'truncated, 'reasoning-only, 'trailing-colon, or #f."
        (let
            ((trimmed
               (if (string? payload)
                 (string-trim-both payload)
                 "")))
          (cond
            ((string-null? trimmed) 'empty)
            ((and
               (string-contains trimmed "[Response truncated by the endpoint (finish_reason:")
               (or
                 (string-contains trimmed "(Response provided in model reasoning trace)")
                 (and (string-contains trimmed "<think>")
                      (not (string-contains trimmed "</think>")))))
              'truncated-reasoning)
            ((string-contains trimmed "[Response truncated by the endpoint (finish_reason:")
              'truncated)
            ((string-contains trimmed "(Response provided in model reasoning trace)")
              'reasoning-only)
            ((and (> (string-length trimmed) 0)
                  (char=? (string-ref trimmed (- (string-length trimmed) 1)) #\:))
              'trailing-colon)
            (else #f))))

(define (incomplete-completion-nudge kind)
        "Return the user continuation prompt for an incomplete completion KIND."
        (case kind
          ((truncated-reasoning)
            "Your previous response hit the endpoint token limit while still inside internal reasoning (<think>) without emitting a tool call or final answer. Keep internal reasoning brief (a few sentences at most) and immediately emit your next tool call or final response.")
          ((truncated)
            "Your previous response was truncated by the endpoint token limit. Continue directly from where you left off.")
          ((reasoning-only)
            "You produced only internal reasoning without a user-facing response or tool call. Either invoke the next tool or provide your final answer.")
          ((trailing-colon)
            "Your response ended before invoking a tool or completing your answer. Continue by calling the next tool or providing your complete final response.")
          (else "Continue.")))

(define*
  (react-run! session #:key (on-finish #f))
  "Execute the ReAct session loop until completion, error, interruption, or max iterations.
The session's steering queue is drained before each LLM call: queued strings are
injected as user messages, and a queued 'interrupt halts the loop with verdict
'interrupted. Automatically retries transient empty responses (up to 2 times) and
continues truncated, reasoning-only, or stalled trailing-colon completions (up to 2 times)."
  (let loop
    ((empty-retries 0) (continue-retries 0))
    (if (eq? (apply-steering! session) 'interrupted)
      (let
          ((content (latest-assistant-content session)))
        (set-react-session-status! session 'interrupted)
        (when (procedure? on-finish) (on-finish 'interrupted content))
        (values 'interrupted content session))
      (let
          ((prev-msgs (react-session-messages session)))
        (receive (status payload)
                 (react-step! session)
                 (case status
                   ((completed)
                     (let
                         ((kind (classify-incomplete-completion payload)))
                       (cond
                         ((and (eq? kind 'empty) (< empty-retries 2))
                           (set-react-session-messages! session prev-msgs)
                           (loop (+ empty-retries 1) continue-retries))
                         ((eq? kind 'empty)
                           (set-react-session-messages! session prev-msgs)
                           (set-react-session-active-tools! session '())
                           (when (procedure? on-finish) (on-finish 'completed payload))
                           (values 'completed payload session))
                         ((and kind (< continue-retries 2))
                           (set-react-session-messages! session
                                                        (append (react-session-messages session)
                                                                (list `((role . "user") (content . ,(incomplete-completion-nudge kind))))))
                           (loop empty-retries (+ continue-retries 1)))
                         (else
                           (set-react-session-active-tools! session '())
                           (when (procedure? on-finish) (on-finish 'completed payload))
                           (values 'completed payload session)))))
                   ((continue) (loop 0 0))
                   ((loop-detected)
                     (when (procedure? on-finish) (on-finish 'loop-detected payload))
                     (values 'loop-detected payload session))
                   ((max-iterations-reached)
                     (when (procedure? on-finish) (on-finish 'max-iterations-reached #f))
                     (values 'max-iterations-reached #f session))
                   ((error)
                     (when (procedure? on-finish) (on-finish 'error payload))
                     (values 'error payload session))))))))

;;;
;;; Compatibility Aliases
;;;
(define <react-agent> <react-session>)
(define make-react-agent make-react-session)
(define react-agent? react-session?)
(define react-step react-step!)
(define react-run react-run!)

