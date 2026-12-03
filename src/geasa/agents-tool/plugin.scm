;;; badb — Agentic Tool Abstraction
;;;
;;; Binds a resolved persona (from persona-base + foundation-config) and an
;;; execution runtime/subagent (such as agents-subagent or a Sema workflow)
;;; into a tool registered in the kernel registry.

(define-module (geasa agents-tool plugin)
               #:use-module
               (ice-9 optargs)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-9)
               #:use-module
               (srfi srfi-13)
               #:use-module
               (badb kernel registry)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (geasa persona-base plugin)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa agents-subagent plugin)
               #:export
               (<agentic-tool> make-agentic-tool
                               agentic-tool?
                               agentic-tool-name
                               agentic-tool-persona-name
                               agentic-tool-default-persona-id
                               agentic-tool-schema
                               agentic-tool-runner
                               agentic-tool-resolve-binding
                               agentic-tool-resolve-persona
                               agentic-tool-geasa
                               agentic-tool-external?
                               agentic-tool-remote
                               normalize-string-list
                               agentic-tool-client
                               register-agentic-tool!
                               make-subagent-tool
                               make-investigate-tool
                               make-investigate-parallel-tool
                               register-investigate-tools!))

(define-record-type <agentic-tool>
                    (%make-agentic-tool name persona-name default-persona-id schema runner)
                    agentic-tool?
                    (name agentic-tool-name)
                    (persona-name agentic-tool-persona-name)
                    (default-persona-id agentic-tool-default-persona-id)
                    (schema agentic-tool-schema)
                    (runner agentic-tool-runner))

(define* (make-agentic-tool #:key
                            name
                            (persona-name name)
                            (default-persona-id #f)
                            (schema '())
                            runner)
         "Construct an <agentic-tool> binding NAME, a config persona key
PERSONA-NAME (defaulting to NAME), an optional fallback DEFAULT-PERSONA-ID
bundle, tool metadata SCHEMA, and RUNNER (lambda (persona client args) ...)."
         (unless (and (string? name) (not (string-null? name)))
           (error "make-agentic-tool: name must be a non-empty string" name))
         (unless (procedure? runner)
           (error "make-agentic-tool: runner must be a procedure" runner))
         (%make-agentic-tool name persona-name default-persona-id schema runner))

(define
  (agentic-tool-resolve-binding tool config)
  "Resolve TOOL's agent, persona, and optional geasa list from CONFIG.
Reads (agentic-tools <tool-name> ...) first, falling back to TOOL's
persona-name and default-persona-id.  Returns an alist with persona-base
fields plus (agent . name), (geasa . list-or-#f), (command . str-or-#f),
and (external? . bool).  When the linked agent has an external non-badb
command, external? is #t and geasa is forced to '() (geis disabled)."
  (let*
      ((tool-entry
         (and config (badb-config-get-agentic-tool config (agentic-tool-name tool))))
       (agent-name
         (or
           (and tool-entry (get-prop tool-entry 'agent #f))
           (agentic-tool-persona-name tool)))
       (agent-entry (and config agent-name (badb-config-resolve-agent config agent-name)))
       (cmd-raw (and agent-entry (get-prop agent-entry 'command #f)))
       (cmd
         (and (string? cmd-raw)
              (let ((trimmed (string-trim-both cmd-raw)))
                (and (not (string-null? trimmed)) (not (string=? trimmed "badb")) trimmed))))
       (external?
         (if cmd
           #t
           #f))
       (persona-override (and tool-entry (get-prop tool-entry 'persona #f)))
       (geasa-raw (and tool-entry (get-prop tool-entry 'geasa #f)))
       (geasa
         (cond
           (external? '())
           ((list? geasa-raw) geasa-raw)
           (else #f)))
       (base
         (resolve-persona config
                          agent-name
                          #:agent-name
                          agent-name
                          #:default-persona
                          (or persona-override (agentic-tool-default-persona-id tool))))
       (resolved
         (if persona-override
           (let
               ((custom
                  (resolve-persona
                    (make-badb-config #:options (badb-config-options config))
                    persona-override
                    #:agent-name
                    "__none__"
                    #:default-persona
                    persona-override)))
             (acons 'persona-id
                    persona-override
                    (acons 'persona-text
                           (assoc-ref custom 'persona-text)
                           (alist-delete 'persona-id (alist-delete 'persona-text base)))))
           base)))
    (acons 'agent
           agent-name
           (acons 'geasa geasa (acons 'command cmd (acons 'external? external? resolved))))))

(define
  (agentic-tool-resolve-persona tool config)
  "Resolve TOOL's persona entry from CONFIG using persona-base."
  (agentic-tool-resolve-binding tool config))

(define (agentic-tool-geasa resolved)
        "Return the explicit geasa list from RESOLVED, '() when external? is #t
(geis disabled), or #f when inheriting parent geasa."
        (if
            (and resolved (assoc-ref resolved 'external?))
          '()
          (and resolved (assoc-ref resolved 'geasa))))

(define (agentic-tool-external? resolved)
        "Return #t when RESOLVED binds to a non-badb external agent command."
        (and resolved (eq? (assoc-ref resolved 'external?) #t)))

(define (agentic-tool-remote persona)
        "Return the spawn-transport remote spec ((transport . spawn) (command . ARGV))
for PERSONA when it binds an external non-badb agent with a command, else #f."
        (let*
            ((ext? (agentic-tool-external? persona))
             (cmd-str (and ext? (assoc-ref persona 'command)))
             (argv (and (string? cmd-str) (string-tokenize cmd-str))))
          (and ext? (pair? argv) `((transport . spawn) (command . ,argv)))))

(define*
  (normalize-string-list raw #:optional (fallback '()))
  "Coerce RAW (vector, list, single string, or other) to a list of
non-empty strings; return FALLBACK when RAW is absent or not coercible."
  (let
      ((items
         (cond
           ((vector? raw) (vector->list raw))
           ((list? raw) raw)
           ((string? raw) (list raw))
           (else fallback))))
    (filter
      (lambda (s)
        (and (string? s) (not (string-null? (string-trim-both s)))))
      items)))

(define* (agentic-tool-client resolved-persona #:key (fallback-client #f))
         "Return a <model-client> for RESOLVED-PERSONA.  When RESOLVED-PERSONA
configures an endpoint or model, construct a client inheriting any unset
fields from FALLBACK-CLIENT; otherwise return FALLBACK-CLIENT."
         (let ((ep (and resolved-persona (assoc-ref resolved-persona 'endpoint)))
               (ak (and resolved-persona (assoc-ref resolved-persona 'api-key)))
               (md (and resolved-persona (assoc-ref resolved-persona 'model))))
           (if (or ep md)
             (make-model-client
               #:endpoint (or ep (and (model-client? fallback-client)
                                      (model-client-endpoint fallback-client)))
               #:api-key (or ak (and (model-client? fallback-client)
                                     (model-client-api-key fallback-client)))
               #:model (or md (and (model-client? fallback-client)
                                   (model-client-model fallback-client))))
             fallback-client)))

(define*
  (register-agentic-tool! reg
                          tool
                          #:key
                          (client #f)
                          (config #f)
                          (config-loader #f))
  "Attach TOOL to REG.  At invocation time, resolves TOOL's persona from
CONFIG (or CONFIG-LOADER / load-config) and derives the effective model
client before calling TOOL's runner."
  (registry-attach! reg
                    (agentic-tool-name tool)
                    (lambda raw-args
                      (let*
                          ((args
                             (if (and (pair? raw-args) (null? (cdr raw-args)))
                               (car raw-args)
                               raw-args))
                           (cfg
                             (or config
                                 (and config-loader (false-if-exception (config-loader)))
                                 (false-if-exception (load-config))
                                 (make-badb-config)))
                           (persona (agentic-tool-resolve-persona tool cfg))
                           (effective-client (agentic-tool-client persona #:fallback-client client)))
                        ((agentic-tool-runner tool) persona effective-client args)))
                    #:metadata
                    (agentic-tool-schema tool)))

(define*
  (make-subagent-tool #:key
                      name
                      (persona-name name)
                      (default-persona-id #f)
                      (schema '())
                      (parent-reg #f)
                      (default-allowed-tools %default-investigate-tools)
                      (journal-dir ".badb/journal/subagents"))
  "Construct an <agentic-tool> backed by run-subagent from agents-subagent."
  (make-agentic-tool #:name
                     name
                     #:persona-name
                     persona-name
                     #:default-persona-id
                     default-persona-id
                     #:schema
                     schema
                     #:runner
                     (lambda (persona client args)
                       (with-tool-args args
                                       ((prompt prompt "") (tools-raw allowed_tools #f)
                                        (isolated-raw isolated #f)
                                        (max-iter max_iterations #f))
                                       (let*
                                           ((ext? (agentic-tool-external? persona))
                                            (remote (agentic-tool-remote persona))
                                            (tools
                                              (if ext?
                                                '()
                                                (normalize-string-list tools-raw default-allowed-tools))))
                                         (run-subagent prompt
                                                       #:client
                                                       client
                                                       #:parent-reg
                                                       parent-reg
                                                       #:allowed-tools
                                                       tools
                                                       #:max-iterations
                                                       max-iter
                                                       #:worktree-isolated?
                                                       (eq? isolated-raw #t)
                                                       #:system-prompt
                                                       (and persona (assoc-ref persona 'persona-text))
                                                       #:journal-dir
                                                       journal-dir
                                                       #:remote
                                                       remote))))))

(define* (make-investigate-tool #:key
                                (parent-reg #f)
                                (default-allowed-tools %default-investigate-tools)
                                (journal-dir ".badb/journal/subagents"))
         "Construct the 'investigate' <agentic-tool> bound to persona-investigator."
         (make-subagent-tool
           #:name "investigate"
           #:persona-name "investigate"
           #:default-persona-id "persona-investigator"
           #:schema %investigate-tool-schema
           #:parent-reg parent-reg
           #:default-allowed-tools default-allowed-tools
           #:journal-dir journal-dir))

(define*
  (make-investigate-parallel-tool #:key
                                  (parent-reg #f)
                                  (default-allowed-tools %default-investigate-tools)
                                  (journal-dir ".badb/journal/subagents"))
  "Construct the 'investigate_parallel' <agentic-tool> bound to persona-investigator."
  (make-agentic-tool #:name
                     "investigate_parallel"
                     #:persona-name
                     "investigate"
                     #:default-persona-id
                     "persona-investigator"
                     #:schema
                     %investigate-parallel-tool-schema
                     #:runner
                     (lambda (persona client args)
                       (with-tool-args args
                                       ((queries-raw queries '()) (max-iter max_iterations #f))
                                       (let*
                                           ((ext? (agentic-tool-external? persona))
                                            (remote (agentic-tool-remote persona))
                                            (tools
                                              (if ext?
                                                '()
                                                default-allowed-tools))
                                            (queries (normalize-string-list queries-raw)))
                                         (run-subagents-parallel queries
                                                                 #:client
                                                                 client
                                                                 #:parent-reg
                                                                 parent-reg
                                                                 #:allowed-tools
                                                                 tools
                                                                 #:max-iterations
                                                                 max-iter
                                                                 #:system-prompt
                                                                 (and persona (assoc-ref persona 'persona-text))
                                                                 #:journal-dir
                                                                 journal-dir
                                                                 #:remote
                                                                 remote))))))

(define* (register-investigate-tools! reg
                                      #:key
                                      (client #f)
                                      (config #f)
                                      (journal-dir ".badb/journal/subagents")
                                      (default-allowed-tools %default-investigate-tools))
         "Register 'investigate' and 'investigate_parallel' in REG as <agentic-tool>s."
         (register-agentic-tool!
           reg
           (make-investigate-tool #:parent-reg reg
                                  #:default-allowed-tools default-allowed-tools
                                  #:journal-dir journal-dir)
           #:client client
           #:config config)
         (register-agentic-tool!
           reg
           (make-investigate-parallel-tool #:parent-reg reg
                                           #:default-allowed-tools default-allowed-tools
                                           #:journal-dir journal-dir)
           #:client client
           #:config config))
