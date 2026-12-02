;;; test-agents-tool.scm — Contract tests for (geasa agents-tool plugin)

(define-module (test test-agents-tool)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (web response)
               #:use-module
               (json)
               #:use-module
               (badb spec)
               #:use-module
               (badb kernel registry)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa persona-base plugin)
               #:use-module
               (geasa providers-model common)
               #:use-module
               (geasa providers-model mock)
               #:use-module
               (geasa agents-tool plugin))

(spec-begin "agents-tool")

(test-group "agentic-tool-construction"
            (let ((tool (make-agentic-tool
                          #:name "demo_tool"
                          #:persona-name "demo"
                          #:default-persona-id "persona-investigator"
                          #:schema '((name . "demo_tool"))
                          #:runner (lambda (persona client args) "ok"))))
              (test-assert "agentic-tool? recognizes record" (agentic-tool? tool))
              (test-equal "name preserved" "demo_tool" (agentic-tool-name tool))
              (test-equal "persona-name preserved" "demo" (agentic-tool-persona-name tool))
              (test-equal "default-persona-id preserved"
                          "persona-investigator" (agentic-tool-default-persona-id tool))))

(test-group
  "agentic-tool-persona-and-client-resolution"
  (let*
      ((fallback
         (make-model-client #:endpoint
                            "http://parent/v1"
                            #:api-key
                            "parent-key"
                            #:model
                            "parent-model"))
       (cfg
         (make-badb-config #:options
                           '((providers (fast-prov (endpoint "http://fast/v1") (api-key "fast-key")))
                             (agents (investigate (provider "fast-prov") (model "fast-model"))))))
       (captured-persona #f)
       (captured-client #f)
       (reg (make-registry))
       (tool
         (make-agentic-tool #:name
                            "investigate"
                            #:default-persona-id
                            "persona-investigator"
                            #:runner
                            (lambda (persona client args)
                              (set! captured-persona persona)
                              (set! captured-client client)
                              "done"))))
    (register-agentic-tool! reg tool #:client fallback #:config cfg)
    (let ((fn (registry-lookup reg "investigate")))
      (test-assert "tool attached in registry" (procedure? fn))
      (test-equal "runner returns expected result" "done" (fn '((prompt . "hi"))))
      (test-equal
        "default-persona-id used when config omits persona"
        "persona-investigator"
        (assoc-ref captured-persona 'persona-id))
      (test-assert
        "persona-text resolved from persona-investigator"
        (string-contains
          (assoc-ref captured-persona 'persona-text)
          "research sub-agent"))
      (test-equal
        "client endpoint overridden by persona config"
        "http://fast/v1"
        (model-client-endpoint captured-client))
      (test-equal
        "client api-key overridden by persona config"
        "fast-key"
        (model-client-api-key captured-client))
      (test-equal
        "client model overridden by persona config"
        "fast-model"
        (model-client-model captured-client))))
  (let*
      ((fallback
         (make-model-client #:endpoint
                            "http://parent/v1"
                            #:api-key
                            "parent-key"
                            #:model
                            "parent-model"))
       (persona-empty (resolve-persona (make-badb-config) "investigate"))
       (effective (agentic-tool-client persona-empty #:fallback-client fallback)))
    (test-equal "unconfigured persona reuses fallback client" fallback effective)))

(test-group "investigate-agentic-tool-execution"
            (let*
                ((journal-dir (mkdtemp "/tmp/badb-agents-tool-XXXXXX"))
                 (client
                   (make-model-client #:endpoint
                                      "http://mock/v1"
                                      #:api-key
                                      "mock-key"
                                      #:model
                                      "mock-model"))
                 (mock-poster
                   (lambda* (uri #:key body headers streaming?)
                            (let
                                ((resp-body
                                   (scm->json-string
                                     '((choices .
                                        #(((message . ((role . "assistant") (content . "Observed in foo.scm:42"))))))))))
                              (values (build-response #:code 200) resp-body))))
                 (reg (make-registry)))
              (parameterize ((current-http-post mock-poster))
                            (register-investigate-tools! reg
                                                         #:client
                                                         client
                                                         #:config
                                                         (make-badb-config)
                                                         #:journal-dir
                                                         journal-dir)
                            (let
                                ((inv-fn (registry-lookup reg "investigate"))
                                 (par-fn (registry-lookup reg "investigate_parallel")))
                              (test-assert "investigate registered" (procedure? inv-fn))
                              (test-assert "investigate_parallel registered" (procedure? par-fn))
                              (let
                                  ((res (inv-fn '((prompt . "Check foo.scm")))))
                                (test-assert "investigate returns string result" (string? res))
                                (test-assert "investigate returns mock content"
                                             (string-contains res "Observed in foo.scm:42")))))))

(test-group
  "agentic-tool-config-binding-and-geasa-inheritance"
  (let*
      ((cfg
         (make-badb-config #:options
                           '((providers (prov-a (endpoint "http://a/v1") (api-key "k-a")))
                             (agents (fast-agent (provider "prov-a") (model "m-fast")))
                             (personas (custom-rev (identity "Custom reviewer identity.")))
                             (agentic-tools
                              (my_review (agent "fast-agent")
                               (persona "custom-rev")
                               (geasa ("capabilities-git" "agents-subagent")))
                              (my_inherit (agent "fast-agent"))))))
       (tool-explicit
         (make-agentic-tool #:name
                            "my_review"
                            #:default-persona-id
                            "persona-investigator"
                            #:runner
                            (lambda (p c a)
                              p)))
       (tool-inherit
         (make-agentic-tool #:name
                            "my_inherit"
                            #:default-persona-id
                            "persona-investigator"
                            #:runner
                            (lambda (p c a)
                              p)))
       (res-exp (agentic-tool-resolve-binding tool-explicit cfg))
       (res-inh (agentic-tool-resolve-binding tool-inherit cfg)))
    (test-equal "explicit agent bound" "fast-agent" (assoc-ref res-exp 'agent))
    (test-equal "explicit custom persona bound"
                "custom-rev"
                (assoc-ref res-exp 'persona-id))
    (test-equal "custom persona text resolved"
                "Custom reviewer identity."
                (assoc-ref res-exp 'persona-text))
    (test-equal "explicit geasa list preserved"
                '("capabilities-git" "agents-subagent")
                (agentic-tool-geasa res-exp))
    (test-equal
      "omitted geasa defaults to #f (inherit parent)"
      #f
      (agentic-tool-geasa res-inh))))

(test-group
  "agentic-tool-external-agent-disables-geasa"
  (let*
      ((cfg
         (make-badb-config #:options
                           '((agents (agy-agent (command "agy --acp")) (badb-agent (command "badb")))
                             (agentic-tools
                              (ext_tool (agent "agy-agent")
                               (persona "persona-investigator")
                               (geasa ("capabilities-git" "agents-subagent")))
                              (badb_tool (agent "badb-agent")
                               (persona "persona-investigator")
                               (geasa ("capabilities-git")))))))
       (ext-tool
         (make-agentic-tool #:name
                            "ext_tool"
                            #:default-persona-id
                            "persona-investigator"
                            #:runner
                            (lambda (p c a)
                              p)))
       (badb-tool
         (make-agentic-tool #:name
                            "badb_tool"
                            #:default-persona-id
                            "persona-investigator"
                            #:runner
                            (lambda (p c a)
                              p)))
       (res-ext (agentic-tool-resolve-binding ext-tool cfg))
       (res-badb (agentic-tool-resolve-binding badb-tool cfg)))
    (test-assert
      "external? is #t for non-badb command"
      (agentic-tool-external? res-ext))
    (test-equal
      "command preserved on external binding"
      "agy --acp"
      (assoc-ref res-ext 'command))
    (test-equal
      "geasa forced to '() (disabled) for external agent"
      '()
      (agentic-tool-geasa res-ext))
    (test-assert "external? is #f for command 'badb'"
                 (not (agentic-tool-external? res-badb)))
    (test-equal "geasa preserved for 'badb' agent"
                '("capabilities-git")
                (agentic-tool-geasa res-badb))))

(test-group
  "agentic-tool-inherits-from-default-subagent"
  (let* ((cfg
           (make-badb-config #:options
                             '((providers (sub-prov (endpoint "http://sub/v1") (api-key "sub-key")))
                               (agents (subagent (provider "sub-prov") (model "sub-model"))
                                (code_review (extends "subagent") (model "rev-model"))))))
         (inv-tool (make-agentic-tool #:name "investigate"
                                      #:default-persona-id "persona-investigator"
                                      #:runner (lambda (p c a) p)))
         (rev-tool (make-agentic-tool #:name "code_review"
                                      #:default-persona-id "persona-investigator"
                                      #:runner (lambda (p c a) p)))
         (res-inv (agentic-tool-resolve-binding inv-tool cfg))
         (res-rev (agentic-tool-resolve-binding rev-tool cfg)))
    (test-equal "unconfigured investigate inherits subagent endpoint"
                "http://sub/v1"
                (assoc-ref res-inv 'endpoint))
    (test-equal "unconfigured investigate inherits subagent model"
                "sub-model"
                (assoc-ref res-inv 'model))
    (test-equal "code_review inherits subagent endpoint via extends"
                "http://sub/v1"
                (assoc-ref res-rev 'endpoint))
    (test-equal "code_review overrides subagent model"
                "rev-model"
                (assoc-ref res-rev 'model))))

(spec-end)
(spec-exit)
