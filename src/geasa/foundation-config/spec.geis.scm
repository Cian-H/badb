;;; test-config.scm — Tests for (geasa foundation-config plugin)
;;;
;;; Verifies hierarchical configuration loading, parsing, serialization,
;;; merging, and MCP server specification handling.

(define-module (test test-config)
               #:use-module (srfi srfi-1)
               #:use-module (badb spec)
               #:use-module (srfi srfi-64)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa foundation-config plugin))

(spec-begin "foundation-config")

;;;
;;; 1. Configuration Construction and Accessors
;;;
(test-group "config-construction"
            (let ((cfg (make-badb-config)))
              (test-assert "badb-config? recognizes config record" (badb-config? cfg))
              (test-assert "default model-name is string" (string? (badb-config-model-name cfg)))
              (test-assert "default model-endpoint is string" (string? (badb-config-model-endpoint cfg)))
              (test-equal "default temperature is 0.7" 0.7 (badb-config-model-temperature cfg))
              (test-equal "default max-tokens is 4096" 4096 (badb-config-model-max-tokens cfg))
              (test-equal "default journal path is .badb/journal.jsonl"
                          ".badb/journal.jsonl" (badb-config-journal-path cfg))
              (test-assert "default mcp-servers is list" (list? (badb-config-mcp-servers cfg))))

            (let ((custom (make-badb-config
                            #:model-name "custom-model:v1"
                            #:model-endpoint "http://test-server:8000"
                            #:model-temperature 0.2
                            #:model-max-tokens 8192
                            #:journal-path "/tmp/custom-jrn.jsonl")))
              (test-equal "custom model-name set" "custom-model:v1" (badb-config-model-name custom))
              (test-equal "custom endpoint set" "http://test-server:8000" (badb-config-model-endpoint custom))
              (test-equal "custom temperature set" 0.2 (badb-config-model-temperature custom))
              (test-equal "custom max-tokens set" 8192 (badb-config-model-max-tokens custom))
              (test-equal "custom journal path set" "/tmp/custom-jrn.jsonl" (badb-config-journal-path custom))))

;;;
;;; 2. MCP Server Specification Management
;;;
(test-group "config-mcp-servers"
            (let ((cfg (make-badb-config)))
              (test-assert "initially no mcp servers" (null? (badb-config-mcp-servers cfg)))

              ;; Add server
              (badb-config-add-mcp-server! cfg "filesystem" "npx" '("-y" "@mcp/fs" ".") #:auto-start #t)
              (test-equal "mcp-servers count is 1" 1 (length (badb-config-mcp-servers cfg)))

              (let ((fs-spec (badb-config-get-mcp-server cfg "filesystem")))
                (test-assert "retrieved filesystem spec" fs-spec)
                (test-equal "command matches" "npx" (assoc-ref fs-spec 'command))
                (test-equal "args match" '("-y" "@mcp/fs" ".") (assoc-ref fs-spec 'args))
                (test-equal "auto-start is #t" #t (assoc-ref fs-spec 'auto-start)))

              ;; Add second server
              (badb-config-add-mcp-server! cfg "memory" "mcp-server-memory")
              (test-equal "mcp-servers count is 2" 2 (length (badb-config-mcp-servers cfg)))

              ;; Update existing server
              (badb-config-add-mcp-server! cfg "filesystem" "deno" '("run" "fs.ts"))
              (test-equal "count remains 2 after update" 2 (length (badb-config-mcp-servers cfg)))
              (test-equal "command updated" "deno" (assoc-ref (badb-config-get-mcp-server cfg "filesystem") 'command))

              ;; Remove server
              (badb-config-remove-mcp-server! cfg "filesystem")
              (test-equal "count is 1 after removal" 1 (length (badb-config-mcp-servers cfg)))
              (test-assert "filesystem is gone" (not (badb-config-get-mcp-server cfg "filesystem")))
              (test-assert "memory remains" (badb-config-get-mcp-server cfg "memory"))))

;;;
;;; 3. S-Expression Parsing and Serialization
;;;
(test-group "config-sexp-parsing"
            (let* ((sexp '(badb-config
                           (model
                            (name "llama-3-8b")
                            (endpoint "http://ai.lan:11434")
                            (temperature 0.4))
                           (journal
                            (path "/var/log/badb.jsonl"))
                           (mcp
                            (server "git"
                             (command "mcp-git")
                             (args "--repo" "."))
                            (server "fetch"
                             (command "uvx" "mcp-fetch"))
                            (server "jev"
                             (command "npx")
                             (args "-y" "@jkudish/jev-mcp")
                             (env (("API_KEY" . "sec123")))))))
                   (cfg (parse-config-sexp sexp)))
              (test-equal "parsed model name" "llama-3-8b" (badb-config-model-name cfg))
              (test-equal "parsed endpoint" "http://ai.lan:11434" (badb-config-model-endpoint cfg))
              (test-equal "parsed temperature" 0.4 (badb-config-model-temperature cfg))
              (test-equal "parsed journal path" "/var/log/badb.jsonl" (badb-config-journal-path cfg))
              (test-equal "parsed 3 mcp servers" 3 (length (badb-config-mcp-servers cfg)))
              (test-assert "git server present" (badb-config-get-mcp-server cfg "git"))
              (test-assert "fetch server present" (badb-config-get-mcp-server cfg "fetch"))
              (let ((jev-spec (badb-config-get-mcp-server cfg "jev")))
                (test-assert "jev server present" jev-spec)
                (test-equal "jev env matches" '(("API_KEY" . "sec123")) (assoc-ref jev-spec 'env)))

              ;; Roundtrip back to s-expression and re-parse
              (let* ((serialized (config->sexp cfg))
                     (re-parsed (parse-config-sexp serialized)))
                (test-equal "roundtripped model name" (badb-config-model-name cfg) (badb-config-model-name re-parsed))
                (test-equal "roundtripped endpoint"
                            (badb-config-model-endpoint cfg) (badb-config-model-endpoint re-parsed))
                (test-equal "roundtripped journal path"
                            (badb-config-journal-path cfg) (badb-config-journal-path re-parsed))
                (test-equal "roundtripped server count"
                            (length (badb-config-mcp-servers cfg)) (length (badb-config-mcp-servers re-parsed))))))

;;;
;;; 4. File Read and Write Persistence
;;;
(test-group "config-file-io"
            (let* ((tmp-path (string-append "/tmp/badb-test-config-" (number->string (current-time)) ".scm"))
                   (cfg (make-badb-config
                          #:model-name "persisted-model"
                          #:model-endpoint "http://localhost:9999"
                          #:journal-path ".badb/test-jrn.jsonl")))
              (badb-config-add-mcp-server! cfg "mock-fs" "npx" '("mock"))

              ;; Write file
              (test-assert "write-config-file succeeds" (write-config-file cfg tmp-path))
              (test-assert "config file exists on disk" (file-exists? tmp-path))

              ;; Read file
              (let ((loaded (read-config-file tmp-path)))
                (test-assert "read-config-file returns config" (badb-config? loaded))
                (test-equal "loaded model name matches" "persisted-model" (badb-config-model-name loaded))
                (test-equal "loaded endpoint matches" "http://localhost:9999" (badb-config-model-endpoint loaded))
                (test-assert "loaded mcp server exists" (badb-config-get-mcp-server loaded "mock-fs"))
                (test-equal "source path is recorded" tmp-path (badb-config-source-path loaded)))))

;;;
;;; 5. Configuration Merging (Hierarchical Resolution)
;;;
(test-group "config-merging"
            (let ((global-cfg (make-badb-config
                                #:model-name "global-model"
                                #:model-endpoint "http://global-server:8000"
                                #:journal-path "/global/jrn.jsonl"))
                  (local-cfg (make-badb-config
                               #:model-name "project-model"
                               #:model-endpoint #f
                               #:journal-path ".badb/local.jsonl")))
              ;; Global has servers: git, memory
              (badb-config-add-mcp-server! global-cfg "git" "mcp-git" '("global-args"))
              (badb-config-add-mcp-server! global-cfg "memory" "mcp-memory")

              ;; Local has servers: git (overridden with local args), project-db (new)
              (badb-config-add-mcp-server! local-cfg "git" "mcp-git" '("local-args"))
              (badb-config-add-mcp-server! local-cfg "project-db" "sqlite-mcp" '("dev.db"))

              (let ((merged (merge-configs global-cfg local-cfg)))
                ;; Local overrides global model name
                (test-equal "local model-name overrides global" "project-model" (badb-config-model-name merged))
                ;; Global endpoint preserved if local was #f
                (test-equal "global endpoint preserved" "http://global-server:8000" (badb-config-model-endpoint merged))
                ;; Local journal path overrides global
                (test-equal "local journal path overrides global" ".badb/local.jsonl" (badb-config-journal-path merged))

                ;; MCP servers merged:
                ;; - "git" from local
                ;; - "project-db" from local
                ;; - "memory" retained from global
                (test-equal "merged mcp servers count is 3" 3 (length (badb-config-mcp-servers merged)))
                (test-equal "git server has local args"
                            '("local-args") (assoc-ref (badb-config-get-mcp-server merged "git") 'args))
                (test-assert "project-db is present" (badb-config-get-mcp-server merged "project-db"))
                (test-assert "global memory server is preserved" (badb-config-get-mcp-server merged "memory")))))

(test-group "config-providers"
            (let*
                ((sexp
                   '(badb-config
                     (model (name "default-model") (endpoint "http://localhost:8000"))
                     (options
                      (providers
                       (lmstudio (endpoint "http://127.0.0.1:1234/v1")
                        (api-key "lm-studio")
                        (models ("meta-llama-3.1-8b-instruct" "qwen2.5-coder")))
                       (ollama (endpoint "http://127.0.0.1:11434/v1")
                        (api-key "ollama")
                        (models "llama3.2"))))))
                 (cfg (parse-config-sexp sexp)))
              (test-assert
                "badb-config-providers returns list of providers"
                (pair? (badb-config-providers cfg)))
              (test-equal "badb-config-providers count is 2"
                          2
                          (length (badb-config-providers cfg)))
              (test-assert
                "badb-config-get-provider finds lmstudio by symbol"
                (badb-config-get-provider cfg 'lmstudio))
              (test-assert
                "badb-config-get-provider finds lmstudio by string"
                (badb-config-get-provider cfg "lmstudio"))
              (test-assert
                "badb-config-get-provider returns #f for unknown provider"
                (not (badb-config-get-provider cfg "nonexistent")))
              (test-assert "switch to lmstudio succeeds"
                           (badb-config-switch-provider! cfg "lmstudio"))
              (test-equal
                "active endpoint switched to lmstudio"
                "http://127.0.0.1:1234/v1"
                (badb-config-model-endpoint cfg))
              (test-equal
                "active model switched to first model in lmstudio list"
                "meta-llama-3.1-8b-instruct"
                (badb-config-model-name cfg))
              (test-equal
                "active api-key switched to lmstudio key"
                "lm-studio"
                (badb-config-model-api-key cfg))
              (test-assert "switch to ollama succeeds"
                           (badb-config-switch-provider! cfg 'ollama))
              (test-equal "active endpoint switched to ollama"
                          "http://127.0.0.1:11434/v1"
                          (badb-config-model-endpoint cfg))
              (test-equal
                "active model switched to ollama string model"
                "llama3.2"
                (badb-config-model-name cfg))
              (test-assert
                "switch to unknown provider returns #f"
                (not (badb-config-switch-provider! cfg "unknown")))))

(test-group "config-resolve-provider-pure"
            (let*
                ((sexp
                   '(badb-config
                     (model (name "default-model") (endpoint "http://localhost:8000"))
                     (options
                      (providers
                       (lmstudio (endpoint "http://127.0.0.1:1234/v1")
                        (api-key "lm-studio")
                        (models ("meta-llama-3.1-8b-instruct" "qwen2.5-coder")))
                       (ollama (endpoint "http://127.0.0.1:11434/v1")
                        (api-key "ollama")
                        (models "llama3.2"))))))
                 (cfg (parse-config-sexp sexp)))
              (call-with-values
                (lambda ()
                  (badb-config-resolve-provider cfg "lmstudio"))
                (lambda (preset)
                  (test-assert "resolver finds lmstudio preset" (pair? preset))
                  (test-equal
                    "resolver endpoint is preset endpoint"
                    "http://127.0.0.1:1234/v1"
                    (assoc-ref preset 'endpoint))
                  (test-equal "resolver api-key is preset api-key"
                              "lm-studio"
                              (assoc-ref preset 'api-key))
                  (test-equal
                    "resolver model is first listed model"
                    "meta-llama-3.1-8b-instruct"
                    (assoc-ref preset 'model))))
              (call-with-values
                (lambda ()
                  (badb-config-resolve-provider cfg 'ollama))
                (lambda (preset)
                  (test-equal "resolver accepts symbol names"
                              "llama3.2"
                              (assoc-ref preset 'model))))
              (test-assert
                "resolver returns #f for unknown provider"
                (not (badb-config-resolve-provider cfg "unknown")))
              (test-equal
                "resolver does not mutate config model name"
                "default-model"
                (badb-config-model-name cfg))
              (test-equal
                "resolver does not mutate config endpoint"
                "http://localhost:8000"
                (badb-config-model-endpoint cfg))
              (test-assert
                "resolver does not mutate config api-key"
                (not (badb-config-model-api-key cfg)))))

(test-group "config-provider-endpoint-lookup"
            (let*
                ((sexp
                   '(badb-config
                     (model (name "default-model") (endpoint "http://localhost:8000"))
                     (options
                      (providers
                       (lmstudio (endpoint "http://127.0.0.1:1234/v1")
                        (api-key "lm-studio")
                        (models ("qwen3")))
                       (mistral (endpoint "https://api.mistral.ai/v1")
                        (api-key "mstrl-test")
                        (allow-missing-thinking #f)
                        (models ("mistral-large-latest")))))))
                 (cfg (parse-config-sexp sexp)))
              (test-assert "preset found by endpoint"
                           (badb-config-provider-for-endpoint cfg "https://api.mistral.ai/v1"))
              (test-assert "preset lookup by lmstudio endpoint"
                           (badb-config-provider-for-endpoint cfg "http://127.0.0.1:1234/v1"))
              (test-assert "unknown endpoint returns #f"
                           (not (badb-config-provider-for-endpoint cfg "http://nowhere:9/v1")))
              (test-assert "non-string endpoint returns #f"
                           (not (badb-config-provider-for-endpoint cfg 42)))
              (test-assert "mistral preset disables allow-missing-thinking"
                           (not (badb-config-allow-missing-thinking? cfg "https://api.mistral.ai/v1")))
              (test-assert "lmstudio preset keeps the default flag"
                           (badb-config-allow-missing-thinking? cfg "http://127.0.0.1:1234/v1"))
              (test-assert "endpoints without a preset default to the flag on"
                           (badb-config-allow-missing-thinking? cfg "http://localhost:8000"))
              ;; Switching to mistral and asking about the active endpoint
              ;; yields the strict profile.
              (badb-config-switch-provider! cfg 'mistral)
              (test-assert "active mistral endpoint is strict"
                           (not (badb-config-allow-missing-thinking?
                                  cfg (badb-config-model-endpoint cfg))))))

(test-group "config-agent-roles"
            (let*
                ((sexp
                   '(badb-config
                     (model (name "default-model") (endpoint "http://localhost:8000"))
                     (options
                      (agents
                       (synthesis
                        (provider "mistral")
                        (model "mistral-large-latest")
                        (persona "persona-synthesizer")))
                      (providers
                       (mistral (endpoint "https://api.mistral.ai/v1")
                        (api-key "mstrl-test")
                        (models ("mistral-large-latest")))))))
                 (cfg (parse-config-sexp sexp)))
              (test-assert "agents catalog present"
                           (pair? (badb-config-agents cfg)))
              (test-assert "synthesis role found by symbol"
                           (badb-config-get-agent cfg 'synthesis))
              (test-assert "synthesis role found by string"
                           (badb-config-get-agent cfg "synthesis"))
              (test-assert "unknown role returns #f"
                           (not (badb-config-get-agent cfg "reviewer")))
              (let ((role (badb-config-get-agent cfg "synthesis")))
                (test-equal "role provider field"
                            "mistral" (get-prop role 'provider #f))
                (test-equal "role model field"
                            "mistral-large-latest" (get-prop role 'model #f))
                (test-equal "role persona field"
                            "persona-synthesizer" (get-prop role 'persona #f)))
              ;; The role's provider names a real preset in the catalog.
              (test-assert "role provider resolves against provider presets"
                           (badb-config-get-provider cfg
                                                     (get-prop (badb-config-get-agent cfg "synthesis") 'provider #f)))
              ;; No agents section: empty catalog, no roles.
              (let ((bare (make-badb-config)))
                (test-equal "no agents section yields empty catalog"
                            '() (badb-config-agents bare))
                (test-assert "no roles on bare config"
                             (not (badb-config-get-agent bare "synthesis")))
                (test-equal "default synthesis model fallback"
                            "qwen3.6-35b-a3b"
                            (badb-config-synthesis-model bare))
                (badb-config-set-synthesis-model! bare "claude-3-7-sonnet")
                (test-equal "updated synthesis model"
                            "claude-3-7-sonnet"
                            (badb-config-synthesis-model bare))
                (test-equal "synthesis role model property updated"
                            "claude-3-7-sonnet"
                            (get-prop (badb-config-get-agent bare "synthesis") 'model #f)))))

(test-group "config-react-iterations"
            (let ((cfg (parse-config-sexp
                         '(badb-config
                           (options
                            (react (max-iterations 50)))))))
              (test-equal "react max-iterations read from options"
                          50 (badb-config-react-max-iterations cfg)))
            (test-assert "no react section -> unlimited (#f)"
                         (not (badb-config-react-max-iterations (make-badb-config))))
            (let ((cfg (parse-config-sexp
                         '(badb-config
                           (options
                            (react (max-iterations "lots")))))))
              (test-assert "non-numeric cap ignored -> unlimited"
                           (not (badb-config-react-max-iterations cfg))))
            (let ((cfg (parse-config-sexp
                         '(badb-config
                           (options
                            (react (max-iterations 0)))))))
              (test-assert "non-positive cap ignored -> unlimited"
                           (not (badb-config-react-max-iterations cfg)))))

;;;
;;; 6. UI Theme Configuration
;;;
(test-group "config-ui-theme"
            (let ((cfg (make-badb-config)))
              (test-assert "default ui-theme is #f" (not (badb-config-ui-theme cfg)))
              (badb-config-set-ui-theme! cfg "nord")
              (test-equal "ui-theme setter stores name" "nord" (badb-config-ui-theme cfg))
              (set-badb-config-ui-theme! cfg "paper")
              (test-equal "record setter alias works" "paper" (badb-config-ui-theme cfg))))

(test-group "config-ui-theme-parsing"
            (let ((cfg (parse-config-sexp '(badb-config
                                            (model (name "llama-3-8b"))
                                            (ui (theme "midnight"))))))
              (test-equal "parsed ui theme" "midnight" (badb-config-ui-theme cfg))
              (test-equal "parsed model name alongside ui"
                          "llama-3-8b" (badb-config-model-name cfg)))

            (let ((cfg (parse-config-sexp '(badb-config
                                            (model (name "llama-3-8b"))
                                            (journal (path "/var/log/badb.jsonl"))))))
              (test-assert "config without ui section still loads"
                           (badb-config? cfg))
              (test-assert "missing ui section yields #f theme"
                           (not (badb-config-ui-theme cfg))))

            (let ((cfg (parse-config-sexp '(badb-config (ui (theme nord))))))
              (test-equal "ui theme symbol coerced to string" "nord" (badb-config-ui-theme cfg))))

(test-group "config-ui-theme-roundtrip"
            (let* ((cfg (make-badb-config #:model-name "themed-model" #:ui-theme "solarized-dark"))
                   (serialized (config->sexp cfg)))
              (test-assert "ui section emitted when theme set"
                           (member '(ui (theme "solarized-dark")) (cdr serialized)))
              (let ((re-parsed (parse-config-sexp serialized)))
                (test-equal "roundtripped ui theme preserved"
                            "solarized-dark" (badb-config-ui-theme re-parsed))
                (test-equal "roundtripped model name preserved"
                            "themed-model" (badb-config-model-name re-parsed))))

            (let* ((cfg (make-badb-config))
                   (serialized (config->sexp cfg)))
              (test-assert "no ui section when theme unset"
                           (not (member 'ui (map car (cdr serialized))))))

            ;; Overlay onto a base config preserves the base ui theme
            (let* ((base (make-badb-config #:ui-theme "nord"))
                   (cfg (parse-config-sexp '(badb-config (journal (path "/tmp/j.jsonl"))) base)))
              (test-equal "parse overlay preserves base ui theme"
                          "nord" (badb-config-ui-theme cfg)))

            ;; Merging: overlay wins, base preserved when overlay unset
            (let ((base (make-badb-config #:ui-theme "badb-dark"))
                  (overlay (make-badb-config #:ui-theme "paper"))
                  (empty (make-badb-config)))
              (test-equal "overlay ui theme wins in merge"
                          "paper" (badb-config-ui-theme (merge-configs base overlay)))
              (test-equal "base ui theme kept when overlay unset"
                          "badb-dark" (badb-config-ui-theme (merge-configs base empty)))))

(test-group "load-config-hierarchical-files"
            (let ((gpath "/tmp/badb-test-global-cfg.scm")
                  (lpath "/tmp/badb-test-local-cfg.scm"))
              (call-with-output-file gpath
                                     (lambda (p)
                                       (write '(badb-config
                                                (model (name "global-default")
                                                 (endpoint "http://global-host:9000")
                                                 (temperature 0.25))
                                                (journal (path "/var/log/global-jrn.jsonl")))
                                              p)))
              ;; Local config only overrides model name; global endpoint, temperature, and journal must survive
              (call-with-output-file lpath
                                     (lambda (p)
                                       (write '(badb-config
                                                (model (name "local-override")))
                                              p)))
              (let ((loaded (load-config #:global-path gpath #:local-path lpath)))
                (test-equal "local model name wins" "local-override" (badb-config-model-name loaded))
                (test-equal "global endpoint preserved when omitted in local file"
                            "http://global-host:9000" (badb-config-model-endpoint loaded))
                (test-equal "global temperature preserved when omitted in local file"
                            0.25 (badb-config-model-temperature loaded))
                (test-equal "global journal path preserved when omitted in local file"
                            "/var/log/global-jrn.jsonl" (badb-config-journal-path loaded)))
              (when (file-exists? gpath) (delete-file gpath))
              (when (file-exists? lpath) (delete-file lpath))))

(test-group "api-key-leakage-and-context-limits"
            ;; Switching from a provider with an api-key to one without must clear api-key
            (let*
                ((sexp
                   '(badb-config
                     (model (name "gpt-4")
                      (endpoint "https://api.openai.com/v1")
                      (api-key "sk-secret"))
                     (options
                      (providers
                       (openai (endpoint "https://api.openai.com/v1")
                        (api-key "sk-secret")
                        (models ("gpt-4")))
                       (local (endpoint "http://127.0.0.1:11434/v1")
                        (models ("qwen3.6-35b-a3b"))
                        (context-limits ("qwen3.6-35b-a3b" 262144)))))))
                 (cfg (parse-config-sexp sexp)))
              (test-equal "initial api-key is set"
                          "sk-secret"
                          (badb-config-model-api-key cfg))
              (test-assert "switch to local provider succeeds"
                           (badb-config-switch-provider! cfg 'local))
              (test-equal
                "api-key cleared when new provider has none"
                #f
                (badb-config-model-api-key cfg))
              (test-equal "context-limit supports list form"
                          262144
                          (badb-config-model-context-limit cfg
                                                           "http://127.0.0.1:11434/v1"
                                                           "qwen3.6-35b-a3b"))
              (let ((serialized (config->sexp cfg)))
                (test-assert "config->sexp omits unset api-key"
                             (not (assq 'api-key (cdr (assq 'model (cdr serialized))))))))
            ;; Merging configs with different endpoints must not leak base api-key
            (let*
                ((base
                   (make-badb-config #:model-endpoint
                                     "https://api.openai.com/v1"
                                     #:model-api-key
                                     "sk-secret"))
                 (overlay
                   (make-badb-config #:model-endpoint
                                     "http://127.0.0.1:11434/v1"
                                     #:model-api-key
                                     #f))
                 (merged (merge-configs base overlay)))
              (test-equal
                "endpoint change does not inherit base api-key"
                #f
                (badb-config-model-api-key merged))))

(test-group "options-dedup"
            ;; Regression: options used to accumulate duplicate keys on every
            ;; load/merge/save round-trip (providers 4x, harness-agent 2x in
            ;; real-world configs), growing config files without bound.
            (let*
                ((base
                   (make-badb-config #:options
                                     '((providers (mistral (api-key "base-secret")))
                                       (harness-agent "base-agent")
                                       (agents (subagent (model "m1"))))))
                 (overlay
                   (make-badb-config #:options
                                     '((providers (openai (api-key "ov-secret")))
                                       (harness-agent "ov-agent")
                                       (extra (only . overlay))))))
              (let ((merged (merge-configs base overlay)))
                (test-equal "merge dedups options by key"
                            4
                            (length (badb-config-options merged)))
                (test-equal "overlay providers wins"
                            '(providers (openai (api-key "ov-secret")))
                            (assq 'providers (badb-config-options merged)))
                (test-equal "overlay harness-agent wins"
                            "ov-agent"
                            (cadr (assq 'harness-agent (badb-config-options merged))))
                (test-equal "overlay-only key retained"
                            '((only . overlay))
                            (cdr (assq 'extra (badb-config-options merged)))))
              ;; Dedup also applies within a single list (already-corrupted files).
              (let ((cfg (parse-config-sexp
                           '(badb-config
                             (options
                              (providers (mistral (api-key "sk-1")))
                              (harness-agent "a")
                              (providers (mistral (api-key "sk-1")))
                              (providers (mistral (api-key "sk-1"))))))))
                (test-equal "parse dedups duplicate keys within one options block"
                            2
                            (length (badb-config-options cfg)))
                (test-equal "first occurrence kept"
                            "a"
                            (cadr (assq 'harness-agent (badb-config-options cfg))))))
            ;; Multiple (options ...) forms: first form keeps precedence.
            (let ((cfg (parse-config-sexp
                         '(badb-config
                           (options (react (max-iterations 5)))
                           (options (react (max-iterations 9)))))))
              (test-equal "earlier options form wins on key conflict"
                          5
                          (badb-config-react-max-iterations cfg))))

(test-group "geasa-config"
            (let* ((tmp-dir (mkdtemp "/tmp/badb-cfg-XXXXXX"))
                   (global-path (string-append tmp-dir "/global.scm"))
                   (local-path (string-append tmp-dir "/local.scm"))
                   (gcfg (make-badb-config))
                   (lcfg (make-badb-config)))
              (badb-config-add-geasa! gcfg '((url . "https://example.com/u.git")
                                             (path . "src/geasa/foo")
                                             (ref . "main")))
              (badb-config-set-geasa-update! gcfg '((mode . auto) (ttl-hours . 12)))
              (write-config-file gcfg global-path)
              (badb-config-add-geasa! lcfg '((url . "https://example.com/p.git")
                                             (path . "geasa/bar")
                                             (pin . #t)
                                             (enabled . #f)))
              (badb-config-set-geasa-update! lcfg '((mode . manual) (ttl-hours . 48)))
              (write-config-file lcfg local-path)
              (let ((loaded (load-config #:global-path global-path #:local-path local-path)))
                (test-equal "merged geasa count" 2 (length (badb-config-geasa loaded)))
                (test-equal "user scope geasa count" 1 (length (badb-config-geasa loaded #:scope 'user)))
                (test-equal "project scope geasa count" 1 (length (badb-config-geasa loaded #:scope 'project)))
                (test-equal "user geasa-update mode" 'auto
                            (assoc-ref (badb-config-geasa-update loaded #:scope 'user) 'mode))
                (test-equal "project geasa-update mode" 'manual
                            (assoc-ref (badb-config-geasa-update loaded #:scope 'project) 'mode))
                (test-equal "project geasa-update ttl" 48
                            (assoc-ref (badb-config-geasa-update loaded #:scope 'project) 'ttl-hours)))
              (system* "rm" "-rf" tmp-dir)))

(test-group "config-mcp-http-transport"
            (let*
                ((sexp
                   '(badb-config
                     (mcp
                      (server "remote"
                       (transport http)
                       (url "https://mcp.example.com/rpc")
                       (headers ("authorization" . "Bearer tok"))
                       (auto-start #t)))))
                 (cfg (parse-config-sexp sexp))
                 (srv (badb-config-get-mcp-server cfg "remote")))
              (test-assert "remote server parsed" srv)
              (test-eq "transport is http" 'http (assoc-ref srv 'transport))
              (test-equal "url matches" "https://mcp.example.com/rpc" (assoc-ref srv 'url))
              (test-assert "auto-start is #t" (assoc-ref srv 'auto-start))
              (let*
                  ((re-parsed (parse-config-sexp (config->sexp cfg)))
                   (re-srv (badb-config-get-mcp-server re-parsed "remote")))
                (test-eq "round-trip transport is http" 'http (assoc-ref re-srv 'transport))
                (test-equal "round-trip url matches"
                            "https://mcp.example.com/rpc"
                            (assoc-ref re-srv 'url)))))

(test-group
  "config-agents-personas-agentic-tools-crud"
  (let ((cfg (make-badb-config)))
    (test-equal "default harness agent is badb"
                "badb"
                (badb-config-harness-agent cfg))
    (badb-config-set-harness-agent! cfg "custom-main")
    (test-equal
      "harness agent stays badb regardless of config option"
      "badb"
      (badb-config-harness-agent cfg))
    (badb-config-set-provider! cfg
                               "my-prov"
                               '((endpoint "http://localhost:1234/v1") (models ("m1" "m2"))))
    (test-equal "provider created"
                "http://localhost:1234/v1"
                (get-prop (badb-config-get-provider cfg "my-prov") 'endpoint #f))
    (badb-config-delete-provider! cfg "my-prov")
    (test-equal "provider deleted" #f (badb-config-get-provider cfg "my-prov"))
    (badb-config-set-agent! cfg "badb" '((provider "my-prov") (model "m1")))
    (test-equal "agent created"
                "m1"
                (get-prop (badb-config-get-agent cfg "badb") 'model #f))
    (badb-config-delete-agent! cfg "badb")
    (test-equal "agent deleted" #f (badb-config-get-agent cfg "badb"))
    (badb-config-set-persona! cfg
                              "reviewer"
                              '((identity "Review carefully.") (directives ("scheme-structural-editing"))))
    (test-equal "persona created"
                "Review carefully."
                (get-prop (badb-config-get-persona cfg "reviewer") 'identity #f))
    (badb-config-delete-persona! cfg "reviewer")
    (test-equal "persona deleted" #f (badb-config-get-persona cfg "reviewer"))
    (badb-config-set-agentic-tool! cfg
                                   "my_tool"
                                   '((agent "badb") (persona "reviewer") (geasa ("agents-subagent"))))
    (test-equal "agentic-tool created"
                "badb"
                (get-prop (badb-config-get-agentic-tool cfg "my_tool") 'agent #f))
    (badb-config-delete-agentic-tool! cfg "my_tool")
    (test-equal "agentic-tool deleted"
                #f
                (badb-config-get-agentic-tool cfg "my_tool"))))

(test-group
  "agent-inheritance-and-default-subagent"
  (let ((cfg
          (make-badb-config #:options
                            '((agents
                               (subagent (provider "fast-prov") (model "sub-model"))
                               (code_review (extends "subagent") (model "review-model"))
                               (verify_tests (extends "none") (model "only-test-model"))
                               (cycle_a (extends "cycle_b"))
                               (cycle_b (extends "cycle_a")))))))
    (test-equal "unmodified default subagent inherits provider from subagent"
                "fast-prov"
                (get-prop (badb-config-resolve-agent cfg "extract_chunks") 'provider #f))
    (test-equal "unmodified default subagent inherits model from subagent"
                "sub-model"
                (get-prop (badb-config-resolve-agent cfg "extract_chunks") 'model #f))
    (test-equal "extended agent inherits provider from base"
                "fast-prov"
                (get-prop (badb-config-resolve-agent cfg "code_review") 'provider #f))
    (test-equal "extended agent overrides model"
                "review-model"
                (get-prop (badb-config-resolve-agent cfg "code_review") 'model #f))
    (test-equal "extends none opts out of subagent inheritance"
                #f
                (get-prop (badb-config-resolve-agent cfg "verify_tests") 'provider #f))
    (test-equal "cycle does not infinite loop"
                "cycle_b"
                (get-prop (badb-config-resolve-agent cfg "cycle_a") 'extends #f))))

(spec-end)
(spec-exit)
