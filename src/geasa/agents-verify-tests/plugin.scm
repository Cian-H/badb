;;; badb — Test-Execution Delegation Tool (`verify_tests`)
;;;
;;; Literature basis (Delegent): offloading noisy test execution and failure
;;; diagnosis to an isolated sub-agent cuts frontier test runs from ~8 to 1-2
;;; and prevents raw test logs from compounding frontier context costs.

(define-module (geasa agents-verify-tests plugin)
               #:use-module (ice-9 format)
               #:use-module (ice-9 optargs)
               #:use-module (srfi srfi-13)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa agents-subagent plugin)
               #:use-module (geasa agents-tool plugin)
               #:export (%default-verify-tests-tools
                          %verify-tests-tool-schema
                          make-verify-tests-tool
                          register-verify-tests-tool!))

(define %default-verify-tests-tools
        '("bash" "ctx_exec" "ctx_search" "read_file" "fs-read-file"
          "find_symbol" "symbols_overview"))

(define %verify-tests-tool-schema
        `((name . "verify_tests")
          (description . "Delegate test suite execution and failure diagnosis to an isolated sub-agent. Absorbs verbose test logs and returns only pass/fail status, failing test names, error lines, and root-cause locations.")
          (parameters .
                      ((type . "object")
                       (properties .
                                   ((command . ((type . "string") (description . "Test command or suite target to execute (e.g. './scripts/test' or 'pytest -q')")))
                                    (focus . ((type . "string") (description . "Optional failing test name, module, or diagnostic focus")))
                                    (allowed_tools . ((type . "array") (items . ((type . "string"))) (description . "Optional tool names to grant")))
                                    (max_iterations . ((type . "integer") (description . "Max ReAct iterations (default: unlimited)")))))
                       (required . #("command"))))))

(define (build-verify-tests-prompt command focus)
        "Construct a focused test-execution prompt for COMMAND and optional FOCUS."
        (if (and (string? focus) (not (string-null? (string-trim-both focus))))
          (format #f "Run the following test command and diagnose any failures:\n\nCommand: ~a\nFocus: ~a\n\nReturn a concise report with pass/fail status, counts, failing test names, and exact error/file:line locations."
                  command focus)
          (format #f "Run the following test command and diagnose any failures:\n\nCommand: ~a\n\nReturn a concise report with pass/fail status, counts, failing test names, and exact error/file:line locations."
                  command)))

(define*
  (make-verify-tests-tool #:key
                          (parent-reg #f)
                          (default-allowed-tools %default-verify-tests-tools)
                          (journal-dir ".badb/journal/subagents"))
  "Construct the 'verify_tests' <agentic-tool> bound to persona-test-runner."
  (make-agentic-tool #:name
                     "verify_tests"
                     #:persona-name
                     "verify_tests"
                     #:default-persona-id
                     "persona-test-runner"
                     #:schema
                     %verify-tests-tool-schema
                     #:runner
                     (lambda (persona client args)
                       (with-tool-args args
                                       ((command command "") (focus focus #f)
                                        (tools-raw allowed_tools #f)
                                        (max-iter max_iterations #f))
                                       (if
                                           (or (not (string? command)) (string-null? (string-trim-both command)))
                                         "Error: verify_tests requires a non-empty 'command' string."
                                         (let*
                                             ((ext? (agentic-tool-external? persona))
                                              (remote (agentic-tool-remote persona))
                                              (tools
                                                (if ext?
                                                  '()
                                                  (normalize-string-list tools-raw default-allowed-tools)))
                                              (prompt (build-verify-tests-prompt command focus)))
                                           (run-subagent prompt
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
                                                         remote)))))))

(define* (register-verify-tests-tool! reg
                                      #:key
                                      (client #f)
                                      (config #f)
                                      (journal-dir ".badb/journal/subagents")
                                      (default-allowed-tools %default-verify-tests-tools))
         "Register 'verify_tests' in REG as an <agentic-tool>."
         (register-agentic-tool!
           reg
           (make-verify-tests-tool #:parent-reg reg
                                   #:default-allowed-tools default-allowed-tools
                                   #:journal-dir journal-dir)
           #:client client
           #:config config))
