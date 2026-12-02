;;; spec.geis.scm — Contract tests for (geasa agents-verify-tests plugin)

(define-module (test agents-verify-tests-spec)
               #:use-module (srfi srfi-64)
               #:use-module (web response)
               #:use-module (json)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (geasa foundation-config plugin)
               #:use-module (geasa providers-model common)
               #:use-module (geasa providers-model mock)
               #:use-module (geasa agents-tool plugin)
               #:use-module (geasa agents-verify-tests plugin))

(spec-begin "agents-verify-tests")

(test-group "verify-tests-schema-and-defaults"
            (test-equal "tool schema name is verify_tests"
                        "verify_tests"
                        (assoc-ref %verify-tests-tool-schema 'name))
            (test-assert "default tools include bash for running tests"
                         (member "bash" %default-verify-tests-tools))
            (test-assert "default tools include read_file for log inspection"
                         (member "read_file" %default-verify-tests-tools))
            (test-assert "default tools exclude write_file"
                         (not (member "write_file" %default-verify-tests-tools)))
            (test-assert "default tools exclude edit_file"
                         (not (member "edit_file" %default-verify-tests-tools))))

(test-group "verify-tests-persona-binding"
            (let* ((tool (make-verify-tests-tool))
                   (resolved (agentic-tool-resolve-binding tool (make-badb-config))))
              (test-equal "default persona is persona-test-runner"
                          "persona-test-runner"
                          (assoc-ref resolved 'persona-id))
              (test-assert "persona-text resolved"
                           (string-contains (assoc-ref resolved 'persona-text) "test-execution"))))

(test-group "verify-tests-execution"
            (let* ((journal-dir (mkdtemp "/tmp/badb-verify-tests-XXXXXX"))
                   (client (make-model-client #:endpoint "http://mock/v1"
                                              #:api-key "mock-key"
                                              #:model "mock-model"))
                   (captured-body #f)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! captured-body body)
                              (let ((resp-body
                                      (scm->json-string
                                        '((choices . #(((message . ((role . "assistant")
                                                                    (content . "FAIL: test-foo in test/foo.scm:12 (expected 1, got 2)"))))))))))
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry)))
              (parameterize ((current-http-post mock-poster))
                            (register-verify-tests-tool! reg
                                                         #:client client
                                                         #:config (make-badb-config)
                                                         #:journal-dir journal-dir)
                            (let ((fn (registry-lookup reg "verify_tests")))
                              (test-assert "verify_tests registered" (procedure? fn))
                              (test-assert "empty command returns error"
                                           (string-contains (fn '((command . "  "))) "Error:"))
                              (let ((res (fn '((command . "./scripts/test") (focus . "test-foo")))))
                                (test-assert "returns concise failure report"
                                             (string-contains res "FAIL: test-foo"))
                                (test-assert "prompt includes command"
                                             (and (string? captured-body)
                                                  (string-contains captured-body "./scripts/test")))
                                (test-assert "prompt includes focus"
                                             (and (string? captured-body)
                                                  (string-contains captured-body "test-foo"))))))))

(spec-end)
(spec-exit)
