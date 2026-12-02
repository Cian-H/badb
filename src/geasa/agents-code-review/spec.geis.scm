;;; spec.geis.scm — Contract tests for (geasa agents-code-review plugin)

(define-module (test agents-code-review-spec)
               #:use-module (srfi srfi-64)
               #:use-module (web response)
               #:use-module (json)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (geasa foundation-config plugin)
               #:use-module (geasa providers-model common)
               #:use-module (geasa providers-model mock)
               #:use-module (geasa agents-tool plugin)
               #:use-module (geasa agents-code-review plugin))

(spec-begin "agents-code-review")

(test-group "code-review-schema-and-defaults"
            (test-equal "tool schema name is code_review"
                        "code_review"
                        (assoc-ref %code-review-tool-schema 'name))
            (test-assert "default tools include read_file and git_diff"
                         (and (member "read_file" %default-code-review-tools)
                              (member "git_diff" %default-code-review-tools)))
            (test-assert "default tools exclude write_file, edit_file, and bash"
                         (and (not (member "write_file" %default-code-review-tools))
                              (not (member "edit_file" %default-code-review-tools))
                              (not (member "bash" %default-code-review-tools)))))

(test-group "code-review-persona-binding"
            (let* ((tool (make-code-review-tool))
                   (resolved (agentic-tool-resolve-binding tool (make-badb-config))))
              (test-equal "default persona is persona-reviewer"
                          "persona-reviewer"
                          (assoc-ref resolved 'persona-id))
              (test-assert "persona-text resolved"
                           (string-contains (assoc-ref resolved 'persona-text) "read-only code review"))))

(test-group "code-review-single-and-parallel-execution"
            (let* ((journal-dir (mkdtemp "/tmp/badb-code-review-XXXXXX"))
                   (client (make-model-client #:endpoint "http://mock/v1"
                                              #:api-key "mock-key"
                                              #:model "mock-model"))
                   (call-count 0)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! call-count (+ call-count 1))
                              (let ((resp-body
                                      (scm->json-string
                                        '((choices . #(((message . ((role . "assistant")
                                                                    (content . "MEDIUM: Missing null check in foo.scm:10"))))))))))
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry)))
              (parameterize ((current-http-post mock-poster))
                            (register-code-review-tool! reg
                                                        #:client client
                                                        #:config (make-badb-config)
                                                        #:journal-dir journal-dir)
                            (let ((fn (registry-lookup reg "code_review")))
                              (test-assert "code_review registered" (procedure? fn))
                              (test-assert "empty target returns error"
                                           (string-contains (fn '((target . ""))) "Error:"))
                              (let ((single-res (fn '((target . "src/foo.scm")))))
                                (test-assert "single-pass review returns findings"
                                             (string-contains single-res "foo.scm:10"))
                                (test-equal "single-pass made 1 model call" 1 call-count))
                              (set! call-count 0)
                              (let ((par-res (fn '((target . "git diff HEAD~1")
                                                   (aspects . #("correctness" "security"))))))
                                (test-assert "parallel review includes aspect headers"
                                             (and (string-contains par-res "correctness")
                                                  (string-contains par-res "security")))
                                (test-equal "parallel 2-aspect review made 2 model calls" 2 call-count))))))

(spec-end)
(spec-exit)
