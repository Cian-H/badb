;;; spec.geis.scm — Contract tests for (geasa persona-test-runner plugin)

(define-module (test persona-test-runner-spec)
               #:use-module (srfi srfi-64)
               #:use-module (badb spec)
               #:use-module (ice-9 textual-ports)
               #:use-module (geasa persona-test-runner plugin))

(spec-begin "persona-test-runner")

(test-group "persona-test-runner-content"
            (test-equal "persona id is test-runner" "test-runner" (persona-id))

            (let ((identity (persona-identity)))
              (test-assert "identity is a non-empty string"
                           (and (string? identity) (> (string-length identity) 0)))
              (test-assert "identity names test-execution role"
                           (string-contains identity "test-execution"))
              (test-assert "identity forbids modifying files"
                           (string-contains identity "Do not modify any files"))))

(test-group "persona-test-runner-pinned-file-contract"
            (test-assert "identity file is part of the bundle"
                         (file-exists? (spec-bundle-ref "prompts/identity.md")))
            (test-equal "identity file is the canonical persona text"
                        (string-trim-right
                          (call-with-input-file (spec-bundle-ref "prompts/identity.md")
                                                (lambda (port)
                                                  (set-port-encoding! port "UTF-8")
                                                  (get-string-all port)))
                          #\newline)
                        (persona-identity))
            (test-assert "served identity resolves to a file inside this bundle"
                         (string=? (spec-bundle-ref "prompts/identity.md")
                                   (persona-identity-file))))

(test-group "persona-test-runner-stability"
            (test-equal "identity and prompt are stable across calls"
                        (persona-identity) (persona-prompt)))

(spec-end)
(spec-exit)
