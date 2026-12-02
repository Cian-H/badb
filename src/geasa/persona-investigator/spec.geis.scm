;;; test-persona-investigator.scm — Tests for the Investigator-Agent Persona
;;; (geasa persona-investigator plugin)

(define-module (test test-persona-investigator)
               #:use-module (srfi srfi-64)
               #:use-module (badb spec)
               #:use-module (ice-9 textual-ports)
               #:use-module (geasa persona-investigator plugin))

(spec-begin "persona-investigator")

(test-group "persona-investigator-content"
            (test-equal "persona id is investigator" "investigator" (persona-id))

            (let ((identity (persona-identity)))
              (test-assert "identity is a non-empty string"
                           (and (string? identity) (> (string-length identity) 0)))
              (test-assert "identity names the research sub-agent role"
                           (string-contains identity "research sub-agent"))
              (test-assert "identity requires factual reporting"
                           (string-contains identity "directly observed in tool outputs"))))

(test-group "persona-investigator-pinned-file-contract"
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

(test-group "persona-investigator-stability"
            (test-equal "identity and prompt are stable across calls"
                        (persona-identity) (persona-prompt)))

(spec-end)
(spec-exit)
