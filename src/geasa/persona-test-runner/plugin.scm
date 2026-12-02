;;; badb — Test-Runner Persona
;;;
;;; The identity of the read/test-exec sub-agent used by `verify_tests`,
;;; served through the generic persona service from persona-base.

(define-module (geasa persona-test-runner plugin)
               #:use-module (geasa persona-base plugin)
               #:export (persona-id
                          persona-identity
                          persona-identity-file
                          persona-prompt))

(define %service (make-persona-service "test-runner"))

(define (persona-id)
        "Identifier of this persona."
        (persona-service-id %service))

(define (persona-identity-file)
        "Path of the canonical persona text within this bundle."
        (persona-service-identity-file %service))

(define (persona-identity)
        "The test-runner persona: the content of prompts/identity.md."
        (persona-service-identity %service))

(define (persona-prompt)
        "The full test-runner prompt."
        (persona-service-prompt %service))
