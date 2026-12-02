;;; badb — Code Reviewer Persona
;;;
;;; The identity of the read-only code review sub-agent used by `code_review`,
;;; served through the generic persona service from persona-base.

(define-module (geasa persona-reviewer plugin)
               #:use-module (geasa persona-base plugin)
               #:export (persona-id
                          persona-identity
                          persona-identity-file
                          persona-prompt))

(define %service (make-persona-service "reviewer"))

(define (persona-id)
        "Identifier of this persona."
        (persona-service-id %service))

(define (persona-identity-file)
        "Path of the canonical persona text within this bundle."
        (persona-service-identity-file %service))

(define (persona-identity)
        "The reviewer persona: the content of prompts/identity.md."
        (persona-service-identity %service))

(define (persona-prompt)
        "The full reviewer prompt."
        (persona-service-prompt %service))
