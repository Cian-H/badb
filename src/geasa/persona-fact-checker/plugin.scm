;;; badb — Fact-Checker Persona
;;;
;;; The identity of the read-only verbatim-citation sub-agent used by
;;; `verified_lookup`, served through the generic persona service from persona-base.

(define-module (geasa persona-fact-checker plugin)
               #:use-module (geasa persona-base plugin)
               #:export (persona-id
                          persona-identity
                          persona-identity-file
                          persona-prompt))

(define %service (make-persona-service "fact-checker"))

(define (persona-id)
        "Identifier of this persona."
        (persona-service-id %service))

(define (persona-identity-file)
        "Path of the canonical persona text within this bundle."
        (persona-service-identity-file %service))

(define (persona-identity)
        "The fact-checker persona: the content of prompts/identity.md."
        (persona-service-identity %service))

(define (persona-prompt)
        "The full fact-checker prompt."
        (persona-service-prompt %service))
