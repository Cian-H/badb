;;; badb — Investigator-Agent Persona
;;;
;;; The identity of the read-only research sub-agent used by `investigate`
;;; and `investigate_parallel`, served through the generic persona service
;;; from persona-base.

(define-module (geasa persona-investigator plugin)
               #:use-module (geasa persona-base plugin)
               #:export (persona-id
                          persona-identity
                          persona-identity-file
                          persona-prompt))

(define %service (make-persona-service "investigator"))

(define (persona-id)
        "Identifier of this persona."
        (persona-service-id %service))

(define (persona-identity-file)
        "Path of the canonical persona text within this bundle."
        (persona-service-identity-file %service))

(define (persona-identity)
        "The investigator persona: the content of prompts/identity.md."
        (persona-service-identity %service))

(define (persona-prompt)
        "The full investigator prompt."
        (persona-service-prompt %service))
