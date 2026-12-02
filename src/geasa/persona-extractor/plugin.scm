;;; badb — Extractor Persona
;;;
;;; The identity of the single-step chunk-extraction sub-agent used by
;;; `extract_chunks`, served through the generic persona service from persona-base.

(define-module (geasa persona-extractor plugin)
               #:use-module (geasa persona-base plugin)
               #:export (persona-id
                          persona-identity
                          persona-identity-file
                          persona-prompt))

(define %service (make-persona-service "extractor"))

(define (persona-id)
        "Identifier of this persona."
        (persona-service-id %service))

(define (persona-identity-file)
        "Path of the canonical persona text within this bundle."
        (persona-service-identity-file %service))

(define (persona-identity)
        "The extractor persona: the content of prompts/identity.md."
        (persona-service-identity %service))

(define (persona-prompt)
        "The full extractor prompt."
        (persona-service-prompt %service))
