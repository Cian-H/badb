(define-module (geasa persona-base plugin)
               #:use-module
               (ice-9 format)
               #:use-module
               (ice-9 optargs)
               #:use-module
               (ice-9 textual-ports)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-9)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:export
               (<persona-service> make-persona-service
                                  persona-service?
                                  persona-service-id
                                  persona-service-directives
                                  persona-service-identity
                                  persona-service-identity-file
                                  persona-service-directive-text
                                  persona-service-prompt
                                  persona-prompt-text
                                  resolve-persona))

(define-record-type <persona-service>
                    (%make-persona-service id rel-path directives file-cache identity-cache
                                           directive-cache)
                    persona-service?
                    (id persona-service-id)
                    (rel-path persona-service-rel-path)
                    (directives persona-service-directives)
                    (file-cache persona-service-file-cache set-persona-service-file-cache!)
                    (identity-cache persona-service-identity-cache set-persona-service-identity-cache!)
                    (directive-cache persona-service-directive-cache set-persona-service-directive-cache!))

(define* (make-persona-service id #:key (identity-rel-path #f) (directives '()))
         "Build the persona service for persona ID (e.g. \"badb\" for the
persona-badb bundle).  The canonical persona text is the bundle's
prompts/identity.md, resolved against the load path exactly as the
module itself was; pass #:identity-rel-path to override the location
(bundles testing this service with their own fixture use this).
DIRECTIVES is a list of shared persona features (by name, from this
bundle's prompts/directives/<name>.md library) composed after the
identity by PERSONA-SERVICE-PROMPT."
         (unless (and (string? id) (not (string-null? id)))
           (error "make-persona-service: id must be a non-empty string"))
         (let ((rel (or identity-rel-path
                        (format #f "geasa/persona-~a/prompts/identity.md" id))))
           (unless (and (string? rel) (not (string-null? rel)))
             (error "make-persona-service: identity-rel-path must be a non-empty string"))
           (unless (and (list? directives) (every (lambda (d)
                                                    (and (string? d)
                                                         (not (string-null? d))))
                                                  directives))
             (error "make-persona-service: directives must be a list of names"))
           ;; Fail fast: every declared directive must resolve from this
           ;; bundle's directive library, so a misconfigured persona errors at
           ;; module load instead of at prompt-assembly time.
           (for-each
             (lambda (name)
               (unless (search-path %load-path
                                    (format #f "geasa/persona-base/prompts/directives/~a.md"
                                            name))
                 (error (format #f "make-persona-service: no such directive: ~a" name))))
             directives)
           (%make-persona-service id rel directives #f #f '())))

(define (persona-service-identity-file service)
        "Path of the canonical persona text: the identity file of the persona
bundle, resolved against the load path.  Throws when not found."
        (or (persona-service-file-cache service)
            (begin
              (set-persona-service-file-cache!
                service
                (or (search-path %load-path (persona-service-rel-path service))
                    (error (format #f "persona ~a: ~a not found on the load path"
                                   (persona-service-id service)
                                   (persona-service-rel-path service)))))
              (persona-service-file-cache service))))

(define (read-utf8-trimmed path)
        (string-trim-right
          (call-with-input-file path
                                (lambda (port)
                                  (set-port-encoding! port "UTF-8")
                                  (get-string-all port)))
          #\newline))

(define (file-fingerprint path)
        "Return a (mtime . size) fingerprint of the file at PATH, or #f when it
cannot be stat'ed.  Used to key persona text caches so that editing a
persona file invalidates the cached text."
        (catch #t
          (lambda ()
            (let ((st (stat path))) (cons (stat:mtime st) (stat:size st))))
          (lambda _
            #f)))

(define (persona-service-identity service)
        "The persona: the content of the bundle's identity file with any
trailing newline trimmed.  Throws when the file is unreadable.  The cache
is keyed by the file's (mtime . size) fingerprint, so editing the identity
file invalidates the cached text."
        (let*
            ((file (persona-service-identity-file service))
             (fp (file-fingerprint file))
             (cached (persona-service-identity-cache service)))
          (if (and cached (equal? (car cached) fp))
            (cdr cached)
            (let ((text (read-utf8-trimmed file)))
              (set-persona-service-identity-cache! service (cons fp text))
              text))))

(define (persona-service-directive-file service name)
        "Path of the shared directive NAME from this bundle's directive
library, resolved against the load path.  Throws when not found."
        (or (search-path %load-path
                         (format #f "geasa/persona-base/prompts/directives/~a.md" name))
            (error (format #f "persona ~a: no such directive: ~a"
                           (persona-service-id service) name))))

(define
  (persona-service-directive-text service name)
  "The text of shared directive NAME, or #f when the persona does not
include it.  Cached entries are keyed by the directive file's
(mtime . size) fingerprint, so editing a directive file invalidates the
cached text."
  (if
      (member name (persona-service-directives service))
    (let*
        ((file (persona-service-directive-file service name))
         (fp (file-fingerprint file))
         (cached (assoc name (persona-service-directive-cache service))))
      (if (and cached (equal? (car (cdr cached)) fp))
        (cdr (cdr cached))
        (let ((text (read-utf8-trimmed file)))
          (set-persona-service-directive-cache! service
                                                (assoc-set! (persona-service-directive-cache service) name (cons fp text)))
          text)))
    #f))

(define (persona-service-prompt service)
        "The full persona prompt: the identity followed by every directive
the persona includes, in declaration order."
        (string-join
          (cons (persona-service-identity service)
                (filter-map (lambda (name)
                              (persona-service-directive-text service name))
                            (persona-service-directives service)))
          "\n\n"))
(define (persona-prompt-text persona-id)
        "Serve the composed persona prompt of the PERSONA-ID geasa bundle
(identity plus its declared directives), falling back to the bare
identity when the bundle exports no persona-prompt.  Accepts either
\"persona-<name>\" or \"<name>\".  Throws when the bundle is not
resolvable or exports neither persona-prompt nor persona-identity as a
procedure."
        (let*
            ((mod-name
               (if (string-prefix? "persona-" persona-id)
                 persona-id
                 (string-append "persona-" persona-id)))
             (mod (resolve-interface `(geasa ,(string->symbol mod-name) plugin)))
             (prompt-fn (module-ref mod 'persona-prompt #f))
             (identity-fn (module-ref mod 'persona-identity #f)))
          (cond
            ((procedure? prompt-fn) (prompt-fn))
            ((procedure? identity-fn) (identity-fn))
            (else
              (error
                (format #f
                        "persona ~a: bundle exports neither a persona-prompt nor a persona-identity procedure"
                        mod-name))))))

(define*
  (resolve-persona config name #:key (default-persona #f) (agent-name #f))
  "Resolve persona/agent NAME from CONFIG into an alist:
((name . str) (persona-id . id-or-#f) (persona-text . text-or-#f)
 (provider . name) (endpoint . url) (api-key . key) (model . name)).
Checks (personas ...) in CONFIG for custom personas before resolving a
persona-* bundle.  Falls back to DEFAULT-PERSONA when CONFIG specifies no
persona."
  (let*
      ((agent-key (or agent-name name))
       (entry (or (badb-config-resolve-agent config agent-key) '()))
       (persona-id (or (get-prop entry 'persona #f) default-persona))
       (custom-persona (and persona-id (badb-config-get-persona config persona-id)))
       (persona-text
         (cond
           (custom-persona
             (let*
                 ((ident (or (get-prop custom-persona 'identity #f) ""))
                  (dirs (or (get-prop custom-persona 'directives #f) '()))
                  (dir-texts
                    (filter-map
                      (lambda (d)
                        (let
                            ((p
                               (search-path %load-path
                                            (format #f "geasa/persona-base/prompts/directives/~a.md" d))))
                          (and p (read-utf8-trimmed p))))
                      (if (list? dirs)
                        dirs
                        '()))))
               (string-join (cons ident dir-texts) "\n\n")))
           (persona-id (persona-prompt-text persona-id))
           (else #f)))
       (provider-name (get-prop entry 'provider #f))
       (preset (and provider-name (badb-config-get-provider config provider-name))))
    `((name .
            ,(if (symbol? name)
               (symbol->string name)
               name))
      (persona-id . ,persona-id)
      (persona-text . ,persona-text)
      (provider . ,provider-name)
      (endpoint . ,(and preset (get-prop preset 'endpoint #f)))
      (api-key . ,(and preset (get-prop preset 'api-key #f)))
      (model . ,(get-prop entry 'model #f)))))