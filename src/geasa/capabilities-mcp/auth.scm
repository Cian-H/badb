;;; (geasa capabilities-mcp auth) — MCP Authorization Extensions
;;;
;;; Implements OAuth 2.1 Authorization Code + PKCE (S256), RFC 9728 Protected
;;; Resource Metadata + OIDC/OAuth2 Discovery, OAuth Client Credentials
;;; (stable extension), and Enterprise-Managed Authorization (EMA / RFC 8693
;;; Token Exchange) with an in-memory token cache and 401 challenge handling.

(define-module (geasa capabilities-mcp auth)
               #:use-module
               (badb kernel digest)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (json)
               #:use-module
               (ice-9 format)
               #:use-module
               (rnrs bytevectors)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-13)
               #:use-module
               (web client)
               #:use-module
               (web http)
               #:use-module
               (web response)
               #:use-module
               (web uri)
               #:export
               (current-mcp-auth-http-get
                 current-mcp-auth-http-post
                 current-mcp-auth-code-handler
                 parse-www-authenticate
                 base64url-encode
                 generate-pkce-pair
                 build-authorization-url
                 mcp-auth-discover-metadata
                 fetch-client-credentials-token
                 exchange-authorization-code
                 exchange-enterprise-token
                 refresh-oauth-token
                 mcp-auth-token-cache-get
                 mcp-auth-token-cache-set!
                 mcp-auth-token-cache-clear!
                 mcp-auth-resolve-token!
                 mcp-auth-handle-401!))

;;;
;;; Parameterizable HTTP & Interactive Auth Hooks
;;;
(define (default-auth-http-get url headers)
        (define (normalize-hdr p)
                (let
                    ((k
                       (if (symbol? (car p))
                         (car p)
                         (string->symbol (string-downcase (ensure-string (car p))))))
                     (v (cdr p)))
                  (cond
                    ((valid-header? k v) (cons k v))
                    ((and (eq? k 'accept) (list? v) (every symbol? v)) (cons 'accept (map list v)))
                    ((string? v)
                      (catch #t
                        (lambda ()
                          (cons k (parse-header k v)))
                        (lambda _
                          (cons k v))))
                    (else (cons k v)))))
        (call-with-values
          (lambda ()
            (http-get (string->uri url)
                      #:headers
                      (map normalize-hdr (or headers '()))
                      #:streaming?
                      #f))
          (lambda (resp raw-body)
            (let
                ((text
                   (cond
                     ((bytevector? raw-body) (utf8->string raw-body))
                     ((string? raw-body) raw-body)
                     (else ""))))
              (values (response-code resp) (response-headers resp) text)))))

(define
  (default-auth-http-post url body-str headers)
  (define (normalize-hdr p)
          (let
              ((k
                 (if (symbol? (car p))
                   (car p)
                   (string->symbol (string-downcase (ensure-string (car p))))))
               (v (cdr p)))
            (cond
              ((valid-header? k v) (cons k v))
              ((and (eq? k 'accept) (list? v) (every symbol? v)) (cons 'accept (map list v)))
              ((string? v)
                (catch #t
                  (lambda ()
                    (cons k (parse-header k v)))
                  (lambda _
                    (cons k v))))
              (else (cons k v)))))
  (call-with-values
    (lambda ()
      (http-post (string->uri url)
                 #:body
                 (string->utf8 body-str)
                 #:headers
                 (map normalize-hdr (or headers '()))
                 #:streaming?
                 #f))
    (lambda (resp raw-body)
      (let
          ((text
             (cond
               ((bytevector? raw-body) (utf8->string raw-body))
               ((string? raw-body) raw-body)
               (else ""))))
        (values (response-code resp) (response-headers resp) text)))))

(define current-mcp-auth-http-get (make-parameter #f))
(define current-mcp-auth-http-post (make-parameter #f))
(define current-mcp-auth-code-handler (make-parameter #f))

(define (auth-http-get url headers)
        ((or (current-mcp-auth-http-get) default-auth-http-get) url headers))

(define (auth-http-post url body-str headers)
        ((or (current-mcp-auth-http-post) default-auth-http-post) url body-str headers))

;;;
;;; Base64url & PKCE (RFC 7636 S256)
;;;
(define %b64url-alphabet
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_")

(define (base64url-encode bv)
        "Encode bytevector BV into unpadded Base64url (RFC 4648 Section 5)."
        (let* ((len (bytevector-length bv))
               (out (open-output-string)))
          (let loop ((i 0))
                    (when (< i len)
                      (let* ((b0 (bytevector-u8-ref bv i))
                             (b1 (if (< (+ i 1) len) (bytevector-u8-ref bv (+ i 1)) 0))
                             (b2 (if (< (+ i 2) len) (bytevector-u8-ref bv (+ i 2)) 0))
                             (n (+ (ash b0 16) (ash b1 8) b2))
                             (c0 (string-ref %b64url-alphabet (logand (ash n -18) #x3f)))
                             (c1 (string-ref %b64url-alphabet (logand (ash n -12) #x3f)))
                             (c2 (string-ref %b64url-alphabet (logand (ash n -6) #x3f)))
                             (c3 (string-ref %b64url-alphabet (logand n #x3f))))
                        (write-char c0 out)
                        (write-char c1 out)
                        (when (< (+ i 1) len) (write-char c2 out))
                        (when (< (+ i 2) len) (write-char c3 out))
                        (loop (+ i 3)))))
          (get-output-string out)))

(define (hex-string->bytevector hex)
        "Decode an even-length hexadecimal string HEX into a bytevector."
        (let* ((n (quotient (string-length hex) 2))
               (bv (make-bytevector n 0)))
          (let loop ((i 0))
                    (when (< i n)
                      (bytevector-u8-set!
                        bv
                        i
                        (string->number (substring hex (* 2 i) (+ (* 2 i) 2)) 16))
                      (loop (+ i 1))))
          bv))

(define* (generate-pkce-pair #:optional (verifier #f))
         "Generate a PKCE (code-verifier . code-challenge) pair using S256."
         (let* ((v (or verifier
                       (base64url-encode
                         (let ((bv (make-bytevector 32 0))
                               (rs (random-state-from-platform)))
                           (let loop ((i 0))
                                     (when (< i 32)
                                       (bytevector-u8-set! bv i (random 256 rs))
                                       (loop (+ i 1))))
                           bv))))
                (digest-hex (sha256-hex v))
                (challenge (base64url-encode (hex-string->bytevector digest-hex))))
           `((code-verifier . ,v)
             (code-challenge . ,challenge)
             (code-challenge-method . "S256"))))

;;;
;;; WWW-Authenticate & Metadata Discovery (RFC 9728 / OIDC)
;;;
(define (strip-quotes s)
        (let ((t (string-trim-both s)))
          (if (and (>= (string-length t) 2)
                   (char=? (string-ref t 0) #\")
                   (char=? (string-ref t (- (string-length t) 1)) #\"))
            (substring t 1 (- (string-length t) 1))
            t)))

(define (parse-www-authenticate header-val)
        "Parse a WWW-Authenticate Bearer header (string or Guile parsed header alist) into an alist of string parameters."
        (cond
          ((string? header-val)
            (let*
                ((trimmed (string-trim-both header-val))
                 (body
                   (if (string-prefix-ci? "bearer " trimmed)
                     (string-trim-both (substring trimmed 7))
                     trimmed))
                 (parts (string-split body #\,)))
              (filter-map
                (lambda (part)
                  (let ((eq-idx (string-index part #\=)))
                    (and eq-idx
                         (let
                             ((k (string-trim-both (substring part 0 eq-idx)))
                              (v (strip-quotes (substring part (+ eq-idx 1)))))
                           (cons k v)))))
                parts)))
          ((list? header-val)
            (let
                ((bearer-entry
                   (find
                     (lambda (item)
                       (and (pair? item)
                            (or (eq? (car item) 'bearer)
                                (and (string? (car item)) (string-ci=? (car item) "bearer")))))
                     header-val)))
              (if (and bearer-entry (list? (cdr bearer-entry)))
                (filter-map
                  (lambda (p)
                    (and (pair? p)
                         (cons (ensure-string (car p)) (strip-quotes (ensure-string (cdr p))))))
                  (cdr bearer-entry))
                '())))
          (else '())))

(define (fetch-json-url url)
        (call-with-values
          (lambda () (auth-http-get url '((accept . (application/json)))))
          (lambda (status _hdrs body)
            (if (and (>= status 200) (< status 300))
              (catch #t (lambda () (json-string->scm body)) (lambda _ #f))
              #f))))

(define (issuer-well-known-urls issuer)
        (let ((base (string-trim-right issuer #\/)))
          (list (string-append base "/.well-known/oauth-authorization-server")
                (string-append base "/.well-known/openid-configuration"))))

(define* (mcp-auth-discover-metadata resource-metadata-url #:optional (issuer-fallback #f))
         "Fetch RFC 9728 Protected Resource Metadata and OAuth2/OIDC Authorization Server
Metadata. Returns an alist with resource-metadata and auth-server-metadata."
         (let* ((prm (and (string? resource-metadata-url)
                          (fetch-json-url resource-metadata-url)))
                (auth-servers (and (list? prm) (assoc-ref prm "authorization_servers")))
                (issuer (cond
                          ((and (vector? auth-servers) (> (vector-length auth-servers) 0))
                            (vector-ref auth-servers 0))
                          ((and (list? auth-servers) (pair? auth-servers))
                            (car auth-servers))
                          (else issuer-fallback)))
                (asm (and (string? issuer)
                          (let loop ((urls (issuer-well-known-urls issuer)))
                                    (if (null? urls)
                                      #f
                                      (or (fetch-json-url (car urls))
                                          (loop (cdr urls))))))))
           `((resource-metadata . ,prm)
             (authorization-server . ,issuer)
             (auth-server-metadata . ,asm))))

;;;
;;; Form Encoding & Token Endpoint Requests
;;;
(define (encode-form-params pairs)
        (string-join
          (filter-map
            (lambda (p)
              (and (cdr p)
                   (string-append
                     (uri-encode (ensure-string (car p)))
                     "="
                     (uri-encode (ensure-string (cdr p))))))
            pairs)
          "&"))

(define* (build-authorization-url auth-endpoint
                                  #:key
                                  client-id
                                  redirect-uri
                                  (scope #f)
                                  (code-challenge #f)
                                  (code-challenge-method "S256")
                                  (state #f)
                                  (resource #f))
         "Construct an OAuth 2.1 authorization URL with PKCE parameters."
         (let ((qs (encode-form-params
                     `(("response_type" . "code")
                       ("client_id" . ,client-id)
                       ("redirect_uri" . ,redirect-uri)
                       ("scope" . ,scope)
                       ("code_challenge" . ,code-challenge)
                       ("code_challenge_method" . ,(and code-challenge code-challenge-method))
                       ("state" . ,state)
                       ("resource" . ,resource)))))
           (string-append auth-endpoint
                          (if (string-index auth-endpoint #\?) "&" "?")
                          qs)))

(define (post-token-endpoint token-endpoint form-pairs)
        (let ((body (encode-form-params form-pairs))
              (headers '((content-type . (application/x-www-form-urlencoded))
                         (accept . (application/json)))))
          (call-with-values
            (lambda () (auth-http-post token-endpoint body headers))
            (lambda (status _hdrs resp-body)
              (let ((parsed (catch #t (lambda () (json-string->scm resp-body)) (lambda _ #f))))
                (if (and (>= status 200) (< status 300) (list? parsed))
                  (let* ((exp-in (assoc-ref parsed "expires_in"))
                         (expires-at (and (number? exp-in) (+ (current-time) exp-in))))
                    (if expires-at
                      (cons `("expires_at" . ,expires-at) parsed)
                      parsed))
                  (scm-error 'mcp-auth-error
                             "post-token-endpoint"
                             "Token request failed (~a): ~a"
                             (list status resp-body)
                             (list parsed))))))))

(define* (fetch-client-credentials-token token-endpoint
                                         #:key client-id client-secret (scope #f) (resource #f))
         "OAuth 2.1 Client Credentials grant (stable MCP extension)."
         (post-token-endpoint
           token-endpoint
           `(("grant_type" . "client_credentials")
             ("client_id" . ,client-id)
             ("client_secret" . ,client-secret)
             ("scope" . ,scope)
             ("resource" . ,resource))))

(define* (exchange-authorization-code token-endpoint
                                      #:key client-id code redirect-uri code-verifier (resource #f))
         "OAuth 2.1 Authorization Code + PKCE token exchange."
         (post-token-endpoint
           token-endpoint
           `(("grant_type" . "authorization_code")
             ("client_id" . ,client-id)
             ("code" . ,code)
             ("redirect_uri" . ,redirect-uri)
             ("code_verifier" . ,code-verifier)
             ("resource" . ,resource))))

(define* (exchange-enterprise-token token-endpoint
                                    #:key
                                    subject-token
                                    (subject-token-type "urn:ietf:params:oauth:token-type:id_token")
                                    (actor-token #f)
                                    (actor-token-type "urn:ietf:params:oauth:token-type:access_token")
                                    (client-id #f)
                                    (client-secret #f)
                                    (scope #f)
                                    (resource #f))
         "Enterprise-Managed Authorization (EMA) RFC 8693 Token Exchange."
         (post-token-endpoint
           token-endpoint
           `(("grant_type" . "urn:ietf:params:oauth:grant-type:token-exchange")
             ("subject_token" . ,subject-token)
             ("subject_token_type" . ,subject-token-type)
             ("actor_token" . ,actor-token)
             ("actor_token_type" . ,(and actor-token actor-token-type))
             ("client_id" . ,client-id)
             ("client_secret" . ,client-secret)
             ("scope" . ,scope)
             ("resource" . ,resource))))

(define* (refresh-oauth-token token-endpoint #:key refresh-token (client-id #f) (scope #f))
         "Refresh an OAuth 2.1 access token using a refresh_token."
         (post-token-endpoint
           token-endpoint
           `(("grant_type" . "refresh_token")
             ("refresh_token" . ,refresh-token)
             ("client_id" . ,client-id)
             ("scope" . ,scope))))

;;;
;;; In-Memory Token Cache & Resolution
;;;
(define %mcp-auth-token-cache (make-hash-table 31))

(define (mcp-auth-token-cache-get key)
        (let ((tok (hash-ref %mcp-auth-token-cache key)))
          (and (list? tok)
               (let ((exp (assoc-ref tok "expires_at")))
                 (if (and (number? exp) (<= exp (+ (current-time) 5)))
                   (begin (hash-remove! %mcp-auth-token-cache key) #f)
                   tok)))))

(define (mcp-auth-token-cache-set! key token)
        (hash-set! %mcp-auth-token-cache key token)
        token)

(define (mcp-auth-token-cache-clear!)
        (hash-clear! %mcp-auth-token-cache))

(define (auth-prop auth key)
        (and (list? auth)
             (or (assoc-ref auth key)
                 (assoc-ref auth (if (symbol? key) (symbol->string key) (string->symbol key))))))

(define* (mcp-auth-resolve-token! auth-spec #:key (server-url #f))
         "Resolve a Bearer access token string from AUTH-SPEC (and cache if obtained)."
         (if (not (list? auth-spec))
           #f
           (let* ((cache-key (cons (or server-url "") (or (auth-prop auth-spec 'client-id) "")))
                  (cached (mcp-auth-token-cache-get cache-key)))
             (if cached
               (assoc-ref cached "access_token")
               (let ((static-tok (or (auth-prop auth-spec 'token)
                                     (auth-prop auth-spec 'access-token)))
                     (grant (or (auth-prop auth-spec 'grant-type)
                                (auth-prop auth-spec 'type)))
                     (token-ep (auth-prop auth-spec 'token-endpoint)))
                 (cond
                   ((string? static-tok) static-tok)
                   ((and token-ep (or (eq? grant 'client_credentials)
                                      (equal? grant "client_credentials")
                                      (eq? grant 'client-credentials)))
                     (let ((tok (fetch-client-credentials-token
                                  token-ep
                                  #:client-id (auth-prop auth-spec 'client-id)
                                  #:client-secret (auth-prop auth-spec 'client-secret)
                                  #:scope (auth-prop auth-spec 'scope)
                                  #:resource server-url)))
                       (mcp-auth-token-cache-set! cache-key tok)
                       (assoc-ref tok "access_token")))
                   ((and token-ep (or (eq? grant 'token_exchange)
                                      (equal? grant "token_exchange")
                                      (eq? grant 'ema)))
                     (let ((tok (exchange-enterprise-token
                                  token-ep
                                  #:subject-token (auth-prop auth-spec 'subject-token)
                                  #:subject-token-type (or (auth-prop auth-spec 'subject-token-type)
                                                           "urn:ietf:params:oauth:token-type:id_token")
                                  #:client-id (auth-prop auth-spec 'client-id)
                                  #:client-secret (auth-prop auth-spec 'client-secret)
                                  #:scope (auth-prop auth-spec 'scope)
                                  #:resource server-url)))
                       (mcp-auth-token-cache-set! cache-key tok)
                       (assoc-ref tok "access_token")))
                   (else #f)))))))

(define*
  (mcp-auth-handle-401! auth-spec resp-headers #:key (server-url #f))
  "Handle an HTTP 401 WWW-Authenticate challenge using RFC 9728 discovery
and configured OAuth 2.1 / Client Credentials / EMA / interactive code handler.
Returns a fresh access token string or #f."
  (define (safe-oauth-url? u)
          (and (string? u)
               (or (string-prefix-ci? "https://" u)
                   (string-prefix-ci? "http://127.0.0.1" u)
                   (string-prefix-ci? "http://localhost" u)
                   (string-prefix-ci? "http://[::1]" u))))
  (let*
      ((www (and (list? resp-headers) (assoc-ref resp-headers 'www-authenticate)))
       (challenge (parse-www-authenticate www))
       (raw-prm-url (assoc-ref challenge "resource_metadata"))
       (prm-url (and (safe-oauth-url? raw-prm-url) raw-prm-url))
       (scope (or (assoc-ref challenge "scope") (auth-prop auth-spec 'scope)))
       (disc (and prm-url (mcp-auth-discover-metadata prm-url)))
       (asm (and disc (assoc-ref disc 'auth-server-metadata)))
       (disc-token-ep (and (list? asm) (assoc-ref asm "token_endpoint")))
       (token-ep
         (or
           (and (safe-oauth-url? disc-token-ep) disc-token-ep)
           (auth-prop auth-spec 'token-endpoint)))
       (disc-auth-ep (and (list? asm) (assoc-ref asm "authorization_endpoint")))
       (auth-ep
         (or
           (and (safe-oauth-url? disc-auth-ep) disc-auth-ep)
           (auth-prop auth-spec 'authorization-endpoint)))
       (cache-key (cons (or server-url "") (or (auth-prop auth-spec 'client-id) "")))
       (grant (or (auth-prop auth-spec 'grant-type) (auth-prop auth-spec 'type)))
       (code-fn (current-mcp-auth-code-handler)))
    (hash-remove! %mcp-auth-token-cache cache-key)
    (cond
      ((and token-ep
            (or (eq? grant 'client_credentials)
                (equal? grant "client_credentials")
                (eq? grant 'client-credentials)))
        (let
            ((tok
               (fetch-client-credentials-token token-ep
                                               #:client-id
                                               (auth-prop auth-spec 'client-id)
                                               #:client-secret
                                               (auth-prop auth-spec 'client-secret)
                                               #:scope
                                               scope
                                               #:resource
                                               server-url)))
          (mcp-auth-token-cache-set! cache-key tok)
          (assoc-ref tok "access_token")))
      ((and token-ep auth-ep (procedure? code-fn))
        (let*
            ((pkce (generate-pkce-pair))
             (state-pair (generate-pkce-pair))
             (csrf-state (assoc-ref state-pair 'code-verifier))
             (redirect-uri
               (or (auth-prop auth-spec 'redirect-uri) "http://127.0.0.1:0/callback"))
             (client-id (auth-prop auth-spec 'client-id))
             (auth-url
               (build-authorization-url auth-ep
                                        #:client-id
                                        client-id
                                        #:redirect-uri
                                        redirect-uri
                                        #:scope
                                        scope
                                        #:state
                                        csrf-state
                                        #:code-challenge
                                        (assoc-ref pkce 'code-challenge)
                                        #:resource
                                        server-url))
             (cb-res (code-fn auth-url))
             (code
               (cond
                 ((string? cb-res) cb-res)
                 ((and (list? cb-res)
                       (equal? (or (assoc-ref cb-res 'state) (assoc-ref cb-res "state")) csrf-state))
                   (or (assoc-ref cb-res 'code) (assoc-ref cb-res "code")))
                 (else #f))))
          (and (string? code)
               (let
                   ((tok
                      (exchange-authorization-code token-ep
                                                   #:client-id
                                                   client-id
                                                   #:code
                                                   code
                                                   #:redirect-uri
                                                   redirect-uri
                                                   #:code-verifier
                                                   (assoc-ref pkce 'code-verifier)
                                                   #:resource
                                                   server-url)))
                 (mcp-auth-token-cache-set! cache-key tok)
                 (assoc-ref tok "access_token")))))
      (else
        (mcp-auth-resolve-token!
          (if token-ep
            (cons `(token-endpoint . ,token-ep) (or auth-spec '()))
            (or auth-spec '()))
          #:server-url
          server-url)))))