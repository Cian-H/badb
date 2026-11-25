(define-module
  (geasa policies-tui-handoff plugin) #:use-module
  (geasa foundation-config plugin)
  #:use-module
  (geasa foundation-util plugin)
  #:use-module
  (ice-9 format)
  #:use-module
  (ice-9 ftw)
  #:use-module
  (srfi srfi-1)
  #:use-module
  (srfi srfi-13)
  #:export
  (tui-handoff-policy-config->options tui-handoff-authorize-argv))

(define (prop xs key default)
        (let ((pair (and (list? xs) (assq key xs))))
          (if pair
            (cdr pair)
            default)))

(define (policy-mode mode)
        (let
            ((value
               (if (string? mode)
                 (string->symbol mode)
                 mode)))
          (if
              (memq value '(disabled whitelist blacklist allow-all))
            value
            'disabled)))

(define
  (tui-handoff-policy-config->options source)
  (let*
      ((options
         (if (badb-config? source)
           (badb-config-options source)
           source))
       (block (prop options 'tui-handoff '())))
    (let ((paths (prop block 'paths '())))
      (if (and (list? paths) (every string? paths))
        (list
          (cons 'mode (policy-mode (prop block 'mode 'disabled)))
          (cons 'paths paths))
        '((mode . disabled) (paths))))))

(define (resolve-command command path-env)
        (let*
            ((candidates
               (if (string-contains command "/")
                 (list command)
                 (map
                   (lambda (dir)
                     (string-append
                       (if (string-null? dir)
                         "."
                         dir)
                       "/"
                       command))
                   (string-split (or path-env "") #\:))))
             (found (find executable-file? candidates)))
          (and found
               (catch #t
                 (lambda ()
                   (canonicalize-path found))
                 (lambda _
                   #f)))))
(define*
  (tui-handoff-authorize-argv argv
                              policy
                              #:optional
                              (path-env (or (getenv "PATH") "")))
  (define (canonical-paths pol)
          (filter-map
            (lambda (path)
              (and (string? path)
                   (catch #t
                     (lambda ()
                       (and (file-exists? path) (canonicalize-path path)))
                     (lambda _
                       #f))))
            (let ((paths (prop pol 'paths '())))
              (if (list? paths)
                paths
                '()))))
  (define (allowed? mode path paths)
          (case mode
            ((allow-all) #t)
            ((whitelist) (and (member path paths) #t))
            ((blacklist) (not (member path paths)))
            (else #f)))
  (let
      ((mode (policy-mode (prop policy 'mode 'disabled)))
       (paths (canonical-paths policy)))
    (cond
      ((not (and (list? argv) (pair? argv) (every string? argv)))
        (values #f "argv must be a non-empty list of strings"))
      ((string-null? (car argv)) (values #f "executable must not be empty"))
      (else
        (let
            ((resolved (resolve-command (car argv) path-env)))
          (cond
            ((not resolved) (values #f "executable not found or not executable"))
            ((not (allowed? mode resolved paths))
              (values #f (format #f "TUI handoff denied by ~a policy: ~a" mode resolved)))
            (else (values (cons resolved (cdr argv)) #f))))))))