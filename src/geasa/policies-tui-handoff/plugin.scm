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
