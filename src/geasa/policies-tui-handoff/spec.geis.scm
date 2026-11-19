(define-module (test policies-tui-handoff-spec)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (badb spec)
               #:use-module
               (geasa policies-tui-handoff plugin)
               #:use-module
               (geasa foundation-config plugin)
               #:use-module
               (geasa foundation-util plugin)
               #:use-module
               (ice-9 ftw)
               #:use-module
               (ice-9 posix))

(spec-begin "policies-tui-handoff")

(define (authorize-result argv policy path-env)
        (call-with-values
          (lambda () (tui-handoff-authorize-argv argv policy path-env))
          list))

(define (symlink-authorization canonical)
        (let* ((directory (mkdtemp "/tmp/badb-handoff-policy-XXXXXX"))
               (alias (string-append directory "/shell-alias")))
          (dynamic-wind
            (lambda () (symlink canonical alias))
            (lambda ()
              (authorize-result '("shell-alias")
                                (list (cons 'mode 'whitelist) (list 'paths canonical))
                                directory))
            (lambda ()
              (when (file-exists? alias) (delete-file alias))
              (rmdir directory)))))

(let* ((executable (find-in-path "sh"))
       (canonical (and executable (canonicalize-path executable)))
       (path-dir (and executable (dirname executable)))
       (argv (and executable (list executable "--version"))))
  (test-assert "system shell is available for path policy checks" executable)
  (when executable
    (test-equal "missing config defaults to disabled"
                'disabled
                (cdr (assq 'mode (tui-handoff-policy-config->options (make-badb-config)))))
    (test-equal "config loader reads policy paths"
                '((mode . whitelist) (paths "/one" "/two"))
                (tui-handoff-policy-config->options
                  '((tui-handoff (mode . whitelist) (paths "/one" "/two")))))
    (test-equal "allow-all returns the canonical executable and arguments"
                (list (cons canonical (cdr argv)) #f)
                (authorize-result argv '((mode . allow-all) (paths)) path-dir))
    (test-equal "whitelist matches canonical path"
                (list (cons canonical (cdr argv)) #f)
                (authorize-result argv
                                  (list (cons 'mode 'whitelist) (list 'paths canonical))
                                  path-dir))
    (test-assert "blacklist denies canonical path"
                 (eq? #f (car (authorize-result argv
                                                (list (cons 'mode 'blacklist)
                                                      (list 'paths canonical))
                                                path-dir))))
    (test-assert "disabled mode denies handoff"
                 (eq? #f (car (authorize-result argv '((mode . disabled) (paths)) path-dir))))
    (test-assert "missing command is denied in allow-all mode"
                 (eq? #f (car (authorize-result '("definitely-not-a-real-tui-command")
                                                '((mode . allow-all) (paths))
                                                "/missing"))))
    (test-equal "symlink alias authorizes by canonical target"
                (list (list canonical) #f)
                (symlink-authorization canonical))))

(spec-end)

(spec-exit)
