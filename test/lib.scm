;;; (test lib) — shared helpers for badb test suites and the e2e harness.
;;;
;;; Extracted from test/e2e/tui-harness.scm and test/test-ocap-sandbox.scm so
;;; both use a single implementation.

(define-module (test lib) #:use-module
               (srfi srfi-1)
               #:export
               (mkdir-p write-text-file rm-rf))

(define (mkdir-p dir)
        (let loop
          ((parts
             (filter
               (lambda (s)
                 (not (string-null? s)))
               (string-split dir #\/)))
           (cur
             (if (string-prefix? "/" dir)
               ""
               ".")))
          (unless (null? parts)
            (let ((next (string-append cur "/" (car parts))))
              (unless (file-exists? next) (mkdir next))
              (loop (cdr parts) next)))))

(define (write-text-file path content)
        (mkdir-p (dirname path))
        (call-with-output-file path
                               (lambda (p)
                                 (display content p))))

(define (rm-rf path)
        (when (file-exists? path)
          (catch #t
            (lambda ()
              (system* "chmod" "-R" "u+w" path))
            (lambda _
              #f))
          (system* "rm" "-rf" path)))