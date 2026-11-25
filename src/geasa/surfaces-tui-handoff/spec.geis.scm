;;; spec.geis.scm — Contract for policy-gated interactive TUI handoff

(define-module (test surfaces-tui-handoff-spec)
               #:use-module
               (srfi srfi-64)
               #:use-module
               (srfi srfi-13)
               #:use-module
               (badb spec)
               #:use-module
               (badb kernel registry)
               #:use-module
               (geasa surfaces-tui-handoff plugin))

(spec-begin "surfaces-tui-handoff")

(test-group "tui-handoff"
            (test-assert
              "disabled policy rejects handoff without invoking the runner"
              (let ((launched? #f))
                (let
                    ((result
                       (tui-handoff! '("nvim")
                                     #:policy
                                     '((mode . disabled) (paths . ()))
                                     #:runner
                                     (lambda (_argv)
                                       (set! launched? #t)
                                       (values #t 0)))))
                  (and (string-contains result "denied") (not launched?)))))
            (test-assert
              "allowed handoff passes canonical argv directly to the runner"
              (let ((received #f))
                (let
                    ((result
                       (tui-handoff! '("/bin/true" "example.txt")
                                     #:policy
                                     '((mode . allow-all) (paths . ()))
                                     #:runner
                                     (lambda (argv)
                                       (set! received argv)
                                       (values #t 0)))))
                  (and (string-contains result "exit status 0")
                       (pair? received)
                       (string-prefix? "/" (car received))
                       (equal? (cdr received) '("example.txt"))))))
            (test-assert
              "registration exposes the tui_handoff tool"
              (let ((reg (make-registry)))
                (register-tui-handoff-tool! reg
                                            #:config
                                            #f
                                            #:runner
                                            (lambda (_argv)
                                              (values #t 0)))
                (procedure? (registry-lookup reg "tui_handoff")))))

(spec-end)(spec-exit)