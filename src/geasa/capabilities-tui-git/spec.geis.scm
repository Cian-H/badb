;;; spec.geis.scm — Contract for interactive Git TUI & merge tool handoff

(define-module (test capabilities-tui-git-spec)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (srfi srfi-64)
               #:use-module (geasa capabilities-tui-git plugin))

(spec-begin "capabilities-tui-git")

(test-group "git-tui-tool"
            (test-equal "defaults to lazygit with empty arguments"
                        '("lazygit" ())
                        (let ((reg (make-registry)))
                          (registry-attach!
                            reg
                            "tui_handoff"
                            (lambda (args)
                              (list (assoc-ref args "program")
                                    (vector->list (assoc-ref args "arguments")))))
                          (register-tui-git-tools! reg)
                          ((registry-lookup reg "git_tui") '())))

            (test-equal "rejects unsupported git TUI programs"
                        "Unsupported Git TUI program. Choose one of: lazygit, gitui, tig."
                        (git-tui! (lambda (args) "unexpected") #:program "bash")))

(test-group "git-merge-tui-tool"
            (test-equal "passes -d and safe file paths to nvim by default"
                        '("nvim" ("-d" "a.scm" "./-b.scm"))
                        (let ((reg (make-registry)))
                          (registry-attach!
                            reg
                            "tui_handoff"
                            (lambda (args)
                              (list (assoc-ref args "program")
                                    (vector->list (assoc-ref args "arguments")))))
                          (register-tui-git-tools! reg)
                          ((registry-lookup reg "git_merge_tui")
                           '(("files" . #("a.scm" "-b.scm"))))))

            (test-equal "requires at least one non-empty file path"
                        "At least one non-empty file path is required."
                        (git-merge-tui! (lambda (args) "unexpected") '())))

(spec-end)
(spec-exit)