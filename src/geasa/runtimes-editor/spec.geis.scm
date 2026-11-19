;;; spec.geis.scm — Contract for generic editor TUI handoff

(define-module (test runtimes-editor-spec)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (srfi srfi-64)
               #:use-module (geasa runtimes-editor plugin))

(spec-begin "runtimes-editor")

(test-group "editor-command-parsing"
            (test-equal "splits a simple EDITOR command into argv"
                        '("nvim" "--clean")
                        (parse-editor-command "nvim --clean"))

            (test-equal "preserves quoted arguments literally"
                        '("/opt/editor with space/bin/edit" "--title=hello world")
                        (parse-editor-command
                          "'/opt/editor with space/bin/edit' --title=\"hello world\""))

            (test-equal "rejects an unterminated quote"
                        #f
                        (parse-editor-command "nvim \"unterminated")))

(test-group "editor-show-tool"
            (test-equal "passes configured editor argv and target to shared handoff"
                        '("nvim" ("--clean" "notes/with spaces.md"))
                        (let ((reg (make-registry)))
                          (registry-attach!
                            reg
                            "tui_handoff"
                            (lambda (args)
                              (list (assoc-ref args "program")
                                    (vector->list (assoc-ref args "arguments")))))
                          (register-editor-tools! reg)
                          ((registry-lookup reg "editor_show")
                           '(("file" . "notes/with spaces.md")))))

            (test-equal "reports unset EDITOR instead of defaulting to an editor"
                        "EDITOR is unset or empty. Set EDITOR to an executable command."
                        (editor-show-file! (lambda (args) "unexpected")
                                           "notes.md"
                                           #:editor #f))

            (test-equal "reports malformed EDITOR without handing off"
                        "EDITOR could not be parsed. Use a simple command with optional quoted arguments; shell syntax is not evaluated."
                        (editor-show-file! (lambda (args) "unexpected")
                                           "notes.md"
                                           #:editor "nvim 'unterminated")))

(spec-end)
