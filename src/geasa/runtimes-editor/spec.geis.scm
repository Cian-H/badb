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
                        (let ((prev (getenv "EDITOR"))
                              (reg (make-registry)))
                          (dynamic-wind
                            (lambda () (setenv "EDITOR" "nvim --clean"))
                            (lambda ()
                              (registry-attach!
                                reg
                                "tui_handoff"
                                (lambda (args)
                                  (list (assoc-ref args "program")
                                        (vector->list (assoc-ref args "arguments")))))
                              (register-editor-tools! reg)
                              ((registry-lookup reg "editor_show")
                               '(("file" . "notes/with spaces.md"))))
                            (lambda () (setenv "EDITOR" prev)))))

            (test-equal "reports unset EDITOR instead of defaulting to an editor"
                        "EDITOR is unset or empty. Set EDITOR to an executable command."
                        (editor-show-file! (lambda (args) "unexpected")
                                           "notes.md"
                                           #:editor #f))

            (test-equal "passes +line when line is a positive integer"
                        '("nvim" ("+42" "notes.md"))
                        (editor-show-file! (lambda (args)
                                             (list (assoc-ref args "program")
                                                   (vector->list (assoc-ref args "arguments"))))
                                           "notes.md"
                                           #:editor "nvim"
                                           #:line 42))

            (test-equal "reports malformed EDITOR without handing off"
                        "EDITOR could not be parsed. Use a simple command with optional quoted arguments; shell syntax is not evaluated."
                        (editor-show-file! (lambda (args) "unexpected")
                                           "notes.md"
                                           #:editor "nvim 'unterminated")))

(test-group "editor-edit-draft-tool"
            (test-assert "writes draft to temp file, returns edited text, and cleans up"
                         (let* ((seen-path #f)
                                (reg (make-registry)))
                           (registry-attach!
                             reg
                             "tui_handoff"
                             (lambda (args)
                               (let* ((argv (vector->list (assoc-ref args "arguments")))
                                      (path (car (last-pair argv))))
                                 (set! seen-path path)
                                 (call-with-output-file path
                                                        (lambda (port)
                                                          (display "edited draft\n" port)))
                                 "TUI handoff returned (exit status 0).")))
                           (register-editor-tools! reg)
                           (let ((out ((registry-lookup reg "editor_edit_draft")
                                       '(("content" . "initial draft\n")
                                         ("suffix" . ".md")))))
                             (and (string? seen-path)
                                  (string-suffix? ".md" seen-path)
                                  (not (file-exists? seen-path))
                                  (string-contains out "Draft updated")
                                  (string-contains out "edited draft"))))))

(spec-end)
(spec-exit)