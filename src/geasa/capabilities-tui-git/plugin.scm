;;; (geasa capabilities-tui-git plugin) — Interactive Git TUI & merge tool handoff

(define-module (geasa capabilities-tui-git plugin)
               #:use-module (badb kernel registry)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-13)
               #:export (register-tui-git-tools!
                          git-tui!
                          git-merge-tui!))

(define %allowed-git-tuis
        '("lazygit" "gitui" "tig"))

(define %git-tui-tool-schema
        '((name . "git_tui")
          (description . "Launch an interactive Git TUI (lazygit, gitui, or tig) via tui_handoff for hunk staging, rebasing, branch/stash management, or history inspection, then return control to badb.")
          (parameters .
           ((type . "object")
            (properties .
             ((program . ((type . "string")
                          (description . "Git TUI executable to launch: lazygit (default), gitui, or tig.")))
              (arguments . ((type . "array")
                            (items . ((type . "string")))
                            (description . "Optional arguments passed directly to the Git TUI.")))))
            (required . #())))))

(define %git-merge-tui-tool-schema
        '((name . "git_merge_tui")
          (description . "Open conflicting or diffed files in an interactive 3-way merge/diff TUI (nvim -d, vimdiff, or meld) via tui_handoff, then return control to badb.")
          (parameters .
           ((type . "object")
            (properties .
             ((files . ((type . "array")
                        (items . ((type . "string")))
                        (description . "List of file paths to open in the merge/diff tool.")))
              (tool . ((type . "string")
                       (description . "Merge tool to launch: nvim (default, uses -d), vimdiff, or meld.")))))
            (required . #("files"))))))

(define (%string-list args)
        (cond
          ((and (vector? args) (every string? (vector->list args)))
            (vector->list args))
          ((and (list? args) (every string? args))
            args)
          (else #f)))

(define (%safe-file-arg path)
        (let ((trimmed (string-trim-both path)))
          (if (and (not (string-prefix? "/" trimmed))
                   (string-prefix? "-" trimmed))
            (string-append "./" trimmed)
            trimmed)))

(define* (git-tui! handoff #:key (program "lazygit") (arguments '()))
         "Launch an interactive Git TUI PROGRAM with ARGUMENTS via HANDOFF."
         (let ((prog (if (and (string? program) (not (string-null? (string-trim-both program))))
                       (string-trim-both program)
                       "lazygit"))
               (argv (%string-list arguments)))
           (cond
             ((not (procedure? handoff))
               "The TUI handoff tool is unavailable.")
             ((not (member prog %allowed-git-tuis))
               "Unsupported Git TUI program. Choose one of: lazygit, gitui, tig.")
             ((not argv)
               "Invalid arguments: expected an array of strings.")
             (else
               (handoff `(("program" . ,prog)
                          ("arguments" . ,(list->vector argv))))))))

(define* (git-merge-tui! handoff files #:key (tool "nvim"))
         "Open FILES in an interactive merge/diff TOOL via HANDOFF."
         (let ((file-list (%string-list files))
               (chosen (if (and (string? tool) (not (string-null? (string-trim-both tool))))
                         (string-trim-both tool)
                         "nvim")))
           (cond
             ((not (procedure? handoff))
               "The TUI handoff tool is unavailable.")
             ((or (not file-list) (null? file-list) (any string-null? (map string-trim-both file-list)))
               "At least one non-empty file path is required.")
             ((not (member chosen '("nvim" "vimdiff" "meld")))
               "Unsupported merge tool. Choose one of: nvim, vimdiff, meld.")
             (else
               (let* ((safe-files (map %safe-file-arg file-list))
                      (args (if (string=? chosen "nvim")
                              (cons "-d" safe-files)
                              safe-files)))
                 (handoff `(("program" . ,chosen)
                            ("arguments" . ,(list->vector args)))))))))

(define (register-tui-git-tools! reg)
        "Register git_tui and git_merge_tui tools in REG."
        (registry-attach!
          reg
          "git_tui"
          (lambda (args)
            (let ((handoff (registry-lookup reg "tui_handoff")))
              (git-tui! handoff
                        #:program (or (assoc-ref args "program") "lazygit")
                        #:arguments (or (assoc-ref args "arguments") '()))))
          #:metadata %git-tui-tool-schema)
        (registry-attach!
          reg
          "git_merge_tui"
          (lambda (args)
            (let ((handoff (registry-lookup reg "tui_handoff")))
              (git-merge-tui! handoff
                              (or (assoc-ref args "files") '())
                              #:tool (or (assoc-ref args "tool") "nvim"))))
          #:metadata %git-merge-tui-tool-schema))
