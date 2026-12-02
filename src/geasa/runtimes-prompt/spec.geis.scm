;;; test-prompt.scm — Tests for Project Context & Rules Assembly (geasa runtimes-prompt plugin)

(define-module (test test-prompt)
               #:use-module (srfi srfi-64)
               #:use-module (badb spec)
               #:use-module (srfi srfi-1)
               #:use-module (geasa persona-badb plugin)
               #:use-module (geasa runtimes-prompt plugin))

(spec-begin "runtimes-prompt")

;;;
;;; 1. Composer Construction
;;;
(test-group "prompt-composer-construction"
            (let ((composer (make-prompt-composer)))
              (test-assert "prompt-composer? recognizes record" (prompt-composer? composer))
              (test-assert "default system identity is string" (string? (prompt-composer-system-identity composer)))
              (test-equal "default system identity is the persona-badb geis"
                          (persona-identity) (prompt-composer-system-identity composer))
              (test-assert "git status enabled by default" (prompt-composer-include-git-status? composer))
              (test-assert "file tree enabled by default" (prompt-composer-include-file-tree? composer))
              (test-equal "default tree depth is 2" 2 (prompt-composer-file-tree-depth composer))
              (test-equal "default tool style is native" 'native (prompt-composer-tool-style composer)))

            (let ((custom (make-prompt-composer
                            #:system-identity "Custom system identity"
                            #:include-git-status? #f
                            #:file-tree-depth 4
                            #:tool-style 'xml
                            #:custom-rules '("Never use tabs" "Always write tests"))))
              (test-equal "custom identity preserved" "Custom system identity" (prompt-composer-system-identity custom))
              (test-assert "git status disabled" (not (prompt-composer-include-git-status? custom)))
              (test-equal "custom tree depth" 4 (prompt-composer-file-tree-depth custom))
              (test-equal "custom tool style" 'xml (prompt-composer-tool-style custom))
              (test-equal "custom rules count is 2" 2 (length (prompt-composer-custom-rules custom)))))

;;;
;;; 2. Environment & Git Inspection
;;;
(test-group "prompt-environment-and-git"
            (let ((env (collect-environment-info)))
              (test-assert "environment contains os" (assoc-ref env 'os))
              (test-assert "environment contains guile-version" (assoc-ref env 'guile-version))
              (test-assert "environment contains working-dir" (assoc-ref env 'working-dir)))

            ;; Current project directory is a valid git repository
            (let ((branch (get-git-branch)))
              (test-assert "git branch returns string" (string? branch))
              (test-assert "branch name is not empty" (not (string-null? branch))))

            (let ((status (get-git-status-summary)))
              (test-assert "git status returns string" (string? status))))

;;;
;;; 3. File Tree Scanning
;;;
(test-group "prompt-file-tree"
            (let* ((tmp-dir (mkdtemp "/tmp/badb-prompt-tree-XXXXXX")))
              (dynamic-wind
                (lambda () #f)
                (lambda ()
                  (mkdir (string-append tmp-dir "/src"))
                  (mkdir (string-append tmp-dir "/.git"))
                  (let ((tree (build-workspace-file-tree tmp-dir #:max-depth 2 #:max-files 30)))
                    (test-assert "file tree is string" (string? tree))
                    (test-assert "file tree contains src directory" (string-contains tree "src/"))
                    (test-assert "file tree contains branch glyphs" (string-contains tree "├── "))
                    (test-assert "file tree ignores .git directory" (not (string-contains tree ".git/")))))
                (lambda () (system* "rm" "-rf" tmp-dir)))))

;;;
;;; 4. Project Rules Discovery
;;;
(test-group "prompt-rules-discovery"
            (let* ((tmp-dir "/tmp/badb-test-rules")
                   (_ (system (format #f "rm -rf ~a && mkdir -p ~a/.badb" tmp-dir tmp-dir)))
                   (rule-md (string-append tmp-dir "/AGENTS.md"))
                   (rule-scm (string-append tmp-dir "/.badb/rules.scm")))

              (call-with-output-file rule-md
                                     (lambda (p) (display "# Project Guidelines\n- All code must pass make check.\n" p)))
              (call-with-output-file rule-scm
                                     (lambda (p) (display "(rules (preserve-comments #t) (tab-width 2))\n" p)))

              (let ((discovered (discover-project-rules tmp-dir)))
                (test-assert "discovered at least 2 rules files" (>= (length discovered) 2))

                (let ((agents-rule (find (lambda (r) (string=? (assoc-ref r 'path) "AGENTS.md")) discovered)))
                  (test-assert "found AGENTS.md" (not (not agents-rule)))
                  (test-assert "AGENTS.md content preserved"
                               (string-contains (assoc-ref agents-rule 'content) "All code must pass make check")))

                (let ((scm-rule (find (lambda (r) (string=? (assoc-ref r 'path) ".badb/rules.scm")) discovered)))
                  (test-assert "found .badb/rules.scm" (not (not scm-rule)))
                  (test-assert "rules.scm content extracted"
                               (string-contains (assoc-ref scm-rule 'content) "preserve-comments"))))

              (system (format #f "rm -rf ~a" tmp-dir))))

;;;
;;; 5. Tool Formatting for Prompts
;;;
(test-group "prompt-tool-formatting"
            (let* ((tools (list `(("type" . "function")
                                  ("function" . (("name" . "execute_command")
                                                 ("description" . "Run a shell command")
                                                 ("parameters" . (("type" . "object"))))))))
                   (xml-str (format-tools-for-prompt tools #:style 'xml))
                   (md-str (format-tools-for-prompt tools #:style 'markdown)))

              (test-assert "xml prompt contains tool tags" (and (string-contains xml-str "<tool>")
                                                                (string-contains xml-str "<name>execute_command</name>")
                                                                (string-contains xml-str "Run a shell command")))

              (test-assert "md prompt contains markdown bold name"
                           (string-contains md-str "- **execute_command**: Run a shell command"))))

;;;
;;; 6. Unified Prompt Assembly
;;;
(test-group "prompt-assembly"
            (let* ((composer (make-prompt-composer
                               #:system-identity "You are badb system prompt."
                               #:include-git-status? #t
                               #:include-file-tree? #t
                               #:tool-style 'xml
                               #:custom-rules '("Always maintain documentation integrity.")))
                   (tools (list `(("type" . "function")
                                  ("function" . (("name" . "read_file")
                                                 ("description" . "Read file contents"))))))
                   (prompt (assemble-system-prompt composer
                                                   #:workspace-dir (getcwd)
                                                   #:tools tools
                                                   #:mode 'code)))

              (test-assert "prompt contains identity" (string-contains prompt "You are badb system prompt."))
              (test-assert "prompt contains Operational Directives" (string-contains prompt "## Operational Directives"))
              (test-assert "prompt contains Environment section" (string-contains prompt "## Environment"))
              (test-assert "prompt contains Git State section" (string-contains prompt "## Git State"))
              (test-assert "prompt contains Workspace Outline" (string-contains prompt "## Workspace Outline"))
              (test-assert "prompt contains Custom Instruction"
                           (string-contains prompt "Always maintain documentation integrity."))
              (test-assert "prompt contains XML tool descriptions" (string-contains prompt "<name>read_file</name>")))

            ;; Test default-system-prompt convenience wrapper
            (let ((default-prompt (default-system-prompt #:custom-rules '("Rule 1"))))
              (test-assert "default-system-prompt generates non-empty string"
                           (and (string? default-prompt) (> (string-length default-prompt) 100)))
              (test-assert "default-system-prompt includes custom rule" (string-contains default-prompt "Rule 1"))))

(test-group "format-skill-catalog-section"
            (test-assert "empty skills returns #f"
                         (not (format-skill-catalog-section '())))
            (test-assert "string skills formatted"
                         (string-contains (format-skill-catalog-section "- my-skill: does things") "## Skills"))
            (let ((formatted (format-skill-catalog-section
                               '(((name . "tdd") (description . "test driven development"))
                                 ((name . "refactor") (description . "clean code"))))))
              (test-assert "formatted contains header" (string-contains formatted "## Available Skills"))
              (test-assert "formatted contains tdd" (string-contains formatted "- tdd: test driven development"))
              (test-assert "formatted contains refactor" (string-contains formatted "- refactor: clean code"))))

(test-group "format-memory-catalog-section"
            (test-assert "empty memories returns #f"
                         (not (format-memory-catalog-section '())))
            (test-assert "string memories formatted"
                         (string-contains (format-memory-catalog-section "- memory: fact 1") "## Project Memories"))
            (let ((formatted (format-memory-catalog-section
                               '(((title . "arch") (content . "uses guile scheme"))
                                 ((title . "rule") (content . "no kernel deps"))))))
              (test-assert "formatted contains header" (string-contains formatted "## Project Memories"))
              (test-assert "formatted contains arch" (string-contains formatted "- arch: uses guile scheme"))))

(test-group "static-prefix-invariance"
            (let* ((tools '(((name . "bash"))
                            ((name . "read_file"))))
                   (prefix1 (compile-system-prompt #:workspace-dir "/dir/alpha"
                                                   #:skills '(((name . "skill1") (description . "desc1")))
                                                   #:memories '(((title . "mem1") (content . "val1")))
                                                   #:tools tools
                                                   #:static-only? #t))
                   (prefix2 (compile-system-prompt #:workspace-dir "/dir/beta"
                                                   #:skills '(((name . "skill2") (description . "desc2")))
                                                   #:memories '(((title . "mem2") (content . "val2")))
                                                   #:tools tools
                                                   #:static-only? #t)))
              (test-assert "static prefix contains identity" (string-contains prefix1 "You are badb"))
              (test-assert "static prefix contains Operational Directives" (string-contains prefix1 "## Operational Directives"))
              (test-assert "static prefix contains Tool Usage" (string-contains prefix1 "## Tool Usage"))
              (test-assert "static prefix does NOT contain Environment" (not (string-contains prefix1 "## Environment")))
              (test-assert "static prefix does NOT contain Skills" (not (string-contains prefix1 "## Available Skills")))
              (test-assert "static prefix does NOT contain Memories" (not (string-contains prefix1 "## Project Memories")))
              (test-equal "static prefix is invariant to workspace/skills/memories inputs" prefix1 prefix2)))

(test-group "compile-system-prompt-full"
            (let ((prompt (compile-system-prompt #:workspace-dir (getcwd)
                                                 #:skills '(((name . "git-flow") (description . "git workflow")))
                                                 #:memories '(((title . "note") (content . "important note")))
                                                 #:static-only? #f)))
              (test-assert "full prompt contains static prefix" (string-contains prompt "## Operational Directives"))
              (test-assert "full prompt contains skills" (string-contains prompt "git-flow: git workflow"))
              (test-assert "full prompt contains memories" (string-contains prompt "note: important note"))))

(test-group "split-system-prompt-halves"
            (let*
                ((composer (make-prompt-composer))
                 (tools
                   '(((name . "read_file")) ((name . "edit_lines"))
                     ((name . "file_search"))
                     ((name . "bash"))))
                 (full
                   (assemble-system-prompt composer
                                           #:workspace-dir
                                           (getcwd)
                                           #:tools
                                           tools
                                           #:skills
                                           '(((name . "s") (description . "d")))
                                           #:memories
                                           '(((title . "m") (content . "c")))))
                 (static
                   (assemble-system-prompt composer
                                           #:workspace-dir
                                           (getcwd)
                                           #:tools
                                           tools
                                           #:skills
                                           '(((name . "s") (description . "d")))
                                           #:memories
                                           '(((title . "m") (content . "c")))
                                           #:static-only?
                                           #t))
                 (pair
                   (split-system-prompt composer
                                        #:workspace-dir
                                        (getcwd)
                                        #:tools
                                        tools
                                        #:skills
                                        '(((name . "s") (description . "d")))
                                        #:memories
                                        '(((title . "m") (content . "c"))))))
              (test-assert "split car is the static prefix" (equal? (car pair) static))
              (test-assert
                "reassembly reproduces the full prompt"
                (equal? (string-append (car pair) "\n\n" (cdr pair)) full))
              (test-assert
                "static half is invariant to workspace changes"
                (equal?
                  (car (split-system-prompt composer #:workspace-dir "/dir/alpha" #:tools tools))
                  (car (split-system-prompt composer #:workspace-dir "/dir/beta" #:tools tools))))
              (test-assert
                "dynamic half contains the Environment section"
                (string-contains (cdr pair) "## Environment"))
              (test-assert
                "static half contains the Tool Usage directives"
                (string-contains (car pair) "## Tool Usage"))
              (test-assert
                "routing rules sit in the cached static half"
                (string-contains (car pair) "use read_file"))))

;;;
(test-group "tool-routing-rules"
            (let
                ((spec
                   (lambda (name)
                     `((type . "function") (function . ((name . ,name)))))))
              (let*
                  ((full
                     (build-tool-routing-rules
                       (map spec
                            '("read_file" "write_file" "edit_file" "edit_lines" "file_search" "bash"))))
                   (minimal
                     (build-tool-routing-rules
                       (map spec '("read_file" "write_file" "edit_file" "bash")))))
                (test-assert "full loadout routes reads" (string-contains full "use read_file"))
                (test-assert
                  "full loadout prefers hash-verified edit_lines"
                  (string-contains full "edit_lines"))
                (test-assert "routing copy names content anchors"
                             (string-contains full "from_hash"))
                (test-assert
                  "full loadout routes search to file_search"
                  (string-contains full "file_search"))
                (test-assert
                  "pipes stay legal in the routing copy"
                  (string-contains full "PIPE-side"))
                (test-assert
                  "minimal loadout omits edit_lines routing"
                  (not (string-contains minimal "edit_lines")))
                (test-assert "minimal loadout still routes reads"
                             (string-contains minimal "use read_file"))
                (test-assert "empty loadout yields no section"
                             (not (build-tool-routing-rules '())))
                (test-assert "bare specs resolve names"
                             (string-contains
                               (build-tool-routing-rules '(((name . "bash"))))
                               "bash is for builds"))
                (test-assert
                  "no file_search falls back to ctx_search guidance"
                  (string-contains
                    (build-tool-routing-rules '(((name . "ctx_search"))))
                    "ctx_search")))))

(test-group "concise-reasoning-directives"
            (let
                ((code-prompt (compile-system-prompt #:mode 'code #:workspace-dir "/tmp"))
                 (plan-prompt (compile-system-prompt #:mode 'plan #:workspace-dir "/tmp")))
              (test-assert
                "code mode includes concise reasoning directive"
                (string-contains code-prompt "Keep internal reasoning concise"))
              (test-assert
                "plan mode includes concise reasoning directive"
                (string-contains plan-prompt "Keep internal reasoning concise"))))

(spec-end)
(spec-exit)
