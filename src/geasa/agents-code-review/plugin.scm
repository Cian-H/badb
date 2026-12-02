;;; badb — Read-Only Code Review Delegation Tool (`code_review`)
;;;
;;; Literature basis (Dec 2026 SE delegation study): read-heavy code review
;;; achieves 44.8%-82.6% cost savings because it splits cleanly into isolated
;;; verification passes without requiring shared write state.

(define-module (geasa agents-code-review plugin)
               #:use-module (ice-9 format)
               #:use-module (ice-9 optargs)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-13)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa agents-subagent plugin)
               #:use-module (geasa agents-tool plugin)
               #:export (%default-code-review-tools
                          %code-review-tool-schema
                          make-code-review-tool
                          register-code-review-tool!))

(define %default-code-review-tools
        '("read_file" "fs-read-file" "git_status" "git_diff" "git_log"
          "find_symbol" "symbols_overview" "ctx_search"))

(define %code-review-tool-schema
        `((name . "code_review")
          (description . "Delegate read-only code review to isolated sub-agent(s). Supports single-pass review or parallel multi-aspect verification passes (e.g. correctness, security, tests) without shared write state.")
          (parameters .
                      ((type . "object")
                       (properties .
                                   ((target . ((type . "string") (description . "Target to review (e.g. 'git diff HEAD~1', file paths, or module name)")))
                                    (aspects . ((type . "array") (items . ((type . "string"))) (description . "Optional list of independent review aspects to run in parallel (e.g. ['correctness', 'security', 'tests'])")))
                                    (context . ((type . "string") (description . "Optional background, invariants, or acceptance criteria")))
                                    (allowed_tools . ((type . "array") (items . ((type . "string"))) (description . "Optional read-only tool names to grant")))
                                    (max_iterations . ((type . "integer") (description . "Max ReAct iterations per pass (default: unlimited)")))))
                       (required . #("target"))))))

(define (normalize-string-list raw)
        (let ((items (cond
                       ((vector? raw) (vector->list raw))
                       ((list? raw) raw)
                       ((string? raw) (list raw))
                       (else '()))))
          (filter (lambda (s) (and (string? s) (not (string-null? (string-trim-both s)))))
                  items)))

(define (build-review-prompt target aspect context)
        "Construct a focused read-only review prompt for TARGET, optional ASPECT, and CONTEXT."
        (let ((ctx-part (if (and (string? context) (not (string-null? (string-trim-both context))))
                          (format #f "\nContext / Criteria: ~a" context)
                          ""))
              (asp-part (if aspect
                          (format #f "\nFocus exclusively on review aspect: ~a" aspect)
                          "")))
          (format #f "Perform a read-only code review of: ~a~a~a\n\nReturn severity-ranked findings (CRITICAL/HIGH/MEDIUM/LOW) with file:line and concrete evidence, or NO_ISSUES_FOUND."
                  target asp-part ctx-part)))

(define (resolve-review-remote persona)
        (let* ((ext? (agentic-tool-external? persona))
               (cmd-str (and ext? (assoc-ref persona 'command)))
               (argv (and (string? cmd-str) (string-tokenize cmd-str))))
          (values ext? (and ext? (pair? argv) `((transport . spawn) (command . ,argv))))))

(define* (make-code-review-tool #:key
                                (parent-reg #f)
                                (default-allowed-tools %default-code-review-tools)
                                (journal-dir ".badb/journal/subagents"))
         "Construct the 'code_review' <agentic-tool> bound to persona-reviewer."
         (make-agentic-tool
           #:name "code_review"
           #:persona-name "code_review"
           #:default-persona-id "persona-reviewer"
           #:schema %code-review-tool-schema
           #:runner
           (lambda (persona client args)
             (with-tool-args args
                             ((target target "")
                              (aspects-raw aspects #f)
                              (context context #f)
                              (tools-raw allowed_tools #f)
                              (max-iter max_iterations #f))
                             (if (or (not (string? target)) (string-null? (string-trim-both target)))
                               "Error: code_review requires a non-empty 'target' string."
                               (call-with-values
                                 (lambda () (resolve-review-remote persona))
                                 (lambda (ext? remote)
                                   (let* ((tools (if ext?
                                                   '()
                                                   (let ((override (normalize-string-list tools-raw)))
                                                     (if (null? override) default-allowed-tools override))))
                                          (aspects (normalize-string-list aspects-raw))
                                          (sys (and persona (assoc-ref persona 'persona-text))))
                                     (if (> (length aspects) 1)
                                       (run-subagents-parallel
                                         (map (lambda (asp) (build-review-prompt target asp context)) aspects)
                                         #:client client
                                         #:parent-reg parent-reg
                                         #:allowed-tools tools
                                         #:max-iterations max-iter
                                         #:system-prompt sys
                                         #:journal-dir journal-dir
                                         #:remote remote)
                                       (run-subagent
                                         (build-review-prompt target (and (pair? aspects) (car aspects)) context)
                                         #:client client
                                         #:parent-reg parent-reg
                                         #:allowed-tools tools
                                         #:max-iterations max-iter
                                         #:system-prompt sys
                                         #:journal-dir journal-dir
                                         #:remote remote))))))))))

(define* (register-code-review-tool! reg
                                     #:key
                                     (client #f)
                                     (config #f)
                                     (journal-dir ".badb/journal/subagents")
                                     (default-allowed-tools %default-code-review-tools))
         "Register 'code_review' in REG as an <agentic-tool>."
         (register-agentic-tool!
           reg
           (make-code-review-tool #:parent-reg reg
                                  #:default-allowed-tools default-allowed-tools
                                  #:journal-dir journal-dir)
           #:client client
           #:config config))
