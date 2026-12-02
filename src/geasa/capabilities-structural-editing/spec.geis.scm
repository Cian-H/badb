;;; spec.geis.scm — Contract spec for (geasa capabilities-structural-editing plugin)

(define-module (test capabilities-structural-editing-spec)
               #:use-module (srfi srfi-64)
               #:use-module (srfi srfi-1)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (geasa runtimes-rollback plugin)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa capabilities-structural-editing plugin))

(spec-begin "capabilities-structural-editing")

(define (%rm-rf dir)
        (when (and (string? dir) (file-exists? dir))
          (system* "rm" "-rf" dir)))

(test-group "graceful degradation when binary missing"
            (let ((orig-path (or (getenv "PATH") "")))
              (dynamic-wind
                (lambda () (setenv "PATH" "/nonexistent-bin-dir"))
                (lambda ()
                  (parameterize ((semcp-binary "/nonexistent/semcp-missing"))
                                (test-assert "semcp-available? is #f when missing"
                                             (not (semcp-available?)))
                                (test-equal "semcp-list-tools returns empty list"
                                            '()
                                            (semcp-list-tools))
                                (test-assert "semcp-call returns unavailable message"
                                             (string-contains
                                               (semcp-call "read_node" '())
                                               "unavailable"))
                                (let ((reg (make-registry)))
                                  (test-equal "register-structural-editing-tools! returns 0"
                                              0
                                              (register-structural-editing-tools! reg)))))
                (lambda () (setenv "PATH" orig-path)))))

(test-group
  "define-module binding report filtering"
  (let
      ((sample-report
         (string-append
           "Variable Scope & Binding Report (2 findings):\n\n"
           "Unused Variables (2):\n"
           "  1. 'srfi-1' in LAMBDA [0, 0, 0, 2, 1]\n"
           "     Recommendation: If intentionally unused, prefix with '_' (e.g. '_srfi-1').\n"
           "  2. 'unused-arg' in FUNCTION [0, 0, 1, 2]\n"
           "     Recommendation: If intentionally unused, prefix with '_' (e.g. '_unused-arg').\n\n"))
       (only-dm-report
         (string-append
           "Variable Scope & Binding Report (1 findings):\n\n"
           "Unused Variables (1):\n"
           "  1. 'srfi-1' in LAMBDA [0, 0, 0, 2, 1]\n"
           "     Recommendation: If intentionally unused, prefix with '_' (e.g. '_srfi-1').\n\n")))
    (let
        ((filtered (semcp-filter-bindings-report sample-report '((0 . 0)))))
      (test-assert "excludes define-module finding"
                   (not (string-contains filtered "srfi-1")))
      (test-assert "keeps non-module finding" (string-contains filtered "unused-arg"))
      (test-assert "renumbers kept finding to 1."
                   (string-contains filtered "  1. 'unused-arg'"))
      (test-assert "updates total count to 1"
                   (string-contains filtered "(1 findings)")))
    (test-equal
      "returns clean message when all findings are in define-module"
      "No unused or shadowed variable bindings detected."
      (semcp-filter-bindings-report only-dm-report '((0 . 0))))))

(when (semcp-available?)
  (test-group
    "semcp tool discovery and session lifecycle"
    (let ((tools (semcp-list-tools)))
      (test-assert "semcp-list-tools returns non-empty list" (pair? tools))
      (test-assert "includes read_node"
                   (any
                     (lambda (m)
                       (equal? (assoc-ref m 'name) "read_node"))
                     tools))
      (test-assert "includes ast_modify"
                   (any
                     (lambda (m)
                       (equal? (assoc-ref m 'name) "ast_modify"))
                     tools))
      (test-assert "includes commit_workspace"
                   (any
                     (lambda (m)
                       (equal? (assoc-ref m 'name) "commit_workspace"))
                     tools))))
  (test-group
    "staged edit, commit_workspace rollback checkpoint, and registry"
    (let*
        ((ws (mkdtemp "/tmp/badb-semcp-spec-XXXXXX"))
         (sample (string-append ws "/sample.scm"))
         (orig-src "(define (add-one x) (+ x 1))\n")
         (rm (make-rollback-manager #:workspace-dir ws #:registry (make-registry))))
      (dynamic-wind
        (lambda ()
          #t)
        (lambda ()
          (string->file sample orig-src)
          (let
              ((init-out (semcp-init! #:workspace ws #:paths (list sample))))
            (test-assert "semcp-init! succeeds"
                         (and (string? init-out) (file-exists? (string-append ws "/.semcp/state.json")))))
          (let ((reg (make-registry)))
            (test-assert
              "register-structural-editing-tools! registers > 0 tools"
              (> (register-structural-editing-tools! reg #:workspace ws #:rollback-mgr rm) 0))
            (let
                ((read-fn (registry-lookup reg "read_node")))
              (test-assert "read_node registered in registry" (procedure? read-fn))
              (let ((out (read-fn `(("path" . #(0 0))))))
                (test-assert "read_node output includes add-one"
                             (and (string? out) (string-contains out "add-one"))))))
          ;; Stage an AST modification and commit with rollback checkpoint
          (semcp-call "ast_modify"
                      `(("path" . #(0 0 0 2)) ("action" . "overwrite") ("new_node" . "(+ x 2)"))
                      #:workspace
                      ws
                      #:rollback-mgr
                      rm)
          (test-equal
            "disk file unchanged before commit_workspace"
            orig-src
            (file->string sample))
          (semcp-call "commit_workspace" '() #:workspace ws #:rollback-mgr rm)
          (test-assert
            "disk file updated after commit_workspace"
            (string-contains (file->string sample) "(+ x 2)"))
          (test-assert
            "pre-commit rollback checkpoint created"
            (= 1 (length (list-checkpoints rm))))
          (rollback-latest! rm)
          (test-equal "rollback restores original file" orig-src (file->string sample)))
        (lambda ()
          (%rm-rf ws)))))
  (test-group "semcp lint validator"
              (let
                  ((ws (mkdtemp "/tmp/badb-semcp-lint-XXXXXX")))
                (dynamic-wind
                  (lambda ()
                    #t)
                  (lambda ()
                    (let
                        ((sample (string-append ws "/clean.scm"))
                         (dirty-other (string-append ws "/dirty-other.scm"))
                         (pre-err (string-append ws "/pre-err.scm"))
                         (v (make-semcp-lint-validator)))
                      (string->file sample "(define (id x) x)\n")
                      (string->file dirty-other "(define (bad) (sort '(3 1 2) <))\n")
                      ;; Initialize workspace .semcp session with dirty-other.scm
                      (semcp-init! #:workspace ws #:paths (list dirty-other sample))
                      (test-assert
                        "clean scheme file passes even when workspace .semcp has dirty files"
                        (assoc-ref
                          (v `((file . ,sample) (code . "(define (id x) x)\n") (workspace . ,ws)))
                          'passed?))
                      ;; Pre-existing [ERROR] in target file is tolerated when edit shifts forms
                      (string->file pre-err "(define (bad) (sort '(3 1 2) <))\n")
                      (test-assert
                        "pre-existing lint error in target file does not block unrelated edit"
                        (assoc-ref
                          (v
                            `((file . ,pre-err)
                              (code . "(define (helper x) x)\n(define (bad) (sort '(3 1 2) <))\n")
                              (workspace . ,ws)))
                          'passed?))
                      ;; Newly introduced [ERROR] in candidate code fails and is reported
                      (let
                          ((fail-res
                             (v
                               `((file . ,pre-err)
                                 (code . "(define (bad) (sort '(3 1 2) <))\n(define (bad2) (sort '(2 1) <))\n")
                                 (workspace . ,ws)))))
                        (test-assert
                          "newly introduced lint error fails validator"
                          (not (assoc-ref fail-res 'passed?)))
                        (test-assert
                          "failure message names newly introduced rule"
                          (string-contains (assoc-ref fail-res 'error) "mutate-literal-constant")))))
                  (lambda ()
                    (%rm-rf ws))))))

(when (semcp-available?)
  (test-group
    "deferred tool schemas, disk auto-sync, and define-module bindings"
    (let*
        ((tools (semcp-list-tools))
         (replace-meta
           (find
             (lambda (m)
               (equal? (assoc-ref m 'name) "ast_replace_pattern"))
             tools))
         (ws-meta
           (find
             (lambda (m)
               (equal? (assoc-ref m 'name) "workspace_manage"))
             tools)))
      (test-assert
        "ast_replace_pattern has _badb_defer #t and parameters"
        (and replace-meta
             (eq? #t (assoc-ref replace-meta '_badb_defer))
             (pair? (assoc-ref replace-meta 'parameters))))
      (test-assert
        "workspace_manage has _badb_defer #t and parameters"
        (and ws-meta
             (eq? #t (assoc-ref ws-meta '_badb_defer))
             (pair? (assoc-ref ws-meta 'parameters)))))
    (let*
        ((ws (mkdtemp "/tmp/badb-semcp-sync-XXXXXX"))
         (sample (string-append ws "/sample.scm")))
      (dynamic-wind
        (lambda ()
          #t)
        (lambda ()
          (string->file sample
                        (string-append
                          "(define-module (test sync-sample)\n"
                          "  #:use-module (srfi srfi-1)\n"
                          "  #:export (foo))\n\n"
                          "(define (foo x) (old-fn x 1))\n"))
          (semcp-init! #:workspace ws #:paths (list sample))
          ;; Simulate external disk edit (e.g. format-scheme) with newer mtime
          (string->file sample
                        (string-append
                          "(define-module (test sync-sample)\n"
                          "  #:use-module (srfi srfi-1)\n"
                          "  #:export (foo))\n\n"
                          "(define (foo x)\n"
                          "  (old-fn x 1))\n"))
          (let ((future (+ (car (gettimeofday)) 2))) (utime sample future future))
          (let
              ((rep-out
                 (semcp-call "ast_replace_pattern"
                             '(("pattern" . "(old-fn ?x ?y)")
                               ("replacement" . "(new-fn ?x ?y)")
                               ("expected_revision" . 1))
                             #:workspace
                             ws)))
            (test-assert
              "ast_replace_pattern avoids revision conflict after disk edit"
              (and (string? rep-out) (not (string-contains rep-out "Conflict"))))
            (test-assert
              "ast_replace_pattern notes staged state and dirty file"
              (and (string-contains rep-out "Staged in .semcp")
                   (string-contains rep-out "sample.scm"))))
          (semcp-call "commit_workspace" '() #:workspace ws)
          (test-assert
            "commit_workspace persists replacement to disk"
            (string-contains (file->string sample) "(new-fn x 1)"))
          (let
              ((bind-out (semcp-call "ast_analyze_bindings" '() #:workspace ws)))
            (test-assert
              "ast_analyze_bindings does not flag define-module imports"
              (and (string? bind-out) (not (string-contains bind-out "srfi-1"))))))
        (lambda ()
          (%rm-rf ws))))))

(spec-end)
(spec-exit)
