;;; (geasa capabilities-structural-editing plugin) — Structural AST Editing via semcp
;;;
;;; Integrates the `semcp` (structural-editing-mcp) binary as a first-class
;;; geis capability bundle.  Tool calls invoke `semcp --session <dir> call`
;;; directly via `open-pipe*' (no shell interpolation), keeping staged AST
;;; edits and branch workspaces persistent across turns, while hooking
;;; `commit_workspace` into `runtimes-rollback` checkpoints.

(define-module
  (geasa capabilities-structural-editing plugin)
  #:use-module
  (badb kernel registry)
  #:use-module
  (geasa runtimes-rollback plugin)
  #:use-module
  (json)
  #:use-module
  (ice-9 format)
  #:use-module
  (ice-9 regex)
  #:use-module
  (geasa foundation-util plugin)
  #:use-module
  (ice-9 textual-ports)
  #:use-module
  (srfi srfi-1)
  #:use-module
  (srfi srfi-13)
  #:export
  (semcp-binary semcp-available?
                semcp-init!
                semcp-call
                semcp-list-tools
                semcp-filter-bindings-report
                register-structural-editing-tools!
                make-semcp-lint-validator))

;; ---- binary discovery -----------------------------------------------------

(define semcp-binary (make-parameter #f))

(define (%resolve-semcp-binary)
        (or
          (let ((override (semcp-binary))) (and (executable-file? override) override))
          (let ((env-bin (getenv "BADB_SEMCP_BIN")))
            (and (executable-file? env-bin) env-bin))
          (find-in-path "semcp")))

(define (semcp-available?)
        "Return #t when the `semcp' binary is resolved and executable."
        (and (%resolve-semcp-binary) #t))

;; ---- subprocess execution -------------------------------------------------

(define (%run-semcp args)
        "Invoke `semcp' with ARGS (list of strings, no shell), capturing both stdout and stderr.
Returns (EXIT-OK? . OUTPUT-STRING)."
        (let ((bin (%resolve-semcp-binary)))
          (if bin
            (catch #t
              (lambda ()
                (let*
                    ((p (pipe)) (r-port (car p)) (w-port (cdr p)) (pid (primitive-fork)))
                  (if (= pid 0)
                    (begin (close-port r-port)
                           (dup2 (port->fdes w-port) 1)
                           (dup2 (port->fdes w-port) 2)
                           (close-port w-port)
                           (catch #t
                             (lambda ()
                               (apply execlp bin bin args))
                             (lambda _
                               (primitive-exit 127))))
                    (begin (close-port w-port)
                           (let*
                               ((out (get-string-all r-port))
                                (_ (close-port r-port))
                                (st (cdr (waitpid pid)))
                                (code (status:exit-val st))
                                (sig (status:term-sig st))
                                (clean
                                  (if (eof-object? out)
                                    ""
                                    (string-trim-both out))))
                             (cons (and code (zero? code))
                                   (if
                                       (and (not (and code (zero? code))) (string-null? clean))
                                     (format #f "semcp exited with status=~a signal=~a (no output)" code sig)
                                     clean)))))))
              (lambda (key . err-args)
                (cons #f (format #f "semcp subprocess error (~a): ~s" key err-args))))
            (cons #f "semcp unavailable: binary not found on PATH"))))

(define (%parse-json-safe str)
        (catch #t
          (lambda () (json-string->scm str))
          (lambda _ #f)))

(define (%extract-semcp-output ok? raw)
        (let ((parsed (%parse-json-safe raw)))
          (cond
            ((not (pair? parsed))
              (if ok?
                raw
                (string-append "semcp error: "
                               (if
                                   (and (string? raw) (not (string-null? (string-trim-both raw))))
                                 raw
                                 "subprocess failed with empty output"))))
            ((assoc-ref parsed "ok")
              (let ((res (assoc-ref parsed "result")))
                (cond
                  ((string? res) res)
                  (res (scm->json-string res))
                  (else raw))))
            (else
              (let
                  ((err (or (assoc-ref parsed "error") (assoc-ref parsed "result") raw)))
                (string-append "semcp error: "
                               (if (string? err)
                                 err
                                 (scm->json-string err))))))))

;; ---- session & tool API ---------------------------------------------------

(define (%default-session-dir workspace)
        (string-append (string-trim-right workspace #\/) "/.semcp"))

(define*
  (semcp-init! #:key (workspace (getcwd)) (session-dir #f) (paths '()))
  "Initialize a staged .semcp session for WORKSPACE."
  (if (semcp-available?)
    (let*
        ((sdir (or session-dir (%default-session-dir workspace)))
         (args (append (list "--session" sdir "init") paths (list "--json")))
         (res (%run-semcp args)))
      (%extract-semcp-output (car res) (cdr res)))
    "semcp unavailable: binary not found on PATH"))

(define (semcp-list-tools)
        "Query `semcp tools --json' and return a list of tool metadata alists
ready for `registry-attach!'."
        (if (semcp-available?)
          (let*
              ((res (%run-semcp '("tools" "--json")))
               (parsed (and (car res) (%parse-json-safe (cdr res))))
               (tools (and (pair? parsed) (assoc-ref parsed "tools"))))
            (if (vector? tools)
              (filter-map
                (lambda (entry)
                  (let
                      ((name (and (pair? entry) (assoc-ref entry "name")))
                       (desc (and (pair? entry) (assoc-ref entry "description")))
                       (schema (and (pair? entry) (assoc-ref entry "inputSchema"))))
                    (and (string? name)
                         `((name . ,name) (description . ,(or desc ""))
                           (_badb_defer . #t)
                           (parameters . ,(or schema '((type . "object"))))))))
                (vector->list tools))
              '()))
          '()))

(define (%encode-args args)
        (cond
          ((string? args) args)
          ((or (not args) (null? args)) "{}")
          (else (scm->json-string args))))

(define %no-sync-tools
        '("workspace_manage" "workspace_create_file" "commit_workspace"))

(define %staging-mutation-tools
        '("ast_modify" "ast_remove"
          "ast_relocate"
          "ast_rename"
          "ast_replace_pattern"
          "ast_extract_variable"
          "ast_extract_function"))

(define (%read-json-file path)
        "Read and parse JSON file PATH, or return #f if missing/invalid."
        (and (string? path)
             (file-exists? path)
             (catch #t
               (lambda ()
                 (%parse-json-safe (file->string path)))
               (lambda _
                 #f))))

(define (%find-workspace-entry state ws-id)
        "Return the workspace alist for WS-ID from parsed semcp STATE, or #f."
        (let
            ((workspaces (and (pair? state) (assoc-ref state "workspaces"))))
          (and (vector? workspaces)
               (find
                 (lambda (ws)
                   (and (pair? ws) (equal? (assoc-ref ws "id") ws-id)))
                 (vector->list workspaces)))))

(define (%mtime>? disk-st state-st)
        "Return #t when DISK-ST has a strictly newer modification time than STATE-ST."
        (let
            ((d-sec (stat:mtime disk-st)) (s-sec (stat:mtime state-st)))
          (or (> d-sec s-sec)
              (and (= d-sec s-sec) (> (stat:mtimensec disk-st) (stat:mtimensec state-st))))))

(define (%stale-clean-files state-file ws-entry)
        "Return list of clean file paths in WS-ENTRY whose disk mtime is newer than STATE-FILE."
        (let
            ((state-st (false-if-exception (stat state-file)))
             (files (and (pair? ws-entry) (assoc-ref ws-entry "files"))))
          (if (and state-st (vector? files))
            (filter-map
              (lambda (entry)
                (let
                    ((path (and (pair? entry) (assoc-ref entry "path")))
                     (clean? (and (pair? entry) (eq? (assoc-ref entry "clean") #t))))
                  (and clean?
                       (string? path)
                       (file-exists? path)
                       (let ((disk-st (false-if-exception (stat path))))
                         (and disk-st (%mtime>? disk-st state-st) path)))))
              (vector->list files))
            '())))

(define (%args->alist args)
        (cond
          ((pair? args) args)
          ((string? args) (or (%parse-json-safe args) '()))
          (else '())))

(define (%args-ref alist key)
        (or (assoc-ref alist key)
            (assoc-ref alist
                       (if (string? key)
                         (string->symbol key)
                         key))))

(define (%args-without-revision alist)
        (filter
          (lambda (kv)
            (not
              (or (equal? (car kv) "expected_revision") (eq? (car kv) 'expected_revision))))
          alist))

(define
  (%sync-disk-edits! sdir state-file tool-name args-alist)
  "Sync externally modified clean files on disk into semcp session SDIR before TOOL-NAME.
When the default workspace has no dirty staged files, re-initializes the session
with its tracked files so `semcp' resets base_revision=1 and avoids false
revision-conflict errors; otherwise reloads only the stale clean files."
  (if
      (or (member tool-name %no-sync-tools) (not (file-exists? state-file)))
    args-alist
    (let*
        ((ws-id (or (%args-ref args-alist "workspace_id") "default"))
         (state (%read-json-file state-file))
         (ws-entry (%find-workspace-entry state ws-id))
         (stale (%stale-clean-files state-file ws-entry)))
      (if (null? stale)
        args-alist
        (let*
            ((dirty (%dirty-workspace-files state-file ws-id))
             (files-vec (and (pair? ws-entry) (assoc-ref ws-entry "files")))
             (all-paths
               (if (vector? files-vec)
                 (filter-map
                   (lambda (e)
                     (let ((p (and (pair? e) (assoc-ref e "path"))))
                       (and (string? p) (file-exists? p) p)))
                   (vector->list files-vec))
                 '())))
          (if
              (and (string=? ws-id "default") (null? dirty) (pair? all-paths))
            (let
                ((res
                   (%run-semcp (append (list "--session" sdir "init") all-paths (list "--json"))))
                 (exp-rev (%args-ref args-alist "expected_revision")))
              (if (and (car res) (integer? exp-rev))
                (%args-without-revision args-alist)
                args-alist))
            (let*
                ((rev-before (and (pair? ws-entry) (assoc-ref ws-entry "revision")))
                 (reload-args
                   `(("action" . "reload") ("workspace_id" . ,ws-id)
                     ("files" . ,(list->vector stale))))
                 (res
                   (%run-semcp
                     (list "--session"
                           sdir
                           "call"
                           "workspace_manage"
                           (scm->json-string reload-args)
                           "--json")))
                 (exp-rev (%args-ref args-alist "expected_revision")))
              (if
                  (and (car res) (integer? exp-rev) (integer? rev-before) (= exp-rev rev-before))
                (%args-without-revision args-alist)
                args-alist))))))))

(define (%dirty-workspace-files state-file ws-id)
        "Return list of dirty file paths in WS-ID from STATE-FILE."
        (let*
            ((state (%read-json-file state-file))
             (ws-entry (%find-workspace-entry state ws-id))
             (files (and (pair? ws-entry) (assoc-ref ws-entry "files"))))
          (if (vector? files)
            (filter-map
              (lambda (entry)
                (and (pair? entry)
                     (not (eq? (assoc-ref entry "clean") #t))
                     (assoc-ref entry "path")))
              (vector->list files))
            '())))

(define (%file-define-module-indices path)
        "Return 0-based top-level form indices of (define-module ...) forms in PATH."
        (if
            (and (string? path) (file-exists? path) (string-suffix? ".scm" path))
          (catch #t
            (lambda ()
              (call-with-input-file path
                                    (lambda (port)
                                      (let loop
                                        ((idx 0) (acc '()))
                                        (let ((form (read port)))
                                          (if (eof-object? form)
                                            (reverse acc)
                                            (loop (+ idx 1)
                                                  (if
                                                      (and (pair? form) (eq? (car form) 'define-module))
                                                    (cons idx acc)
                                                    acc))))))))
            (lambda _
              '()))
          '()))

(define
  (%workspace-define-module-coords state-file ws-id)
  "Return list of (FILE-IDX . FORM-IDX) pairs for define-module forms in WS-ID."
  (let*
      ((state (%read-json-file state-file))
       (ws-entry (%find-workspace-entry state ws-id))
       (files (and (pair? ws-entry) (assoc-ref ws-entry "files"))))
    (if (vector? files)
      (let loop
        ((fidx 0) (entries (vector->list files)) (acc '()))
        (if (null? entries)
          (reverse acc)
          (let*
              ((path (and (pair? (car entries)) (assoc-ref (car entries) "path")))
               (d-indices (%file-define-module-indices path))
               (pairs
                 (map
                   (lambda (i)
                     (cons fidx i))
                   d-indices)))
            (loop (+ fidx 1) (cdr entries) (append (reverse pairs) acc)))))
      '())))

(define %binding-finding-rx
        (make-regexp "^  ([0-9]+)\\. (.+\\[0, ([0-9]+), ([0-9]+)[],].*)$"))

(define %binding-section-rx (make-regexp "^([A-Za-z ]+) \\([0-9]+\\):$"))

(define
  (semcp-filter-bindings-report report excluded-coords)
  "Filter findings inside EXCLUDED-COORDS ((file-idx . form-idx) ...) out of
an `ast_analyze_bindings' REPORT string."
  (if
      (or (null? excluded-coords) (not (string? report)))
    report
    (let*
        ((lines (string-split report #\newline))
         (sections '())
         (cur-sec #f)
         (cur-items '())
         (skipping? #f))
      (define (flush-sec!)
              (when (and cur-sec (pair? cur-items))
                (set! sections (cons (cons cur-sec (reverse cur-items)) sections)))
              (set! cur-sec #f)
              (set! cur-items '()))
      (for-each
        (lambda (line)
          (let
              ((sec-m (regexp-exec %binding-section-rx line))
               (find-m (regexp-exec %binding-finding-rx line)))
            (cond
              (sec-m (flush-sec!)
                     (set! cur-sec (match:substring sec-m 1))
                     (set! skipping? #f))
              (find-m
                (let
                    ((fidx (string->number (match:substring find-m 3)))
                     (form-idx (string->number (match:substring find-m 4))))
                  (if (member (cons fidx form-idx) excluded-coords)
                    (set! skipping? #t)
                    (begin (set! skipping? #f)
                           (set! cur-items (cons (list (match:substring find-m 2)) cur-items))))))
              ((and (string-prefix? "     " line) (not skipping?) (pair? cur-items))
                (set-car! cur-items (append (car cur-items) (list line))))
              (else (set! skipping? #f)))))
        lines)
      (flush-sec!)
      (let*
          ((ordered (reverse sections))
           (total
             (fold
               (lambda (s acc)
                 (+ acc (length (cdr s))))
               0
               ordered)))
        (if (zero? total)
          "No unused or shadowed variable bindings detected."
          (string-append
            (format #f "Variable Scope & Binding Report (~a findings):\n\n" total)
            (string-join
              (map
                (lambda (sec)
                  (let*
                      ((title (car sec)) (items (cdr sec))
                       (hdr (format #f "~a (~a):" title (length items)))
                       (numbered
                         (let loop
                           ((i 1) (rest items) (out '()))
                           (if (null? rest)
                             (reverse out)
                             (let*
                                 ((item (car rest))
                                  (first-line (format #f "  ~a. ~a" i (car item)))
                                  (rest-lines (cdr item)))
                               (loop (+ i 1) (cdr rest)
                                     (cons (string-join (cons first-line rest-lines) "\n") out)))))))
                    (string-join (cons hdr numbered) "\n")))
                ordered)
              "\n\n")
            "\n\n"))))))

(define*
  (semcp-call tool-name
              args
              #:key
              (workspace (getcwd))
              (session-dir #f)
              (rollback-mgr #f))
  "Invoke `semcp' TOOL-NAME with ARGS alist/JSON string.
Auto-syncs externally modified clean files before running, creates a
`runtimes-rollback' checkpoint before `commit_workspace', notes dirty
staged files after AST mutations, and filters `define-module' noise
from `ast_analyze_bindings'."
  (if (semcp-available?)
    (let*
        ((sdir (or session-dir (%default-session-dir workspace)))
         (state-file (string-append sdir "/state.json")))
      (unless (file-exists? state-file)
        (semcp-init! #:workspace workspace #:session-dir sdir))
      (let*
          ((raw-alist (%args->alist args))
           (synced-alist (%sync-disk-edits! sdir state-file tool-name raw-alist))
           (ws-id (or (%args-ref synced-alist "workspace_id") "default")))
        (when
            (and rollback-mgr (string=? tool-name "commit_workspace"))
          (create-checkpoint! rollback-mgr "pre-semcp-commit"))
        (let*
            ((json-args
               (if
                   (and (string? args) (eq? synced-alist raw-alist))
                 args
                 (%encode-args synced-alist)))
             (res (%run-semcp (list "--session" sdir "call" tool-name json-args "--json")))
             (base-out (%extract-semcp-output (car res) (cdr res)))
             (filtered-out
               (if
                   (and (car res) (string=? tool-name "ast_analyze_bindings"))
                 (semcp-filter-bindings-report base-out
                                               (%workspace-define-module-coords state-file ws-id))
                 base-out)))
          (if
              (and (car res) (member tool-name %staging-mutation-tools))
            (let
                ((dirty (%dirty-workspace-files state-file ws-id)))
              (if (pair? dirty)
                (string-append filtered-out
                               (format #f
                                       "\n[Staged in .semcp (not yet written to disk). Dirty files: ~a. Call commit_workspace to write staged changes to disk.]"
                                       (string-join dirty ", ")))
                filtered-out))
            filtered-out))))
    "semcp unavailable: binary not found on PATH"))

;; ---- registry wiring ------------------------------------------------------

(define* (register-structural-editing-tools! reg
                                             #:key (workspace (getcwd))
                                             (session-dir #f)
                                             (rollback-mgr #f))
         "Register all `semcp' structural editing and analysis tools in REG.
Returns the number of registered tools, or 0 if `semcp' is unavailable."
         (let ((tools (semcp-list-tools)))
           (for-each
             (lambda (meta)
               (let ((name (assoc-ref meta 'name)))
                 (registry-attach!
                   reg
                   name
                   (lambda (args)
                     (semcp-call name args
                                 #:workspace workspace
                                 #:session-dir session-dir
                                 #:rollback-mgr rollback-mgr))
                   #:metadata meta)))
             tools)
           (length tools)))
(define (%with-temp-dir proc)
        (let
            ((dir (mkdtemp "/tmp/badb-semcp-lint-XXXXXX")))
          (dynamic-wind
            (lambda ()
              #t)
            (lambda ()
              (proc dir))
            (lambda ()
              (false-if-exception (system* "rm" "-rf" dir))))))

(define (%lint-single-file file)
        "Run `semcp lint` on FILE inside an isolated temp session directory so
unrelated workspace files are never loaded or linted."
        (%with-temp-dir
          (lambda (sdir)
            (%run-semcp (list "--session" sdir "lint" file "--fail-on" "error" "--json")))))

(define (%lint-result-text raw)
        "Extract the \"result\" string from `semcp lint --json` output, tolerating
leading warning lines before the JSON payload."
        (let*
            ((lines (string-split raw #\newline))
             (parsed
               (or (%parse-json-safe raw)
                   (any
                     (lambda (line)
                       (and (string-prefix? "{" (string-trim line)) (%parse-json-safe line)))
                     (reverse lines)))))
          (and (pair? parsed)
               (let ((res (assoc-ref parsed "result"))) (and (string? res) res)))))

(define %lint-header-rx
        (make-regexp "^[0-9]+\\. \\[([A-Z]+)\\] (\\[[^]]*\\] )?(.+)$"))

(define
  (%flush-finding cur-level cur-rule cur-body acc)
  (if
      (and cur-level (string=? cur-level "ERROR") cur-rule)
    (let*
        ((body-str (string-join (reverse cur-body) "\n"))
         (key
           (if (string-null? body-str)
             cur-rule
             (string-append cur-rule "\n" body-str)))
         (disp
           (if (string-null? body-str)
             (string-append "[ERROR] " cur-rule)
             (string-append "[ERROR] " cur-rule "\n" body-str))))
      (cons (cons key disp) acc))
    acc))

(define (%parse-error-findings result-text)
        "Parse `semcp lint` result text into a list of (KEY . DISPLAY) pairs for
[ERROR] findings only. KEY strips finding index and AST node path so
pre-existing findings shifted by edits elsewhere still match."
        (if (string? result-text)
          (let loop
            ((lines (string-split result-text #\newline))
             (cur-level #f)
             (cur-rule #f)
             (cur-body '())
             (acc '()))
            (if (null? lines)
              (reverse (%flush-finding cur-level cur-rule cur-body acc))
              (let*
                  ((line (car lines)) (m (regexp-exec %lint-header-rx line)))
                (cond
                  (m
                    (loop (cdr lines) (match:substring m 1) (match:substring m 3) '()
                          (%flush-finding cur-level cur-rule cur-body acc)))
                  ((and cur-level (string-prefix? "   " line))
                    (loop (cdr lines) cur-level cur-rule (cons line cur-body) acc))
                  (else
                    (loop (cdr lines) #f #f '() (%flush-finding cur-level cur-rule cur-body acc)))))))
          '()))

(define (%remove-one-key key keys)
        (cond
          ((null? keys) '())
          ((string=? key (car keys)) (cdr keys))
          (else (cons (car keys) (%remove-one-key key (cdr keys))))))

(define
  (%diff-error-findings base-errors cand-errors)
  "Return findings in CAND-ERRORS not already accounted for by BASE-ERRORS
(multiset subtraction by finding key)."
  (let loop
    ((rest cand-errors) (rem-base (map car base-errors)) (added '()))
    (if (null? rest)
      (reverse added)
      (let ((entry (car rest)))
        (if (member (car entry) rem-base)
          (loop (cdr rest) (%remove-one-key (car entry) rem-base) added)
          (loop (cdr rest) rem-base (cons entry added)))))))

(define (%validate-lint-candidate file code)
        (let
            ((cand-res
               (%with-temp-dir
                 (lambda (tmp)
                   (let
                       ((cand-file (string-append tmp "/candidate.scm")))
                     (string->file cand-file code)
                     (%lint-single-file cand-file))))))
          (if (car cand-res)
            '((passed? . #t))
            (let
                ((cand-errors (%parse-error-findings (%lint-result-text (cdr cand-res)))))
              (cond
                ((null? cand-errors)
                  `((passed? . #f)
                    (error . ,(%extract-semcp-output (car cand-res) (cdr cand-res)))))
                ((file-exists? file)
                  (let*
                      ((base-res (%lint-single-file file))
                       (base-errors
                         (if (car base-res)
                           '()
                           (%parse-error-findings (%lint-result-text (cdr base-res)))))
                       (new-errors (%diff-error-findings base-errors cand-errors)))
                    (if (null? new-errors)
                      '((passed? . #t))
                      `((passed? . #f) (error . ,(string-join (map cdr new-errors) "\n\n"))))))
                (else `((passed? . #f) (error . ,(string-join (map cdr cand-errors) "\n\n")))))))))

(define*
  (make-semcp-lint-validator #:key (session-dir #f))
  "Return a `runtimes-verify' validator procedure that runs `semcp lint' on `.scm'
files in an isolated session and only fails on newly introduced [ERROR] findings."
  (lambda (ctx)
    (let
        ((file (assoc-ref ctx 'file)) (code (assoc-ref ctx 'code)))
      (if
          (and (semcp-available?) (string? file) (string-suffix? ".scm" file))
        (if (string? code)
          (%validate-lint-candidate file code)
          (if (file-exists? file)
            (let ((res (%lint-single-file file)))
              (if (car res)
                '((passed? . #t))
                `((passed? . #f) (error . ,(%extract-semcp-output (car res) (cdr res))))))
            '((passed? . #t))))
        '((passed? . #t))))))