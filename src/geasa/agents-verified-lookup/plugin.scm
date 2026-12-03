;;; badb — Verbatim-Verified Lookup Tool (`verified_lookup`)
;;;
;;; Literature basis (Delegent & Google Research): sub-agents return an answer
;;; plus cited evidence lines that the harness checks verbatim against the
;;; source files on disk, acting as a centralized validation bottleneck that
;;; contains error amplification (4.4x vs 17.2x unverified).

(define-module (geasa agents-verified-lookup plugin)
               #:use-module (ice-9 format)
               #:use-module (ice-9 optargs)
               #:use-module (ice-9 textual-ports)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-13)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa agents-subagent plugin)
               #:use-module (geasa agents-tool plugin)
               #:export (%default-verified-lookup-tools
                          %verified-lookup-tool-schema
                          parse-cite-line
                          verify-citation
                          verify-citations-in-response
                          make-verified-lookup-tool
                          register-verified-lookup-tool!))

(define %default-verified-lookup-tools
        '("read_file" "fs-read-file" "ctx_search" "find_symbol" "symbols_overview"))

(define %verified-lookup-tool-schema
        `((name . "verified_lookup")
          (description . "Delegate a factual codebase/document lookup to a read-only sub-agent whose cited evidence lines are verified verbatim by the harness against the source files on disk.")
          (parameters .
                      ((type . "object")
                       (properties .
                                   ((query . ((type . "string") (description . "Factual question to answer with verbatim file citations")))
                                    (paths . ((type . "array") (items . ((type . "string"))) (description . "Optional candidate file paths to focus the lookup")))
                                    (allowed_tools . ((type . "array") (items . ((type . "string"))) (description . "Optional read-only tool names to grant")))
                                    (max_iterations . ((type . "integer") (description . "Max ReAct iterations (default: unlimited)")))))
                       (required . #("query"))))))

(define (parse-cite-line line)
        "Parse a 'CITE: <path> | <quote>' line into (path . quote), or #f."
        (let ((trimmed (string-trim-both line)))
          (and (string-prefix? "CITE:" trimmed)
               (let* ((rest (string-trim-both (substring trimmed 5)))
                      (sep (string-index rest #\|)))
                 (and sep
                      (let ((path (string-trim-both (substring rest 0 sep)))
                            (quote (string-trim-both (substring rest (+ sep 1)))))
                        (and (not (string-null? path))
                             (not (string-null? quote))
                             (cons path quote))))))))

(define (line-number-at-offset text idx)
        (let loop ((pos 0) (line 1))
                  (let ((nl (string-index text #\newline pos)))
                    (if (and nl (< nl idx))
                      (loop (+ nl 1) (+ line 1))
                      line))))

(define (resolve-citation-path path workspace)
        (cond
          ((file-exists? path) path)
          ((and (string? workspace)
                (not (string-prefix? "/" path))
                (file-exists? (string-append workspace "/" path)))
            (string-append workspace "/" path))
          (else #f)))

(define*
  (verify-citation path quote #:key (workspace (getcwd)))
  "Verify QUOTE verbatim against PATH on disk.
Returns ((path . path) (quote . quote) (verified? . bool) (line . int-or-#f))."
  (let
      ((resolved (resolve-citation-path path workspace)))
    (catch #t
      (lambda ()
        (if (not resolved)
          `((path . ,path) (quote . ,quote) (verified? . #f) (line . #f))
          (let*
              ((content
                 (call-with-input-file resolved
                                       (lambda (p)
                                         (set-port-encoding! p "UTF-8")
                                         (get-string-all p))))
               (idx (string-contains content quote)))
            (if idx
              `((path . ,path) (quote . ,quote)
                (verified? . #t)
                (line . ,(line-number-at-offset content idx)))
              `((path . ,path) (quote . ,quote) (verified? . #f) (line . #f))))))
      (lambda _
        ;; unreadable/decoding-failing file: report UNVERIFIED, never crash
        `((path . ,path) (quote . ,quote) (verified? . #f) (line . #f))))))

(define (format-citation-status res)
        (if (assoc-ref res 'verified?)
          (format #f "[VERIFIED ~a:~a] ~a"
                  (assoc-ref res 'path)
                  (assoc-ref res 'line)
                  (assoc-ref res 'quote))
          (format #f "[UNVERIFIED ~a] ~a"
                  (assoc-ref res 'path)
                  (assoc-ref res 'quote))))

(define* (verify-citations-in-response response #:key (workspace (getcwd)))
         "Check all 'CITE: <path> | <quote>' lines in RESPONSE verbatim against disk
and append a deterministic Verification Summary."
         (let* ((lines (string-split (or response "") #\newline))
                (citations (filter-map parse-cite-line lines))
                (checked (map (lambda (c)
                                (verify-citation (car c) (cdr c) #:workspace workspace))
                              citations))
                (total (length checked))
                (ok-count (count (lambda (r) (assoc-ref r 'verified?)) checked)))
           (if (zero? total)
             (string-append response "\n\n[WARNING: No CITE: lines provided by subagent; answer is unverified.]")
             (string-append
               response
               "\n\nVerification Summary: "
               (format #f "~a/~a citation(s) verified verbatim.\n" ok-count total)
               (string-join (map format-citation-status checked) "\n")))))

(define (build-verified-lookup-prompt query paths-raw)
        (let ((paths (cond
                       ((vector? paths-raw) (vector->list paths-raw))
                       ((list? paths-raw) paths-raw)
                       ((string? paths-raw) (list paths-raw))
                       (else '()))))
          (if (null? paths)
            (format #f "Answer this factual question with verbatim 'CITE: <file_path> | <verbatim_quote>' lines:\n\n~a"
                    query)
            (format #f "Answer this factual question focusing on [~a] with verbatim 'CITE: <file_path> | <verbatim_quote>' lines:\n\n~a"
                    (string-join paths ", ") query))))

(define*
  (make-verified-lookup-tool #:key
                             (parent-reg #f)
                             (default-allowed-tools %default-verified-lookup-tools)
                             (journal-dir ".badb/journal/subagents")
                             (workspace (getcwd)))
  "Construct the 'verified_lookup' <agentic-tool> bound to persona-fact-checker."
  (make-agentic-tool #:name
                     "verified_lookup"
                     #:persona-name
                     "verified_lookup"
                     #:default-persona-id
                     "persona-fact-checker"
                     #:schema
                     %verified-lookup-tool-schema
                     #:runner
                     (lambda (persona client args)
                       (with-tool-args args
                                       ((query query "") (paths-raw paths #f)
                                        (tools-raw allowed_tools #f)
                                        (max-iter max_iterations #f))
                                       (if
                                           (or (not (string? query)) (string-null? (string-trim-both query)))
                                         "Error: verified_lookup requires a non-empty 'query' string."
                                         (let*
                                             ((ext? (agentic-tool-external? persona))
                                              (remote (agentic-tool-remote persona))
                                              (tools
                                                (if ext?
                                                  '()
                                                  (normalize-string-list tools-raw default-allowed-tools)))
                                              (prompt (build-verified-lookup-prompt query paths-raw))
                                              (raw
                                                (run-subagent prompt
                                                              #:client
                                                              client
                                                              #:parent-reg
                                                              parent-reg
                                                              #:allowed-tools
                                                              tools
                                                              #:max-iterations
                                                              max-iter
                                                              #:system-prompt
                                                              (and persona (assoc-ref persona 'persona-text))
                                                              #:journal-dir
                                                              journal-dir
                                                              #:workspace
                                                              workspace
                                                              #:remote
                                                              remote)))
                                           (verify-citations-in-response raw #:workspace workspace)))))))

(define* (register-verified-lookup-tool! reg
                                         #:key
                                         (client #f)
                                         (config #f)
                                         (journal-dir ".badb/journal/subagents")
                                         (workspace (getcwd))
                                         (default-allowed-tools %default-verified-lookup-tools))
         "Register 'verified_lookup' in REG as an <agentic-tool>."
         (register-agentic-tool!
           reg
           (make-verified-lookup-tool #:parent-reg reg
                                      #:default-allowed-tools default-allowed-tools
                                      #:journal-dir journal-dir
                                      #:workspace workspace)
           #:client client
           #:config config))
