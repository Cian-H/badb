;;; badb — Parallel Chunk Extraction Tool (`extract_chunks`)
;;;
;;; Literature basis (MinionS): small models perform reliably when long
;;; documents are deterministically split into short, independent chunks (<1K
;;; tokens) and processed in parallel as single-step extraction jobs.

(define-module (geasa agents-extract-chunks plugin)
               #:use-module (ice-9 format)
               #:use-module (ice-9 optargs)
               #:use-module (ice-9 textual-ports)
               #:use-module (ice-9 threads)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-13)
               #:use-module (geasa foundation-util plugin)
               #:use-module (geasa agents-subagent plugin)
               #:use-module (geasa agents-tool plugin)
               #:export (%default-max-chunk-chars
                          %extract-chunks-tool-schema
                          chunk-text
                          make-extract-chunks-tool
                          register-extract-chunks-tool!))

(define %default-max-chunk-chars 2400)

(define %extract-chunks-tool-schema
        `((name . "extract_chunks")
          (description . "Deterministically split a long file or text into short independent chunks (<1K tokens each) and run single-step extraction in parallel across all chunks.")
          (parameters .
                      ((type . "object")
                       (properties .
                                   ((instruction . ((type . "string") (description . "Single-step extraction instruction applied to each chunk")))
                                    (file_path . ((type . "string") (description . "Path to file to chunk and extract from")))
                                    (text . ((type . "string") (description . "Raw text to chunk and extract from (used if file_path is omitted)")))
                                    (max_chunk_chars . ((type . "integer") (description . "Max characters per chunk (default: 2400, min: 200)")))
                                    (max_iterations . ((type . "integer") (description . "Max iterations per chunk (default: 1)")))))
                       (required . #("instruction"))))))

(define* (chunk-text text #:key (max-chars %default-max-chunk-chars))
         "Split TEXT on line boundaries into chunks of at most MAX-CHARS characters.
Returns a list of alists: ((index . i) (start-line . a) (end-line . b) (text . s))."
         (let ((budget (max 200 (if (integer? max-chars) max-chars %default-max-chunk-chars)))
               (lines (string-split (if (string? text) text "") #\newline)))
           (let loop ((rest lines) (line-no 1) (cur-lines '()) (cur-chars 0)
                      (cur-start 1) (idx 1) (acc '()))
                     (cond
                       ((null? rest)
                         (let ((final (if (null? cur-lines)
                                        acc
                                        (cons `((index . ,idx)
                                                (start-line . ,cur-start)
                                                (end-line . ,(- line-no 1))
                                                (text . ,(string-join (reverse cur-lines) "\n")))
                                              acc))))
                           (reverse final)))
                       (else
                         (let* ((ln (car rest))
                                (ln-len (+ (string-length ln) 1)))
                           (if (and (pair? cur-lines) (> (+ cur-chars ln-len) budget))
                             (loop rest
                                   line-no
                                   '()
                                   0
                                   line-no
                                   (+ idx 1)
                                   (cons `((index . ,idx)
                                           (start-line . ,cur-start)
                                           (end-line . ,(- line-no 1))
                                           (text . ,(string-join (reverse cur-lines) "\n")))
                                         acc))
                             (loop (cdr rest)
                                   (+ line-no 1)
                                   (cons ln cur-lines)
                                   (+ cur-chars ln-len)
                                   cur-start
                                   idx
                                   acc))))))))

(define (read-chunk-source file-path raw-text)
        "Read source text from FILE-PATH if given, otherwise return RAW-TEXT."
        (cond
          ((and (string? file-path) (not (string-null? (string-trim-both file-path))))
            (if (file-exists? file-path)
              (cons #t (call-with-input-file file-path
                                             (lambda (p)
                                               (set-port-encoding! p "UTF-8")
                                               (get-string-all p))))
              (cons #f (format #f "Error: file not found: ~a" file-path))))
          ((and (string? raw-text) (not (string-null? raw-text)))
            (cons #t raw-text))
          (else
            (cons #f "Error: extract_chunks requires either 'file_path' or 'text'."))))

(define (none-response? str)
        (let ((trimmed (string-upcase (string-trim-both (or str "")))))
          (or (string-null? trimmed)
              (string=? trimmed "NONE")
              (string=? trimmed "NONE."))))

(define (build-chunk-prompt instruction chunk)
        (format #f "Instruction: ~a\n\nDocument Chunk (lines ~a-~a):\n```\n~a\n```"
                instruction
                (assoc-ref chunk 'start-line)
                (assoc-ref chunk 'end-line)
                (assoc-ref chunk 'text)))

(define (run-chunk-extractions chunks instruction client parent-reg max-iter sys journal-dir remote)
        (let* ((raw-results
                 (par-map
                   (lambda (chunk)
                     (let ((ans (run-subagent (build-chunk-prompt instruction chunk)
                                              #:client client
                                              #:parent-reg parent-reg
                                              #:allowed-tools '()
                                              #:max-iterations max-iter
                                              #:system-prompt sys
                                              #:journal-dir journal-dir
                                              #:remote remote)))
                       (cons chunk ans)))
                   chunks))
               (kept (filter (lambda (pair) (not (none-response? (cdr pair))))
                             raw-results)))
          (if (null? kept)
            (format #f "NONE_FOUND (scanned ~a chunk(s))" (length chunks))
            (string-join
              (map (lambda (pair)
                     (let ((c (car pair))
                           (ans (cdr pair)))
                       (format #f "[Chunk ~a | lines ~a-~a]\n~a"
                               (assoc-ref c 'index)
                               (assoc-ref c 'start-line)
                               (assoc-ref c 'end-line)
                               ans)))
                   kept)
              "\n\n"))))

(define*
  (make-extract-chunks-tool #:key
                            (parent-reg #f)
                            (journal-dir ".badb/journal/subagents"))
  "Construct the 'extract_chunks' <agentic-tool> bound to persona-extractor."
  (make-agentic-tool #:name
                     "extract_chunks"
                     #:persona-name
                     "extract_chunks"
                     #:default-persona-id
                     "persona-extractor"
                     #:schema
                     %extract-chunks-tool-schema
                     #:runner
                     (lambda (persona client args)
                       (with-tool-args args
                                       ((instruction instruction "")
                                        (file-path file_path #f)
                                        (raw-text text #f)
                                        (max-chars max_chunk_chars %default-max-chunk-chars)
                                        (max-iter max_iterations 1))
                                       (if
                                           (or (not (string? instruction)) (string-null? (string-trim-both instruction)))
                                         "Error: extract_chunks requires a non-empty 'instruction' string."
                                         (let
                                             ((src (read-chunk-source file-path raw-text)))
                                           (if (not (car src))
                                             (cdr src)
                                             (let*
                                                 ((chunks (chunk-text (cdr src) #:max-chars max-chars))
                                                  (ext? (agentic-tool-external? persona))
                                                  (remote (agentic-tool-remote persona))
                                                  (sys (and persona (assoc-ref persona 'persona-text)))
                                                  (iters
                                                    (if (and (integer? max-iter) (> max-iter 0))
                                                      max-iter
                                                      1)))
                                               (run-chunk-extractions chunks
                                                                      instruction
                                                                      client
                                                                      parent-reg
                                                                      iters
                                                                      sys
                                                                      journal-dir
                                                                      remote)))))))))

(define* (register-extract-chunks-tool! reg
                                        #:key
                                        (client #f)
                                        (config #f)
                                        (journal-dir ".badb/journal/subagents"))
         "Register 'extract_chunks' in REG as an <agentic-tool>."
         (register-agentic-tool!
           reg
           (make-extract-chunks-tool #:parent-reg reg
                                     #:journal-dir journal-dir)
           #:client client
           #:config config))
