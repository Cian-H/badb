;;; badb — Pluggable Context Compaction & Token Management
;;;
;;; Heavily customizable context window governance and compaction engine.
;;; Supports multiple pluggable token estimation algorithms and compaction
;;; strategies: surgical tool-result pruning, semantic summarization,
;;; sliding-window recency, journal-checkpoint offloading, and composable pipelines.

(define-module (geasa runtimes-context plugin)
               #:use-module (geasa foundation-util plugin)
               #:use-module (badb kernel journal)
               #:use-module (json)
               #:use-module
               (ice-9 format)
               #:use-module
               (srfi srfi-1)
               #:use-module
               (srfi srfi-9)
               #:use-module
               (srfi srfi-13)
               #:use-module (pipe)
               #:export
               (<context-compactor> make-context-compactor
                                    context-compactor?
                                    context-compactor-max-tokens
                                    context-compactor-reserve-tokens
                                    context-compactor-estimator
                                    context-compactor-strategy
                                    context-compactor-pinned-roles
                                    context-compactor-watermark
                                    context-compactor-effective-ceiling
                                    context-compactor-effective-trigger
                                    set-context-compactor-max-tokens!
                                    set-context-compactor-reserve-tokens!
                                    set-context-compactor-estimator!
                                    set-context-compactor-strategy!
                                    char-heuristic-estimator
                                    word-heuristic-estimator
                                    estimate-message-tokens
                                    estimate-conversation-tokens
                                    tool-token-estimate
                                    strategy-prune-reasoning
                                    strategy-prune-tool-results
                                    strategy-sliding-window
                                    strategy-summarize-older-turns
                                    strategy-journal-offload
                                    strategy-pipeline
                                    strategy-cascading
                                    latest-user-message
                                    first-user-message
                                    compaction-needed?
                                    compact-messages))

;;;
;;; Token Estimators
;;;
(define (content->string content)
        "Convert content to a string representation for token estimation."
        (safe-json-string content))

(define (tool-calls->string tc-val)
        "Convert tool-calls structure to a string representation."
        (cond
          ((vector? tc-val)
            (catch #t
              (lambda () (scm->json-string tc-val))
              (lambda (_k . _a) (object->string tc-val))))
          ((pair? tc-val)
            (catch #t
              (lambda () (scm->json-string (list->vector tc-val)))
              (lambda (_k . _a) (object->string tc-val))))
          ((string? tc-val) tc-val)
          (else "")))

(define (char-heuristic-estimator text)
        "Heuristic estimation assuming ~4 characters per token (OpenAI/Llama average)."
        (if (non-empty-string? text)
          (max 1 (quotient (+ (string-length text) 3) 4))
          0))

(define (word-heuristic-estimator text)
        "Heuristic estimation assuming ~1.3 tokens per whitespace-separated word."
        (if (non-empty-string? text)
          (let ((len (string-length text)))
            (let loop
              ((i 0) (in-word? #f) (wcount 0))
              (if (>= i len)
                (let
                    ((final-wcount
                       (if in-word?
                         (+ wcount 1)
                         wcount)))
                  (max 1 (inexact->exact (round (* final-wcount 1.3)))))
                (let ((c (string-ref text i)))
                  (if (char-whitespace? c)
                    (loop (+ i 1) #f
                          (if in-word?
                            (+ wcount 1)
                            wcount))
                    (loop (+ i 1) #t wcount))))))
          0))

(define* (estimate-message-tokens msg #:optional (estimator char-heuristic-estimator))
         "Estimate token count of a single message alist."
         (let*
             ((role-str (message-role msg))
              (content-str (content->string (message-content msg)))
              (tool-calls (or (assoc-ref msg "tool_calls") (assoc-ref msg 'tool_calls) #f))
              (tc-str (tool-calls->string tool-calls)))
           (+ 4
              ;; message framing overhead
              (estimator role-str)
              (estimator content-str)
              (estimator tc-str))))

(define* (estimate-conversation-tokens messages #:optional (estimator char-heuristic-estimator))
         "Calculate aggregate token count for a list or vector of messages."
         (let ((msg-list (if (vector? messages) (vector->list messages) messages)))
           (fold (lambda (msg acc) (+ acc (estimate-message-tokens msg estimator)))
                 2 ;; conversation priming tokens
                 msg-list)))

(define (tool-token-estimate tool-spec-or-text)
        "Estimate token count for a tool schema or tool observation text using character count / 3.8."
        (let ((text (cond
                      ((string? tool-spec-or-text) tool-spec-or-text)
                      ((or (pair? tool-spec-or-text) (vector? tool-spec-or-text))
                        (safe-json-string tool-spec-or-text))
                      (else (object->string tool-spec-or-text)))))
          (if (non-empty-string? text)
            (max 1 (inexact->exact (round (/ (string-length text) 3.8))))
            0)))

;;;
;;; Compaction Strategies
;;;
(define (system-message? msg)
        "Return #t if MSG has role 'system'."
        (and (pair? msg) (string=? (message-role msg) "system")))

(define (assistant-has-reasoning? msg)
        (and (pair? msg)
             (string=? (message-role msg) "assistant")
             (let ((r (or (assoc-ref msg (quote reasoning_content))
                          (assoc-ref msg "reasoning_content"))))
               (and (string? r) (not (string-null? r))))))

(define (strip-reasoning msg)
        (filter (lambda (pair)
                  (not (or (eq? (car pair) (quote reasoning_content))
                           (equal? (car pair) "reasoning_content"))))
                msg))

(define* (strategy-prune-reasoning messages #:optional (k 1) #:key (retain-window #f))
         "Keep reasoning_content ONLY on the most recent K assistant messages that have it.
For any earlier assistant message with reasoning_content, strip the reasoning_content field."
         (let* ((k-val (cond
                         ((number? retain-window) retain-window)
                         ((number? k) k)
                         (else 1)))
                (effective-k (max 0 k-val))
                (msg-list (if (vector? messages) (vector->list messages) messages)))
           (let loop ((rest (reverse msg-list))
                      (retained 0)
                      (acc (quote ())))
                     (if (null? rest)
                       acc
                       (let ((msg (car rest)))
                         (if (assistant-has-reasoning? msg)
                           (if (< retained effective-k)
                             (loop (cdr rest) (+ retained 1) (cons msg acc))
                             (loop (cdr rest) retained (cons (strip-reasoning msg) acc)))
                           (loop (cdr rest) retained (cons msg acc))))))))

(define (partition-system-prompt messages keep?)
        "Split MESSAGES into (cons sys-msg-or-#f pool)."
        (if
            (and keep? (pair? messages) (system-message? (car messages)))
          (cons (car messages) (cdr messages))
          (cons #f messages)))

(define (attach-system sys-msg msgs)
        "Prepend SYS-MSG to MSGS if present."
        (if sys-msg
          (cons sys-msg msgs)
          msgs))

(define (prune-single-tool-output msg max-chars placeholder-generator)
        "Prune MSG if it is a tool output exceeding MAX-CHARS."
        (let ((content (message-content msg)))
          (if
              (and (string=? (message-role msg) "tool")
                   (string? content)
                   (> (string-length content) max-chars))
            (let*
                ((line-count (max 1 (string-count content #\newline)))
                 (stub
                   (if (procedure? placeholder-generator)
                     (placeholder-generator msg)
                     (format #f
                             "[Pruned tool output (~a lines, ~a chars) — completed]"
                             line-count
                             (string-length content)))))
              (map
                (lambda (pair)
                  (if
                      (or (eq? (car pair) 'content) (equal? (car pair) "content"))
                    (cons (car pair) stub)
                    pair))
                msg))
            msg)))

(define (journal-record-offload! jrn chkpt-id to-offload)
        "Record archived messages to journal JRN."
        (safe-journal-append! jrn
                              `((feature-id . "context")
                                (checkpoint . ,chkpt-id)
                                (status . "archived")
                                (message-count . ,(length to-offload))
                                (messages-json . ,(scm->json-string (list->vector to-offload))))))

(define*
  (strategy-prune-tool-results #:key
                               (keep-recent-turns 2)
                               (max-tool-chars 300)
                               (placeholder-generator #f))
  "Compaction strategy that prunes verbose tool outputs from turns older than
KEEP-RECENT-TURNS while preserving model reasoning and tool call status."
  (lambda (messages _target-tokens _estimator)
    (let*
        ((total-len (length messages))
         (threshold-idx (max 0 (- total-len (* keep-recent-turns 2)))))
      (let loop
        ((msgs messages) (idx 0) (acc '()))
        (if (null? msgs)
          (reverse acc)
          (let*
              ((msg (car msgs))
               (processed
                 (if (< idx threshold-idx)
                   (prune-single-tool-output msg max-tool-chars placeholder-generator)
                   msg)))
            (loop (cdr msgs)
                  (+ idx 1)
                  (cons processed acc))))))))

(define (latest-user-message msgs)
        "Return the newest message with role 'user' in MSGS, or #f when none
exists. MSGS is in chronological order."
        (let loop ((rest (reverse msgs)))
                  (cond
                    ((null? rest) #f)
                    ((string=? (message-role (car rest)) "user") (car rest))
                    (else (loop (cdr rest))))))

(define (first-user-message msgs)
        "Return the first message with role 'user' in MSGS (chronological
order), or #f when none exists. In an agent session this is typically
the original task assignment."
        (find (lambda (m) (string=? (message-role m) "user")) msgs))

(define (drop-leading-orphaned-tools msgs)
        "Drop any messages with role 'tool' from the beginning of MSGS that do not
have a preceding assistant message in MSGS."
        (let loop ((rest msgs))
                  (cond
                    ((null? rest) '())
                    ((string=? (message-role (car rest)) "tool")
                      (loop (cdr rest)))
                    (else rest))))

(define* (finish-sliding-window sys-msg acc pool #:optional (pin-first-user #f))
         "Attach SYS-MSG to the kept window ACC, guaranteeing the newest user
message from POOL survives even when it fell outside the token budget.
When PIN-FIRST-USER is #t, also reinsert the first user message of POOL —
the session's original task — so compaction can never evict the
assignment, only middle-of-history working turns."
         (let*
             ((clean-acc (drop-leading-orphaned-tools acc))
              (acc-user
                (if (any (lambda (m) (string=? (message-role m) "user")) clean-acc)
                  clean-acc
                  (let ((newest-user (latest-user-message pool)))
                    (if newest-user
                      (cons newest-user clean-acc)
                      clean-acc))))
              (first-user (and pin-first-user (first-user-message pool)))
              (first-user-kept?
                (and first-user (any (lambda (m) (eq? m first-user)) acc-user)))
              (acc-pinned
                (if (and first-user (not first-user-kept?))
                  (cons first-user acc-user)
                  acc-user)))
           (attach-system sys-msg acc-pinned)))

(define* (strategy-sliding-window #:key (keep-system-prompt #t) (pin-first-user #f))
         "Compaction strategy that keeps the newest turns fitting within target tokens,
optionally pinning the system prompt at position 0. The newest user message
always survives compaction even when it falls outside the token budget:
tool-heavy turns otherwise evict every user query and endpoints reject the
resulting transcript. With PIN-FIRST-USER #t the first user message (the
session's original task) is additionally reinserted when the window evicted
it, so the loop never loses sight of its assignment."
         (lambda (messages target-tokens estimator)
           (if (null? messages)
             '()
             (let*
                 ((partition (partition-system-prompt messages keep-system-prompt))
                  (sys-msg (car partition))
                  (pool (cdr partition))
                  (sys-tokens
                    (if sys-msg
                      (estimate-message-tokens sys-msg estimator)
                      0))
                  (avail-tokens (max 0 (- target-tokens sys-tokens))))
               (let loop
                 ((rest (reverse pool)) (acc '()) (cur-tokens 0))
                 (if (null? rest)
                   (finish-sliding-window sys-msg acc pool pin-first-user)
                   (let*
                       ((msg (car rest)) (cost (estimate-message-tokens msg estimator)))
                     (if
                         (and (> cur-tokens 0) (> (+ cur-tokens cost) avail-tokens))
                       (finish-sliding-window sys-msg acc pool pin-first-user)
                       (loop (cdr rest)
                             (cons msg acc)
                             (+ cur-tokens cost))))))))))

(define (safe-tool-boundary-split msgs idx)
        "Adjust split index IDX backward so MSGS is never split in the middle
of an (assistant tool_calls) + (tool ...) sequence."
        (let ((n (length msgs)))
          (let loop
            ((i (max 0 (min idx n))))
            (if
                (or (<= i 0) (>= i n) (not (string=? (message-role (list-ref msgs i)) "tool")))
              i
              (loop (- i 1))))))

(define*
  (strategy-summarize-older-turns summarize-fn #:key (keep-recent-turns 3))
  "Compaction strategy that summarizes older conversation turns using SUMMARIZE-FN.
SUMMARIZE-FN receives a list of older messages and returns a summary string.
Messages whose content starts with '[Context Summary of preceding turns]' are
excluded from the older-msgs passed to summarize-fn and dropped from the output.
Never splits inside an (assistant tool_calls) + (tool ...) group."
  (lambda (messages _target-tokens _estimator)
    (let*
        ((partition (partition-system-prompt messages #t))
         (sys-msg (car partition))
         (pool (cdr partition))
         (recent-count (* keep-recent-turns 2))
         (raw-split (max 0 (- (length pool) recent-count)))
         (split-point (safe-tool-boundary-split pool raw-split)))
      (if (<= split-point 0)
        messages
        (receive (older-msgs recent-msgs)
                 (split-at pool split-point)
                 (let*
                     ((summary-prefix "[Context Summary of preceding turns]")
                      (is-summary?
                        (lambda (msg)
                          (let
                              ((content (or (assoc-ref msg 'content) (assoc-ref msg "content") "")))
                            (and (string? content) (string-prefix? summary-prefix content)))))
                      (filtered-older
                        (->> older-msgs
                             (filter
                               (lambda (msg)
                                 (not (is-summary? msg))))))
                      (filtered-recent
                        (drop-leading-orphaned-tools
                          (->> recent-msgs
                               (filter
                                 (lambda (msg)
                                   (not (is-summary? msg)))))))
                      (summary-text (summarize-fn filtered-older))
                      (summary-msg
                        `((role . "system")
                          (content .
                                   ,(format #f "[Context Summary of preceding turns]:\n~a" summary-text)))))
                   (attach-system sys-msg (cons summary-msg filtered-recent))))))))

(define*
  (strategy-journal-offload jrn #:key (keep-recent-turns 2))
  "Compaction strategy that logs pruned conversation blocks to JRN and replaces
them with audit trail checkpoint pointers. Never splits inside an
(assistant tool_calls) + (tool ...) group."
  (lambda (messages _target-tokens _estimator)
    (let*
        ((total (length messages))
         (raw-threshold (max 0 (- total (* keep-recent-turns 2))))
         (threshold (safe-tool-boundary-split messages raw-threshold)))
      (if (<= threshold 0)
        messages
        (receive (to-offload kept)
                 (split-at messages threshold)
                 (let*
                     ((tv (gettimeofday))
                      (chkpt-id (format #f "context-archive-~a-~a" (car tv) (cdr tv)))
                      (clean-kept (drop-leading-orphaned-tools kept)))
                   (journal-record-offload! jrn chkpt-id to-offload)
                   (let
                       ((ref-msg
                          `((role . "system")
                            (content .
                                     ,(format #f
                                              "[Prior ~a turns archived to journal checkpoint '~a']"
                                              (length to-offload)
                                              chkpt-id)))))
                     (cons ref-msg clean-kept))))))))

(define (strategy-pipeline . strategies)
        "Combine multiple compaction strategies in sequence."
        (lambda (messages target-tokens estimator)
          (fold (lambda (strat msgs)
                  (if (<= (estimate-conversation-tokens msgs estimator) target-tokens)
                    msgs
                    (strat msgs target-tokens estimator)))
                messages
                strategies)))

(define*
  (strategy-cascading #:key
                      (summarize-fn #f)
                      (journal #f)
                      (keep-recent-turns 2)
                      (max-tool-chars 300)
                      (keep-system-prompt #t)
                      (pin-first-user #f)
                      (placeholder-generator #f))
  "Cascading compaction pipeline: pruning -> summarization -> journal-offload -> sliding-window.
Executes each configured strategy in order until the token ceiling is satisfied."
  (let
      ((stages
         (->> (list
                (strategy-prune-tool-results #:keep-recent-turns
                                             keep-recent-turns
                                             #:max-tool-chars
                                             max-tool-chars
                                             #:placeholder-generator
                                             placeholder-generator)
                (and summarize-fn
                     (strategy-summarize-older-turns summarize-fn
                                                     #:keep-recent-turns
                                                     keep-recent-turns))
                (and journal
                     (strategy-journal-offload journal #:keep-recent-turns keep-recent-turns))
                (strategy-sliding-window #:keep-system-prompt keep-system-prompt
                                         #:pin-first-user pin-first-user))
              (filter procedure?))))
    (apply strategy-pipeline stages)))

;;;
;;; Context Compactor Record
;;;
(define-record-type <context-compactor>
                    (%make-context-compactor max-tokens reserve-tokens estimator strategy pinned-roles watermark)
                    context-compactor?
                    (max-tokens context-compactor-max-tokens set-context-compactor-max-tokens!)
                    (reserve-tokens context-compactor-reserve-tokens set-context-compactor-reserve-tokens!)
                    (estimator context-compactor-estimator set-context-compactor-estimator!)
                    (strategy context-compactor-strategy set-context-compactor-strategy!)
                    (pinned-roles context-compactor-pinned-roles)
                    (watermark context-compactor-watermark))

(define*
  (make-context-compactor #:key
                          (max-tokens 8192)
                          (reserve-tokens 1024)
                          (estimator char-heuristic-estimator)
                          (strategy (strategy-cascading))
                          (pinned-roles '("system"))
                          (watermark 1.0))
  "Construct a new <context-compactor> instance."
  (%make-context-compactor max-tokens
                           reserve-tokens
                           estimator
                           strategy
                           pinned-roles
                           watermark))

;;;
;;; Compaction Application
;;;
(define (context-compactor-effective-ceiling compactor)
        "Calculate effective token ceiling (max-tokens minus reserve-tokens)."
        (max 1
             (- (context-compactor-max-tokens compactor)
                (context-compactor-reserve-tokens compactor))))

(define (context-compactor-effective-trigger compactor)
        "Calculate effective compaction trigger as ceiling * watermark, floored and at least 1."
        (max 1 (inexact->exact (floor (* (context-compactor-effective-ceiling compactor)
                                         (context-compactor-watermark compactor))))))

(define*
  (compaction-needed? compactor messages #:key (used-tokens #f))
  "Return #t if MESSAGES exceed the effective trigger of COMPACTOR.
USED-TOKENS, when non-#f, is a precomputed token estimate for MESSAGES and
skips the full-conversation token scan."
  (let
      ((trigger (context-compactor-effective-trigger compactor))
       (estimator (context-compactor-estimator compactor)))
    (> (or used-tokens (estimate-conversation-tokens messages estimator)) trigger)))

(define*
  (compact-messages compactor messages #:key (force #f) (used-tokens #f))
  "Apply the configured strategy to MESSAGES if token count exceeds ceiling or FORCE is #t.
USED-TOKENS, when non-#f, is a precomputed token estimate for MESSAGES."
  (if
      (or force (compaction-needed? compactor messages #:used-tokens used-tokens))
    (let
        ((ceiling (context-compactor-effective-ceiling compactor))
         (estimator (context-compactor-estimator compactor))
         (strategy (context-compactor-strategy compactor)))
      (strategy messages ceiling estimator))
    messages))