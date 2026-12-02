;;; spec.geis.scm — Contract tests for (geasa agents-extract-chunks plugin)

(define-module (test agents-extract-chunks-spec)
               #:use-module (srfi srfi-1)
               #:use-module (srfi srfi-64)
               #:use-module (web response)
               #:use-module (json)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (geasa foundation-config plugin)
               #:use-module (geasa providers-model common)
               #:use-module (geasa providers-model mock)
               #:use-module (geasa agents-tool plugin)
               #:use-module (geasa agents-extract-chunks plugin))

(spec-begin "agents-extract-chunks")

(test-group "extract-chunks-deterministic-chunker"
            (let* ((lines (map (lambda (i) (format #f "line ~a: ~a" i (make-string 80 #\x)))
                               '(1 2 3 4 5 6 7 8 9 10)))
                   (doc (string-join lines "\n"))
                   (chunks (chunk-text doc #:max-chars 250)))
              (test-assert "produces multiple chunks" (> (length chunks) 2))
              (test-equal "first chunk starts at line 1" 1 (assoc-ref (car chunks) 'start-line))
              (test-equal "last chunk ends at line 10" 10 (assoc-ref (car (reverse chunks)) 'end-line))
              (test-assert "each chunk respects max-chars"
                           (every (lambda (c) (<= (string-length (assoc-ref c 'text)) 250)) chunks))))

(test-group "extract-chunks-persona-binding"
            (let* ((tool (make-extract-chunks-tool))
                   (resolved (agentic-tool-resolve-binding tool (make-badb-config))))
              (test-equal "default persona is persona-extractor"
                          "persona-extractor"
                          (assoc-ref resolved 'persona-id))
              (test-assert "persona-text resolved"
                           (string-contains (assoc-ref resolved 'persona-text) "single-step"))))

(test-group "extract-chunks-parallel-execution-and-filtering"
            (let* ((journal-dir (mkdtemp "/tmp/badb-extract-chunks-XXXXXX"))
                   (client (make-model-client #:endpoint "http://mock/v1"
                                              #:api-key "mock-key"
                                              #:model "mock-model"))
                   (call-count 0)
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (set! call-count (+ call-count 1))
                              (let* ((has-hit (and (string? body) (string-contains body "TARGET_TOKEN")))
                                     (reply (if has-hit "Found TARGET_TOKEN" "NONE"))
                                     (resp-body
                                       (scm->json-string
                                         `((choices . #(((message . ((role . "assistant")
                                                                     (content . ,reply))))))))))
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry))
                   (pad (make-string 180 #\a))
                   (doc (string-append "intro " pad "\n"
                                       "second " pad "\n"
                                       "TARGET_TOKEN here " pad "\n")))
              (parameterize ((current-http-post mock-poster))
                            (register-extract-chunks-tool! reg
                                                           #:client client
                                                           #:config (make-badb-config)
                                                           #:journal-dir journal-dir)
                            (let ((fn (registry-lookup reg "extract_chunks")))
                              (test-assert "extract_chunks registered" (procedure? fn))
                              (test-assert "missing source returns error"
                                           (string-contains (fn '((instruction . "find X"))) "Error:"))
                              (let ((res (fn `((instruction . "Find TARGET_TOKEN")
                                               (text . ,doc)
                                               (max_chunk_chars . 220)))))
                                (test-assert "dispatched multiple chunks in parallel" (> call-count 1))
                                (test-assert "result includes matched chunk"
                                             (string-contains res "Found TARGET_TOKEN"))
                                (test-assert "NONE chunks are filtered out"
                                             (not (string-contains res "NONE\n"))))))))

(spec-end)
(spec-exit)
