;;; spec.geis.scm — Contract tests for (geasa agents-verified-lookup plugin)

(define-module (test agents-verified-lookup-spec)
               #:use-module (srfi srfi-64)
               #:use-module (web response)
               #:use-module (json)
               #:use-module (badb spec)
               #:use-module (badb kernel registry)
               #:use-module (geasa foundation-config plugin)
               #:use-module (geasa providers-model common)
               #:use-module (geasa providers-model mock)
               #:use-module (geasa agents-tool plugin)
               #:use-module (geasa agents-verified-lookup plugin))

(spec-begin "agents-verified-lookup")

(test-group "verified-lookup-verbatim-checker"
            (let* ((tmp (mkdtemp "/tmp/badb-vlookup-XXXXXX"))
                   (sample (string-append tmp "/sample.scm")))
              (call-with-output-file sample
                                     (lambda (p)
                                       (display ";; line 1\n(define (answer) 42)\n;; line 3\n" p)))
              (let ((ok (verify-citation "sample.scm" "(define (answer) 42)" #:workspace tmp))
                    (bad (verify-citation "sample.scm" "(define (answer) 99)" #:workspace tmp))
                    (missing (verify-citation "nope.scm" "anything" #:workspace tmp)))
                (test-assert "exact quote is verified" (assoc-ref ok 'verified?))
                (test-equal "verified line number is 2" 2 (assoc-ref ok 'line))
                (test-assert "altered quote is unverified" (not (assoc-ref bad 'verified?)))
                (test-assert "missing file is unverified" (not (assoc-ref missing 'verified?))))
              (let ((checked (verify-citations-in-response
                               "The answer is 42.\nCITE: sample.scm | (define (answer) 42)\nCITE: sample.scm | hallucinated line"
                               #:workspace tmp)))
                (test-assert "summary reports 1/2 verified"
                             (string-contains checked "1/2 citation(s) verified verbatim"))
                (test-assert "marks verified citation with line"
                             (string-contains checked "[VERIFIED sample.scm:2]"))
                (test-assert "marks unverified citation"
                             (string-contains checked "[UNVERIFIED sample.scm]")))
              (let ((no-cite (verify-citations-in-response "Just an assertion." #:workspace tmp)))
                (test-assert "warns when no CITE lines provided"
                             (string-contains no-cite "unverified")))))

(test-group "verified-lookup-persona-and-execution"
            (let* ((tmp (mkdtemp "/tmp/badb-vlookup-exec-XXXXXX"))
                   (doc (string-append tmp "/facts.txt"))
                   (journal-dir (mkdtemp "/tmp/badb-vlookup-j-XXXXXX"))
                   (client (make-model-client #:endpoint "http://mock/v1"
                                              #:api-key "mock-key"
                                              #:model "mock-model"))
                   (mock-poster
                     (lambda* (uri #:key body headers streaming?)
                              (let ((resp-body
                                      (scm->json-string
                                        '((choices . #(((message . ((role . "assistant")
                                                                    (content . "Port is 8080.\nCITE: facts.txt | server_port = 8080"))))))))))
                                (values (build-response #:code 200) resp-body))))
                   (reg (make-registry)))
              (call-with-output-file doc
                                     (lambda (p)
                                       (display "host = localhost\nserver_port = 8080\n" p)))
              (parameterize ((current-http-post mock-poster))
                            (register-verified-lookup-tool! reg
                                                            #:client client
                                                            #:config (make-badb-config)
                                                            #:journal-dir journal-dir
                                                            #:workspace tmp)
                            (let ((fn (registry-lookup reg "verified_lookup")))
                              (test-assert "verified_lookup registered" (procedure? fn))
                              (test-assert "empty query returns error"
                                           (string-contains (fn '((query . ""))) "Error:"))
                              (let ((res (fn '((query . "What port?") (paths . #("facts.txt"))))))
                                (test-assert "returns verified 1/1 summary"
                                             (string-contains res "1/1 citation(s) verified verbatim"))
                                (test-assert "cites exact line 2"
                                             (string-contains res "[VERIFIED facts.txt:2]")))))))

(spec-end)
(spec-exit)
