;;; (geasa runtimes-editor plugin) — Generic external editor TUI handoff

(define-module (geasa runtimes-editor plugin)
               #:use-module (badb kernel registry)
               #:use-module (srfi srfi-13)
               #:use-module (ice-9 format)
               #:export (register-editor-tools!
                          editor-show-file!
                          parse-editor-command))

(define %editor-show-tool-schema
        '((name . "editor_show")
          (description . "Open a file in the user's configured EDITOR for inspection. The terminal is handed off and returns to badb when the editor exits. EDITOR is parsed as a simple quoted command line; no shell is invoked.")
          (parameters .
           ((type . "object")
            (properties .
             ((file . ((type . "string")
                       (description . "File path to open in the configured editor")))))
            (required . #("file"))))))

(define (parse-editor-command command)
        "Parse COMMAND into argv without shell expansion, or return #f.
Accepts whitespace-separated words, single or double quotes, and backslash
escaping outside single quotes. All characters are passed literally; shell
expansions, operators, globbing, and command substitutions are not evaluated.
An unterminated quote or trailing backslash makes the command invalid."
        (if (not (string? command))
          #f
          (let ((size (string-length command)))
            (let loop ((index 0)
                       (quote-char #f)
                       (escaped? #f)
                       (started? #f)
                       (word '())
                       (words '()))
                      (if (= index size)
                        (cond
                          ((or escaped? quote-char) #f)
                          ((or started? (pair? word))
                            (let ((result (reverse (cons (list->string (reverse word)) words))))
                              (and (pair? result)
                                   (not (string-null? (car result)))
                                   result)))
                          (else
                            (let ((result (reverse words)))
                              (and (pair? result)
                                   (not (string-null? (car result)))
                                   result))))
                        (else
                          (let ((ch (string-ref command index)))
                            (cond
                              (escaped?
                                (loop (+ index 1) quote-char #f #t (cons ch word) words))
                              ((and (not (eqv? quote-char #\')) (char=? ch #\\))
                                (loop (+ index 1) quote-char #t #t word words))
                              (quote-char
                                (if (char=? ch quote-char)
                                  (loop (+ index 1) #f #f #t word words)
                                  (loop (+ index 1) quote-char #f #t (cons ch word) words)))
                              ((or (char=? ch #\') (char=? ch #\"))
                                (loop (+ index 1) ch #f #t word words))
                              ((char-whitespace? ch)
                                (if started?
                                  (loop (+ index 1)
                                        #f
                                        #f
                                        #f
                                        '()
                                        (cons (list->string (reverse word)) words))
                                  (loop (+ index 1) #f #f #f word words)))
                              (else
                                (loop (+ index 1) #f #f #t (cons ch word) words))))))))))

(define* (editor-show-file! handoff file #:key (editor (getenv "EDITOR")))
         "Open FILE with EDITOR through the shared HANDOFF tool.
EDITOR defaults to the EDITOR environment variable and is parsed without
invoking a shell. A missing or malformed EDITOR returns an explanatory error."
         (let ((editor-argv (parse-editor-command editor)))
           (cond
             ((not (procedure? handoff))
               "The TUI handoff tool is unavailable.")
             ((or (not (string? file)) (string-null? (string-trim-both file)))
               "A non-empty file path is required.")
             ((or (not (string? editor)) (string-null? (string-trim-both editor)))
               "EDITOR is unset or empty. Set EDITOR to an executable command.")
             ((not editor-argv)
               "EDITOR could not be parsed. Use a simple command with optional quoted arguments; shell syntax is not evaluated.")
             (else
               (let* ((target (string-trim-both file))
                      (safe-target
                        (if (and (not (string-prefix? "/" target))
                                 (string-prefix? "-" target))
                          (string-append "./" target)
                          target))
                      (program (car editor-argv))
                      (arguments (append (cdr editor-argv) (list safe-target))))
                 (handoff `(("program" . ,program)
                            ("arguments" . ,(list->vector arguments)))))))))

(define (register-editor-tools! reg)
        "Register the generic editor inspection tool in REG.
The shared tui_handoff tool owns executable policy and terminal lifecycle."
        (registry-attach!
          reg
          "editor_show"
          (lambda (args)
            (let ((handoff (registry-lookup reg "tui_handoff")))
              (editor-show-file! handoff
                                 (or (assoc-ref args "file") ""))))
          #:metadata %editor-show-tool-schema))
