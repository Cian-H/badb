(define-module
  (geasa surfaces-tui-handoff plugin) #:use-module
  (badb kernel registry)
  #:use-module
  (geasa foundation-config plugin)
  #:use-module
  (geasa policies-tui-handoff plugin)
  #:use-module
  (ice-9 format)
  #:use-module
  (srfi srfi-1)
  #:export
  (tui-handoff! register-tui-handoff-tool!))

(define*
  (tui-handoff! argv #:key (policy '((mode . disabled) (paths))) (runner #f))
  "Authorize ARGV, launch the canonical argv with RUNNER, and report the result.
RUNNER accepts one argv list and returns (values ok? exit-code-or-error)."
  (if (not (procedure? runner))
    "TUI handoff is unavailable in this surface."
    (catch #t
      (lambda ()
        (call-with-values
          (lambda ()
            (tui-handoff-authorize-argv argv policy))
          (lambda (canonical-argv reason)
            (if (not canonical-argv)
              (format #f "TUI handoff denied: ~a" (or reason "policy denied launch"))
              (call-with-values
                (lambda ()
                  (runner canonical-argv))
                (lambda (ok? result)
                  (if ok?
                    (format #f "TUI handoff returned (exit status ~a)." result)
                    (format #f "TUI handoff failed: ~a" result))))))))
      (lambda (key . args)
        (format #f "TUI handoff error (~a): ~s" key args)))))

(define (%handoff-argv args)
        (let
            ((program (assoc-ref args "program"))
             (arguments (or (assoc-ref args "arguments") #())))
          (let
              ((tail
                 (cond
                   ((and (vector? arguments) (every string? (vector->list arguments)))
                     (vector->list arguments))
                   ((and (list? arguments) (every string? arguments)) arguments)
                   (else #f))))
            (and (string? program) (not (string-null? program)) tail (cons program tail)))))

(define*
  (register-tui-handoff-tool! reg #:key (config #f) (runner #f))
  "Register the generic policy-gated TUI handoff tool in REG."
  (let
      ((policy (tui-handoff-policy-config->options config)))
    (registry-attach! reg
                      "tui_handoff"
                      (lambda (args)
                        (let ((argv (%handoff-argv args)))
                          (if argv
                            (tui-handoff! argv #:policy policy #:runner runner)
                            "Invalid arguments: expected a program string and an array of string arguments.")))
                      #:metadata
                      '((name . "tui_handoff")
                        (description .
                         "Hand the terminal to an interactive TUI program, then return control to badb.")
                        (parameters .
                         ((type . "object")
                          (properties .
                           ((program .
                             ((type . "string") (description . "Executable name or path to launch.")))
                            (arguments .
                             ((type . "array") (items . ((type . "string")))
                              (description . "Arguments passed directly to the executable.")))))
                          (required . #("program"))))))))