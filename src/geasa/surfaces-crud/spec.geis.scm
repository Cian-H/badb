;;; test-surfaces-crud.scm — Contract tests for (geasa surfaces-crud plugin)

(define-module (test surfaces-crud-spec)
               #:use-module (srfi srfi-64)
               #:use-module (badb spec)
               #:use-module (geasa surfaces-overlay plugin)
               #:use-module (geasa surfaces-crud plugin))

(spec-begin "surfaces-crud")

(test-group "text-prompt-modal"
            (let ((pushed '())
                  (submitted #f))
              (tui-open-text-prompt-modal!
                (lambda (ov) (set! pushed (cons ov pushed)))
                (lambda () (set! pushed (cdr pushed)))
                "Enter Name"
                "ab"
                (lambda (val) (set! submitted val)))
              (test-assert "modal pushed" (and (pair? pushed) (modal-overlay? (car pushed))))
              (let ((ov (car pushed)))
                ((overlay-on-key ov) ov (char->integer #\c) '())
                ((overlay-on-key ov) ov 13 '())
                (test-equal "submitted trimmed value" "abc" submitted)
                (test-assert "modal popped after submit" (null? pushed)))))

(test-group "toggle-list-modal"
            (let ((pushed '())
                  (saved #f)
                  (reset? #f))
              (tui-open-toggle-list-modal!
                (lambda (ov) (set! pushed (cons ov pushed)))
                (lambda () (set! pushed (cdr pushed)))
                "Select Items"
                "Subtitle"
                '(((key . "a") (label . "Item A") (value . #t))
                  ((key . "b") (label . "Item B") (value . #f)))
                (lambda (chosen) (set! saved chosen))
                #:on-reset (lambda () (set! reset? #t)))
              (let ((ov (car pushed)))
                ((overlay-on-key ov) ov (char->integer #\j) '())
                ((overlay-on-key ov) ov (char->integer #\space) '())
                ((overlay-on-key ov) ov (char->integer #\s) '())
                (test-equal "both items saved after toggle" '("a" "b") saved)
                (test-assert "modal popped after save" (null? pushed)))))

(test-group "crud-actions-modal"
            (let ((pushed '())
                  (ran #f))
              (tui-open-crud-actions-modal!
                (lambda (ov) (set! pushed (cons ov pushed)))
                (lambda () (set! pushed (cdr pushed)))
                "Actions"
                `(((key . edit) (label . "Edit") (handler . ,(lambda () (set! ran 'edit))))
                  ((key . delete) (label . "Delete") (handler . ,(lambda () (set! ran 'delete))))))
              (let ((ov (car pushed)))
                ((overlay-on-key ov) ov (char->integer #\j) '())
                ((overlay-on-key ov) ov (char->integer #\space) '())
                (test-equal "second action handler invoked" 'delete ran))))

(spec-end)
(spec-exit)
