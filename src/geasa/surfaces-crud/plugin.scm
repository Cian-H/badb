;;; (geasa surfaces-crud plugin) — Reusable TUI CRUD, Picker & Toggle Modals
;;;
;;; Provides generic modal surfaces for text input prompts, single-select
;;; pickers, multi-select boolean toggle lists, and declarative CRUD action
;;; menus over (geasa surfaces-overlay plugin) and (geasa surfaces-widgets plugin).

(define-module (geasa surfaces-crud plugin)
               #:use-module (geasa surfaces-overlay plugin)
               #:use-module (geasa surfaces-widgets plugin)
               #:use-module (geasa foundation-util plugin)
               #:use-module (ice-9 format)
               #:use-module (srfi srfi-1)
               #:export (tui-open-text-prompt-modal!
                          tui-open-picker-modal!
                          tui-open-toggle-list-modal!
                          tui-open-crud-actions-modal!))

(define
  (tui-open-text-prompt-modal! push-modal! pop-modal! title initial on-submit)
  "Open a modal text-input prompt with TITLE and INITIAL text via
PUSH-MODAL!; calls (ON-SUBMIT text) after POP-MODAL! on Enter."
  (let ((buf (list (or initial ""))))
    (push-modal!
      (make-modal-overlay #:title
                          title
                          #:state
                          buf
                          #:width
                          0.65
                          #:height
                          0.25
                          #:body-renderer
                          (lambda (_ov state _rect)
                            (vstack-widget
                              (list
                                (text-widget "Type value and press Enter (Esc to cancel):" #:dim? #t)
                                (text-widget (format #f "> ~a_" (car state)) #:bold? #t))))
                          #:key-bindings
                          `((enter .
                                   ,(lambda (_ov state _ctx)
                                      (let ((val (string-trim-both (car state))))
                                        (pop-modal!)
                                        (when (and (not (string-null? val)) (procedure? on-submit)) (on-submit val))
                                        'handled)))
                            (backspace .
                                       ,(lambda (_ov state _ctx)
                                          (let ((s (car state)))
                                            (when (> (string-length s) 0)
                                              (set-car! state (substring s 0 (- (string-length s) 1)))))
                                          'handled)))
                          #:on-unhandled-key
                          (lambda (_ov _state ch _ctx)
                            (cond
                              ((or (eqv? ch 10) (eqv? ch 13))
                                (let ((val (string-trim-both (car buf))))
                                  (pop-modal!)
                                  (when (and (not (string-null? val)) (procedure? on-submit)) (on-submit val))
                                  'handled))
                              ((or (eqv? ch 8) (eqv? ch 127))
                                (let ((s (car buf)))
                                  (when (> (string-length s) 0)
                                    (set-car! buf (substring s 0 (- (string-length s) 1)))))
                                'handled)
                              ((and (integer? ch) (>= ch 32) (<= ch 126))
                                (set-car! buf (string-append (car buf) (string (integer->char ch))))
                                'handled)
                              (else 'handled)))
                          #:footer-hints
                          '(("Enter" . "Confirm") ("Esc" . "Cancel"))))))

(define* (tui-open-picker-modal! push-modal! pop-modal! title items on-select
                                 #:optional (on-cancel #f))
         "Open a single-select modal picker with TITLE and ITEMS ((key label value) ...).
Calls (ON-SELECT item) on Enter/Space, or (ON-CANCEL) on q."
         (let ((slist (make-selectable-list items #:max-visible 14)))
           (push-modal!
             (make-modal-overlay
               #:title title
               #:state (list slist)
               #:width 0.70
               #:height 0.70
               #:body-renderer
               (lambda (_ov state _rect)
                 (selectable-list-widget
                   (car state)
                   #:item-renderer
                   (lambda (it selected?)
                     (let ((lbl (or (assq-ref it 'label) (assq-ref it 'key) ""))
                           (val (or (assq-ref it 'value) "")))
                       (text-widget (if (string-null? (ensure-string val))
                                      (ensure-string lbl)
                                      (format #f "~a: ~a" lbl val))
                                    #:reverse? selected?
                                    #:bold? selected?)))))
               #:key-bindings
               `((#\j . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) 1)) 'handled))
                 (#\k . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) -1)) 'handled))
                 (down . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) 1)) 'handled))
                 (up . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) -1)) 'handled))
                 (enter . ,(lambda (_ov state _ctx)
                             (let ((sel (list-selected-item (car state))))
                               (pop-modal!)
                               (when (and sel (procedure? on-select))
                                 (on-select sel)))
                             'handled))
                 (#\space . ,(lambda (_ov state _ctx)
                               (let ((sel (list-selected-item (car state))))
                                 (pop-modal!)
                                 (when (and sel (procedure? on-select))
                                   (on-select sel)))
                               'handled))
                 (#\q . ,(lambda (_ov _state _ctx)
                           (pop-modal!)
                           (when (procedure? on-cancel) (on-cancel))
                           'handled)))
               #:footer-hints '(("j/k" . "Navigate")
                                ("Enter/Space" . "Select")
                                ("q/Esc" . "Back"))))))

(define* (tui-open-toggle-list-modal! push-modal! pop-modal! title subtitle items on-save
                                      #:key (on-reset #f) (on-cancel #f))
         "Open a multi-select boolean toggle modal with TITLE, SUBTITLE, and ITEMS
((key label value) ...).  Calls (ON-SAVE selected-keys) on Enter/s,
optional (ON-RESET) on r, and optional (ON-CANCEL) on q."
         (let ((slist (make-selectable-list items #:max-visible 14)))
           (define (toggle-current! state)
                   (let* ((sl (car state))
                          (sel (list-selected-item sl)))
                     (when sel
                       (let* ((k (assq-ref sel 'key))
                              (nv (not (assq-ref sel 'value)))
                              (upd (map (lambda (it)
                                          (if (equal? (assq-ref it 'key) k)
                                            (acons 'value nv (alist-delete 'value it))
                                            it))
                                        (selectable-list-items sl))))
                         (set-car! state (make-selectable-list
                                           upd
                                           #:selected-index (selectable-list-selected-index sl)
                                           #:max-visible 14))))))
           (define (commit-save! state)
                   (let ((chosen (filter-map
                                   (lambda (it) (and (assq-ref it 'value) (assq-ref it 'key)))
                                   (selectable-list-items (car state)))))
                     (pop-modal!)
                     (when (procedure? on-save) (on-save chosen))))
           (push-modal!
             (make-modal-overlay
               #:title title
               #:state (list slist)
               #:width 0.70
               #:height 0.75
               #:body-renderer
               (lambda (_ov state _rect)
                 (vstack-widget
                   (list
                     (text-widget (or subtitle "") #:dim? #t)
                     (selectable-list-widget
                       (car state)
                       #:item-renderer
                       (lambda (it selected?)
                         (hstack-widget
                           (list
                             (toggle-widget (and (assq-ref it 'value) #t))
                             (text-widget (format #f " ~a" (assq-ref it 'label))
                                          #:reverse? selected?
                                          #:bold? selected?))))))))
               #:key-bindings
               `((#\j . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) 1)) 'handled))
                 (#\k . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) -1)) 'handled))
                 (down . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) 1)) 'handled))
                 (up . ,(lambda (_ov state _ctx) (set-car! state (list-move (car state) -1)) 'handled))
                 (#\space . ,(lambda (_ov state _ctx) (toggle-current! state) 'handled))
                 (#\r . ,(lambda (_ov _state _ctx)
                           (when (procedure? on-reset)
                             (pop-modal!)
                             (on-reset))
                           'handled))
                 (#\s . ,(lambda (_ov state _ctx) (commit-save! state) 'handled))
                 (enter . ,(lambda (_ov state _ctx) (commit-save! state) 'handled))
                 (#\q . ,(lambda (_ov _state _ctx)
                           (pop-modal!)
                           (when (procedure? on-cancel) (on-cancel))
                           'handled)))
               #:footer-hints (if (procedure? on-reset)
                                '(("j/k" . "Navigate") ("Space" . "Toggle")
                                  ("r" . "Reset") ("Enter/s" . "Save") ("q/Esc" . "Back"))
                                '(("j/k" . "Navigate") ("Space" . "Toggle")
                                  ("Enter/s" . "Save") ("q/Esc" . "Back")))))))

(define* (tui-open-crud-actions-modal! push-modal! pop-modal! title action-specs
                                       #:optional (on-cancel #f))
         "Open a declarative CRUD action menu from ACTION-SPECS, where each spec is
((key . sym) (label . str) (handler . proc))."
         (let ((items (map (lambda (spec)
                             `((key . ,(assq-ref spec 'key))
                               (label . ,(assq-ref spec 'label))
                               (value . ,(or (assq-ref spec 'value) ""))))
                           action-specs)))
           (tui-open-picker-modal!
             push-modal!
             pop-modal!
             title
             items
             (lambda (sel)
               (let* ((k (assq-ref sel 'key))
                      (spec (find (lambda (s) (eq? (assq-ref s 'key) k)) action-specs))
                      (handler (and spec (assq-ref spec 'handler))))
                 (when (procedure? handler) (handler))))
             on-cancel)))
