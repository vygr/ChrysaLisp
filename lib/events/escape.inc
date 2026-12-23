;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Esc as the button that runs and holds an app: its loop takes what each
; message is for by (view-event), and Esc pressed is that button pressed.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(import "gui/lisp.inc")
(import "lib/consts/scodes.inc")

;is Esc down
(defq *esc_down* :nil)

(defun view-event (msg event)
	; (view-event msg event) -> id
	;what a message is for, its target, or event, that of the button that
	;runs and holds the app, if it is Esc pressed: once a press, as a key
	;held down comes again and again, and not one typed in a text field of
	;the app's *window*
	(defq id (getf msg +ev_msg_target_id) type (getf msg +ev_msg_type))
	(when (and (find type (list +ev_type_key_down +ev_type_key_up)) (= (getf msg +ev_msg_key_scode) +sc_escape))
		(defq down (= type +ev_type_key_down))
		(and down (not *esc_down*) (not (. *window* :typing msg)) (setq id event))
		(setq *esc_down* down))
	id)

;module
(export-symbols '(view-event *esc_down*))
(env-pop)
