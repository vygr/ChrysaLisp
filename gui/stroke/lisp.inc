;;;;;;;;;;;;;;;;;;;;;;;
; stroke capture widget
;;;;;;;;;;;;;;;;;;;;;;;

(import "././view/lisp.inc")

;the state of a stroke: held as it is drawn, done once it is let go of,
;and one of the right button is that below 0
(enums +stroke_state 1
	(enum held done))

(env-push)

(defun snap (v s)
	;the nearest of a grid of s, the one below it for what is under 0 too
	(cond
		((= s 0) v)
		(:t (defq at (+ v (/ s 2)) over (% at s))
			(- at over (if (< over 0) s 0)))))

;multiple potential strokes, each having a state !
;we could be multi touch here !

(defclass Stroke () (View)
	; (Stroke) -> stroke
	(def (. this :set_flags +view_flag_solid +view_flag_solid)
		:strokes (list) :states (list) :paper 0 :snap_x 0 :snap_y 0)

	(defgetmethod :strokes)
	(defgetmethod :states)

	(defmethod :clear ()
		; (. stroke :clear) -> stroke
		;clear out finished strokes
		(raise :strokes :states)
		(defq out_strokes (list) out_states (list))
		(each (# (when (= (abs %1) +stroke_state_held)
					(push out_strokes %0)
					(push out_states %1))) strokes states)
		(lower (:strokes out_strokes :states out_states))
		this)

	(defmethod :set_snap (snap_x snap_y)
		; (. stroke :set_snap x y) -> stroke
		(lower :snap_x :snap_y)
		this)

	(defmethod :mouse_down (event)
		; (. stroke :mouse_down event) -> stroke
		(raise :strokes :states :snap_x :snap_y)
		(push strokes (nums
				(snap (getf event +ev_msg_mouse_rx) snap_x)
				(snap (getf event +ev_msg_mouse_ry) snap_y)))
		(push states (if (bits? (getf event +ev_msg_mouse_buttons) +button_right)
				(const (neg +stroke_state_held)) +stroke_state_held))
		(lower :strokes :states)
		(. this :emit))

	(defmethod :mouse_up (event)
		; (. stroke :mouse_up event) -> stroke
		(raise :strokes :states :snap_x :snap_y)
		(push (last strokes) (nums
				(snap (getf event +ev_msg_mouse_rx) snap_x)
				(snap (getf event +ev_msg_mouse_ry) snap_y)))
		(elem-set states -2 (* (last states) +stroke_state_done))
		(. this :emit))

	(defmethod :mouse_move (event)
		; (. stroke :mouse_move event) -> stroke
		(raise :strokes :snap_x :snap_y)
		(defq p (nums
				(snap (getf event +ev_msg_mouse_rx) snap_x)
				(snap (getf event +ev_msg_mouse_ry) snap_y)))
		(when (nql p (slice (last strokes) -3 -1))
			(push (last strokes) p)
			(. this :emit))
		this))

(export-classes '(Stroke))
(env-pop)
