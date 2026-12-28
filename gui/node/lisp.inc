;;;;;;;;;;;;;
; node widget
;;;;;;;;;;;;;

(import "././text/lisp.inc")

(defclass Node () (Text)
	; (Node) -> node
	(undef this :paper)

	(defmethod :mouse_down (event)
		; (. node :mouse_down event) -> node
		(raise :state)
		(setq state (logior +text_state_pressed state))
		(lower :state)
		(.-> this :layout :dirty_all))

	(defmethod :mouse_up (event)
		; (. node :mouse_up event) -> node
		(raise :state)
		(when (/= (logand state +text_state_pressed) 0)
			(setq state (logand (lognot +text_state_pressed) state))
			(lower :state)
			(.-> this :layout :dirty_all :emit))
		this)

	(defmethod :mouse_move (event)
		; (. node :mouse_move event) -> node
		(raise :state)
		(defq s (if (. this :mouse_inside event) +text_state_pressed 0))
		(when (/= s (logand +text_state_pressed state))
			(lower (:state (logior s (logand (lognot +text_state_pressed) state))))
			(.-> this :layout :dirty_all))
		this))
