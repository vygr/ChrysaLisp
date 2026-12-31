;;;;;;;;;;;;;;;;;
; progress widget
;;;;;;;;;;;;;;;;;

(import "././view/lisp.inc")

(defclass Progress () (View)
	; (Progress) -> progress
	;how much there is to do, :maximum, may be that of what it is in, a
	;chart's of all its bars, so it has none of its own till it is given one

	(defmethod :draw ()
		; (. progress :draw) -> progress

		(bind '(w h) (. this :get_size))
		;of a maximum of 0, or none said yet, none is done
		(defq col (get :paper this) maximum (ifn (get :maximum this) 0)
			gap (if (= maximum 0) 0 (/ (* (get :value this) (- w 4)) maximum)))
		;a trough as a slider has, and what is done the color, a pixel clear
		;of the edge
		(.-> this (:ctx_trough col 0 0 w h)
			(:ctx_set_color col) (:ctx_filled_box 2 2 gap (- h 4))))

	(defmethod :constraint ()
		; (. progress :constraint) -> (width height)
		(list (ifn (def? :min_width this) 256) (ifn (def? :min_height this) 10))))
