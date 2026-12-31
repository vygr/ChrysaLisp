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
		;in a group, a chart's, it is clear of what is beside that by the
		;theme's gap, as buttons are
		(defq round (> (ifn (get :border_radius this) 0) 0)
			x (if (and round (def? :location this)) (ifn (get :border_gap this) 0) 0) w (- w x x)
			;of a maximum of 0, or none said yet, none is done
			col (get :paper this) maximum (ifn (get :maximum this) 0)
			done (if (= maximum 0) 0 (/ (* (get :value this) (- w 4)) maximum)))
		;a trough as a slider has, and what is done the color, a pixel clear
		;of the edge
		(.-> this (:ctx_trough col x 0 w h)
			(:ctx_set_color col))
		(if round
			(and (> done 0) (. this :ctx_skin :flat 0 h col (+ x 2) 2 (max done (- h 4)) (- h 4)))
			(. this :ctx_filled_box 2 2 done (- h 4)))
		this)

	(defmethod :solid ()
		; (. progress :solid) -> :t | :nil
		;a round trough is a shade over what it is on
		(and (<= (ifn (get :border_radius this) 0) 0) (.super this :solid)))

	(defmethod :constraint ()
		; (. progress :constraint) -> (width height)
		(list (ifn (def? :min_width this) 256) (ifn (def? :min_height this) 10))))
