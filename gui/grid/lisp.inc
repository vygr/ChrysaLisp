;;;;;;;;;;;;;
; grid widget
;;;;;;;;;;;;;

(import "././view/lisp.inc")

(defclass Grid () (View)
	; (Grid) -> grid
	;a side of 0 is as many as hold all the children, one row if both are 0
	(def this :grid_width 0 :grid_height 0)

	(defmethod :draw ()
		; (. grid :draw) -> grid
		;with :filled a colour that is under what is in it, else nothing is
		(when (defq col (view-filled this))
			(bind '(w h) (. this :get_size))
			(.-> this (:ctx_set_color col) (:ctx_filled_box 0 0 w h)))
		this)

	(defmethod :solid ()
		; (. grid :solid) -> :t | :nil
		(and (defq col (view-filled this)) (view-solid? col)))

	(defmethod :constraint ()
		; (. grid :constraint) -> (width height)
		(raise :grid_width :grid_height
			(pw 0 ph 0 children (. this :children)))
		(if (= grid_width grid_height 0) (setq grid_height 1))
		(if (= grid_width 0)
			(setq grid_width (inc (/ (dec (length children)) grid_height))))
		(if (= grid_height 0)
			(setq grid_height (inc (/ (dec (length children)) grid_width))))
		(each (lambda (child)
				(bind '(w h) (. child :get_constraint))
				(setq pw (max w pw) ph (max h ph))) children)
		(list (* grid_width pw) (* grid_height ph)))

	(defmethod :layout ()
		; (. grid :layout) -> grid
		(bind '(w h) (. this :get_size))
		(raise :grid_width :grid_height
			(w (<< w +fp_shift) h (<< h +fp_shift) children (. this :children)))
		(if (= grid_width grid_height 0) (setq grid_height 1))
		(if (= grid_width 0)
			(setq grid_width (inc (/ (dec (length children)) grid_height))))
		(if (= grid_height 0)
			(setq grid_height (inc (/ (dec (length children)) grid_width))))
		(each (lambda (child)
				(defq row (/ (!) grid_width) col (% (!) grid_width)
					x (>> (/ (* col w) grid_width) +fp_shift)
					y (>> (/ (* row h) grid_height) +fp_shift)
					x1 (>> (/ (* (inc col) w) grid_width) +fp_shift)
					y1 (>> (/ (* (inc row) h) grid_height) +fp_shift))
				;on the outside if there is none past it, the last row may be short
				(when (. child :groups)
					(view-location child (+ (if (= col 0) +flag_location_left 0) (if (= row 0) +flag_location_top 0)
						(if (or (= (inc col) grid_width) (= (inc (!)) (length children))) +flag_location_right 0)
						(if (>= (+ (!) grid_width) (length children)) +flag_location_bottom 0))))
				(. child :set_bounds x y (- x1 x) (- y1 y))) children)
		(. this :mark_solid)))
