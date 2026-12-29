;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Minimap, a race's map over the corner of a game's picture: its plan, ./race_plan.inc,
; on a dark back that fades into the picture at its edge, drawn the once, and
; over that where all there is of the race is, drawn again as it moves.
;
; It is two canvases in front of the picture, in the top right, a part of its
; height each way, made again as the picture is another size.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "gui/lisp.inc")
(import "./race_plan.inc")

(defq ;how big, of the picture's height, and how far in from the corner
	+map_part 3 +map_in 10
	;the rim of a dot, and of the one that is looked at, and how much bigger it is
	+map_rim 0xff202020 +map_rim_mine 0xfff4f4f4 +map_mine 1.6)

;module
(env-push)

(defq ;the margin round the plan, pixels, and its back, as many faint layers as it
	;is feathered over at its edge, the colour of each
	+map_margin 10.0 +map_feather 10 +map_back 0x0c000000)
;module

(defun map-canvas (px)
	; (map-canvas px) -> canvas
	;a canvas to go over the picture, px each way, clear, its edges smooth
	(.-> (Canvas px px) (:fill 0) (:set_canvas_flags +canvas_flag_antialias) (:swap +swap_write)))

(defun map-back (canvas size)
	; (map-back canvas size)
	;a dark back, its edge feathered into the frame behind it, not cut:
	;+map_feather rounded squares, each a pixel inside the one before, and as
	;faint, so it darkens from none at its edge to all of it inside the margin
	(. canvas :set_color +map_back)
	(each! (lambda ()
			(defq in (n2q (n2d (!))) r (n2q (n2d (- (+ +map_feather 2) (!)))))
			(. canvas :fpoly 0.0 0.0 +winding_none_zero (list (path-gen-rect in in (- size in) (- size in) r r (path)))))
		'() 0 +map_feather))

(defclass Minimap () :nil
	; (Minimap) -> minimap
	;none on show till it has a place, (:place), and a plan, (:plan)
	(def this :under :nil :over :nil :px 0 :wide 0 :plan :nil :lo :nil :fit '(1.0 0.0 0.0))

	(defmethod :plan (plan lo)
		; (. minimap :plan plan lo) -> minimap
		;the plan it shows, and where in the world the corner of that is, x and z
		(def this :plan plan :lo lo)
		(. this :draw))

	(defmethod :draw ()
		; (. minimap :draw) -> minimap
		;the plan drawn, fitted to its size
		(raise :under :px :plan)
		(when (and under plan)
			(def this :fit (defq fit (plan-fit plan px px +map_margin)))
			(. under :fill 0)
			(map-back under (n2q (n2d px)))
			(plan-draw under plan fit)
			(. under :swap +swap_write))
		this)

	(defmethod :place (backdrop size)
		; (. minimap :place backdrop size) -> :t | :nil
		;on show in the top right of a picture of a size, (w h), in front of all
		;there is on its backdrop: a child added is put at the back. :t if it was
		;made again, a picture of another height
		(raise :under :over :px)
		(bind '(w h) size)
		(when (defq anew (/= px (/ h +map_part)))
			(when under (. under :sub) (. over :sub))
			(setq px (/ h +map_part) under (map-canvas px) over (map-canvas px)))
		(def this :under under :over over :px px :wide w)
		(each (lambda (view)
				(. backdrop :add_front view)
				(. view :change (- w px +map_in) +map_in px px))
			(list under over))
		(if anew (. this :draw))
		anew)

	(defmethod :hide ()
		; (. minimap :hide) -> minimap
		;off the picture, till (:place)
		(raise :under :over)
		(when under (. under :hide) (. over :hide))
		this)

	(defmethod :point (x z)
		; (. minimap :point x z) -> (x y)
		;a place of the world on it, fixeds
		(raise :lo :fit)
		(plan-point fit (- x (first lo)) (- z (second lo))))

	(defmethod :clear ()
		; (. minimap :clear) -> canvas
		;what is over the plan taken off, to be drawn again, and then (:show)
		(. (get :over this) :fill 0))

	(defmethod :dot (x z argb &optional rim size)
		; (. minimap :dot x z argb [rim size]) -> minimap
		;one that is at a place of the world, a dot of its colour, size times as big
		(raise :over :lo :fit)
		(plan-dot over fit (- x (first lo)) (- z (second lo)) argb (ifn rim +map_rim) (ifn size 1.0))
		this)

	(defmethod :show ()
		; (. minimap :show) -> minimap
		(. (get :over this) :swap +swap_write)
		this)

	(defmethod :mine? (id)
		; (. minimap :mine? id) -> :t | :nil
		;is a view of an id one of the map's
		(raise :under :over)
		(and under (or (= id (. under :get_id)) (= id (. over :get_id)))))

	(defmethod :on_picture (id rx ry)
		; (. minimap :on_picture id rx ry) -> :nil | (rx ry)
		;where on the picture a pointer is that is over a view of an id, if that is
		;the map's
		(raise :px :wide)
		(if (. this :mine? id) (list (+ rx (- wide px +map_in)) (+ ry +map_in))))

	(defmethod :world (rx ry)
		; (. minimap :world rx ry) -> :nil | (x z)
		;the place of the world, doubles, a pointer there on the picture is at, if
		;it is over the map
		(raise :under :plan :lo :fit :px :wide)
		(defq x (- rx (- wide px +map_in)) y (- ry +map_in))
		(when (and under plan (<= 0 x (dec px)) (<= 0 y (dec px)))
			(bind '(x y) (plan-place fit x y))
			(list (+ x (n2d (first lo))) (+ y (n2d (second lo))))))
)

;module
(export-symbols '(map-canvas map-back))
(export-classes '(Minimap))
(env-pop)
