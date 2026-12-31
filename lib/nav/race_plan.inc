;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a race's plan: a circuit seen from above, as layers of paths, drawn on a
; canvas at any size, and its cars as dots on it
;
; A plan is data, so a game makes it of its circuit, and draws it, and sends
; it to any that watch its race, the Telemetry app, which draws it the same:
;
;	(:plan width height layers)
;
; or (:plan_turned ...), the same but drawn half round, its corner at the bottom
; right, for a game that is looked at from that end. All there is in it is as it
; was: it is the fit of it that is turned.
;
; width and height in metres, its corner at 0 0, and each layer, in the
; order drawn, one of:
;
;	(:fill argb path)	the path filled
;	(:stroke argb metres pixels least join cap path)	the path stroked
;		metres wide at the plan's scale, and pixels more, never less
;		than least pixels, each a fixed; join :round or :miter, cap
;		:round, :butt or :square
;
; Each path is fixeds, metres, x then y, (path).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(enums +race_plan 0
	(enum what w h layers))

(defq
	;a car's dot, how big and its rim, pixels
	+plan_dot 3.0 +plan_rim 1.0)

(defun plan-fit (plan width height margin)
	; (plan-fit plan width height margin) -> (scale x y)
	;a plan fitted into a canvas width by height, margin pixels round it,
	;its shape kept and in the middle: its scale, pixels a metre, below 0 for one
	;that is turned half round, and where its corner is, fixeds
	(defq pw (elem-get plan +race_plan_w) ph (elem-get plan +race_plan_h))
	(defq room_w (- (n2q width) (* 2.0 margin)) room_h (- (n2q height) (* 2.0 margin))
		scale (min (/ room_w (max 1.0 (n2q pw))) (/ room_h (max 1.0 (n2q ph))))
		wide (* scale (n2q pw)) high (* scale (n2q ph)) left (+ margin (/ (- room_w wide) 2.0)) top (+ margin (/ (- room_h high) 2.0)))
	(if (eql (elem-get plan +race_plan_what) :plan_turned) (list (neg scale) (+ left wide) (+ top high)) (list scale left top)))

(defun plan-point (fit x y)
	; (plan-point fit x y) -> (x y)
	;a place on the plan, metres, on the canvas, fixeds
	(bind '(scale ox oy) fit)
	(list (+ ox (* scale (n2q x))) (+ oy (* scale (n2q y)))))

(defun plan-place (fit x y)
	; (plan-place fit x y) -> (x y)
	;the place on the plan, metres, doubles, that is at one on the canvas,
	;(plan-point) the other way
	(bind '(scale ox oy) (map (const n2d) fit))
	(list (/ (- (n2d x) ox) scale) (/ (- (n2d y) oy) scale)))

(defun plan-join (name)
	; (plan-join name) -> num
	(if (eql name :miter) +join_miter +join_round))

(defun plan-cap (name)
	; (plan-cap name) -> num
	(cond ((eql name :butt) +cap_butt) ((eql name :square) +cap_square) (:t +cap_round)))

(defun plan-draw (canvas plan fit)
	; (plan-draw canvas plan fit)
	;each layer of a plan on a canvas as it is fitted, (plan-fit)
	(bind '(scale ox oy) fit)
	(each (lambda (layer)
			(defq line (last layer) out (path) i 0 n (length line))
			(while (< i n)
				(push out (+ ox (* scale (elem-get line i))) (+ oy (* scale (elem-get line (inc i)))))
				(setq i (+ i 2)))
			(. canvas :set_color (second layer))
			(cond
				((eql (first layer) :fill)
					(. canvas :fpoly 0.0 0.0 +winding_none_zero (list out)))
				(:t (bind '(& & metres pixels least join cap &ignore) layer)
					(defq end (plan-cap cap))
					(. canvas :fpoly 0.0 0.0 +winding_none_zero
						;a stroke is told how far it is to each side, half of how wide
						(list (path-stroke-polyline out (/ (max least (+ (* (abs scale) metres) pixels)) 2.0)
							(plan-join join) end end))))))
		(elem-get plan +race_plan_layers)))

(defun plan-dot (canvas fit x y argb rim &optional size)
	; (plan-dot canvas fit x y argb rim [size])
	;a car on a plan, metres, a dot of its colour ringed in rim, size
	;times as big
	(setd size 1.0)
	(bind '(px py) (plan-point fit x y))
	(.-> canvas (:set_color rim)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc px py 0.0 +fp_2pi (* size (+ +plan_dot +plan_rim)) (path))))
		(:set_color argb)
		(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc px py 0.0 +fp_2pi (* size +plan_dot) (path))))))
