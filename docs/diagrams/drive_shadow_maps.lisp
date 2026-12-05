;docs/apps/drive.md: the sun's shadow map and the cars' shadow map seen from above, each to its own scale, both ahead of the eye
(defq s (dia-scene) blue 0xffd7e6f7 green 0xffdff0d8 gold 0xffffe8a8 grey 0xfff2f4f6
	line 0xff3c4650 dim 0xff9aa4ae ink 0xff202428 deep 0xff5b8fc7 amber 0xffe0a030
	;the view's half width a metre ahead, +spread_y 0.42 of a 4 by 3 window
	spread 0.56)

(defun shape-put (d fill stroke &optional width)
	(push (second s) (cwb-shape d :fill fill :stroke stroke :width (ifn width 1.0))))

(defun view-wedge (ex ey reach)
	;the view from above, to reach points ahead
	(defq w (* spread reach))
	(push (second s) (cwb-shape (cwb-d-line ex ey (- ex w) (- ey reach)) :stroke amber :width 1.4))
	(push (second s) (cwb-shape (cwb-d-line ex ey (+ ex w) (- ey reach)) :stroke amber :width 1.4)))

(defun eye-at (ex ey)
	(shape-put (cwb-d-ellipse ex ey 4.0) ink ink)
	(dia-say s "eye" (- ex 34.0) (+ ey 14.0) 10 :nil ink))

;the sun's map, a point 2 m: 610 m across, from 12 m behind the eye to
;598 m ahead
(defq ex 170.0 ey 360.0 k 0.5)
(dia-say s "The sun's shadow map, 1 point to 2 m" 0 18 12 :t ink)
(shape-put (cwb-d-rect (- ex (* k 305.0)) (- ey (* k 598.0)) (+ ex (* k 305.0)) (+ ey (* k 12.0))) blue deep 1.4)
(view-wedge ex ey 310.0)
;the cars' map at this scale, a small square at the eye, the eye over it
(shape-put (cwb-d-rect (- ex 10.0) (- ey 19.0) (+ ex 10.0) (+ ey 1.0)) gold line 1.0)
(eye-at ex ey)
(dia-say s "the cars' map" (+ ex 14.0) (- ey 6.0) 10 :nil ink)
(dia-say s "the view" (+ ex 84.0) (- ey 120.0) 10 :nil amber)
(dia-say s "610 m across in 4096 texels, about 15 cm a texel." 0 (+ ey 40.0) 11 :nil ink)
(dia-say s "Its middle is 293 m ahead of the eye (+sun_ahead 0.48)," 0 (+ ey 56.0) 11)
(dia-say s "so it reaches from 12 m behind the eye to 598 m ahead." 0 (+ ey 72.0) 11)
(dia-say s "It is redrawn when its middle has moved 90 m, the view" 0 (+ ey 96.0) 11)
(dia-say s "has turned 30 degrees, the sun has moved, or 3 s pass." 0 (+ ey 112.0) 11)

;the cars' map, a point 12.5 cm: 40 m across, from 2 m behind the eye to
;38 m ahead
(defq rx 560.0 k 8.0)
(dia-say s "The cars' shadow map, 1 point to 12.5 cm" 400 18 12 :t ink)
(shape-put (cwb-d-rect (- rx (* k 20.0)) (- ey (* k 38.0)) (+ rx (* k 20.0)) (+ ey (* k 2.0))) gold amber 1.4)
(view-wedge rx ey 320.0)
(dia-say s "the view" (+ rx 92.0) (- ey 140.0) 10 :nil amber)
;the cars in it, ours just ahead of the eye, each 5 m by 2 m
(each (lambda ((x z c))
		(shape-put (cwb-d-rect (+ rx (* k (- x 1.0))) (- ey (* k (+ z 2.5))) (+ rx (* k (+ x 1.0))) (- ey (* k (- z 2.5)))) c line 1.0))
	(list (list 0.0 7.0 ink) (list -3.0 16.0 0xffc84040) (list 2.5 24.0 0xff4060c0) (list -1.0 32.0 0xff40a060)))
(eye-at rx ey)
(dia-say s "40 m across in 2048 texels, about 2 cm a texel." 400 (+ ey 40.0) 11 :nil ink)
(dia-say s "Its middle is 18 m ahead of the eye (+near_ahead 0.45)," 400 (+ ey 56.0) 11)
(dia-say s "so it reaches from 2 m behind the eye to 38 m ahead." 400 (+ ey 72.0) 11)
(dia-say s "It is redrawn every frame and holds only the cars;" 400 (+ ey 96.0) 11)
(dia-say s "hills and trees shade a car through the sun's map." 400 (+ ey 112.0) 11)

(dia-say s "Both maps lie ahead of the eye, so no texel is spent on what is out of view." 0 (+ ey 146.0) 12 :nil ink)
(dia-say s "Each map's grid is square to the sun (shown here with the sun across the view) and moves" 0 (+ ey 164.0) 12 :nil ink)
(dia-say s "a texel at a time, so still shade does not crawl." 0 (+ ey 182.0) 12 :nil ink)
(diagram "drive_shadow_maps" (dia-scene-doc s))
