;docs/apps/drive.md: a portal from above, its block, wings and the land's cut along its face, and one cell the cut crosses
(defq s (dia-scene) dim 0xffc4cad0 cut_ink 0xffc0392b
	front_tint 0xfffff4d6 earth +dia_green concrete 0xffd5d8dc road_ink 0xff303438 tube_ink 0xff6c7a89
	front_ink 0xffe0a030 back_ink 0xff4f8a3c k 6.0 ox 260.0 oy 300.0)

;along the road x, into the tunnel to the right; across it y, up the page
(defun px (x) (+ ox (* k x)))
(defun py (y) (- oy (* k y)))
(defun rect (x0 y0 x1 y1) (cwb-d-rect (px x0) (py y0) (px x1) (py y1)))

;the plan: 40 m before the face, 28 m into the tunnel, 40 m each side
(defq x_lo -40.0 x_hi 28.0 y_lo -40.0 y_hi 40.0 hide 13.2 deep 12.0 wing_end 31.0 cut_x 1.0)
(dia-say s "a portal from above" 0 0 12 :t +dia_ink)
;the cutting in front, the tunnel's earth behind
(dia-shape-under s (rect x_lo y_lo cut_x y_hi) :fill front_tint :stroke 0)
(dia-shape-under s (rect cut_x y_lo x_hi y_hi) :fill earth :stroke 0)
;the grid of the finest land, 4 m
(defq gx x_lo)
(while (<= gx x_hi) (dia-shape s (cwb-d-line (px gx) (py y_lo) (px gx) (py y_hi)) :stroke dim :width 0.6) (setq gx (+ gx 4.0)))
(defq gy y_lo)
(while (<= gy y_hi) (dia-shape s (cwb-d-line (px x_lo) (py gy) (px x_hi) (py gy)) :stroke dim :width 0.6) (setq gy (+ gy 4.0)))
;the road, in the open and in the bore under the earth
(dia-shape s (rect x_lo -5.0 0.0 5.0) :fill road_ink :stroke 0)
(dia-shape s (cwb-d-dashes (list (px 0.0) (py 8.7) (px x_hi) (py 8.7)) 5.0 4.0) :stroke tube_ink :width 1.2)
(dia-shape s (cwb-d-dashes (list (px 0.0) (py -8.7) (px x_hi) (py -8.7)) 5.0 4.0) :stroke tube_ink :width 1.2)
(dia-shape s (cwb-d-dashes (list (px 0.0) (py 5.0) (px x_hi) (py 5.0)) 3.0 3.0) :stroke road_ink :width 1.0)
(dia-shape s (cwb-d-dashes (list (px 0.0) (py -5.0) (px x_hi) (py -5.0)) 3.0 3.0) :stroke road_ink :width 1.0)
;the block round the bore, and the wings in its face's plane
(dia-shape s (rect 0.0 (neg hide) deep hide) :fill concrete :stroke tube_ink :width 1.4)
(dia-shape s (rect 0.0 -8.7 deep 8.7) :fill 0xfffaf7f0 :stroke tube_ink :width 1.0)
(dia-shape s (rect -0.4 hide 0.4 wing_end) :fill concrete :stroke tube_ink :width 1.2)
(dia-shape s (rect -0.4 (neg hide) 0.4 (neg wing_end)) :fill concrete :stroke tube_ink :width 1.2)
;the cut, along the face just behind it, out to the wings' ends
(dia-shape s (cwb-d-line (px cut_x) (py (neg wing_end)) (px cut_x) (py wing_end)) :stroke cut_ink :width 2.0)
(dia-shape s (cwb-d-dashes (list (px cut_x) (py (neg wing_end)) (px cut_x) (py y_lo)) 4.0 4.0) :stroke cut_ink :width 1.0)
(dia-shape s (cwb-d-dashes (list (px cut_x) (py wing_end) (px cut_x) (py y_hi)) 4.0 4.0) :stroke cut_ink :width 1.0)
;what each is
(dia-say s "the cutting in front" (px -38.0) (py 36.0) 11 :nil +dia_ink)
(dia-say s "the tunnel's earth behind" (px 4.0) (py 36.0) 11 :nil back_ink)
(dia-say s "the road" (px -38.0) (py -1.8) 11 :nil 0xffffffff)
(dia-say s "the block" (px 1.5) (py 10.5) 11 :nil +dia_ink)
(dia-say s "the bore" (px 2.5) (py -1.0) 11 :nil tube_ink)
(dia-say s "a wing, in the face's plane," (px -38.0) (py 24.0) 11 :nil +dia_ink)
(dia-say s "its top straight down to where" (px -38.0) (py 21.6) 11 :nil +dia_ink)
(dia-say s "the hill meets the cutting" (px -38.0) (py 19.2) 11 :nil +dia_ink)
(dia-say s "the cut, 5 cm behind the face," (px 3.0) (py 27.0) 11 :nil cut_ink)
(dia-say s "drawn wider: front and back" (px 3.0) (py 24.6) 11 :nil cut_ink)
(dia-say s "the mouth: open" (px -15.0) (py 9.0) 11 :nil +dia_ink)
(dia-say s "past the wings: no step," (px 3.0) (py -33.0) 11 :nil cut_ink)
(dia-say s "the land on the side's line" (px 3.0) (py -35.4) 11 :nil cut_ink)

;one cell the cut crosses, close up
(defq cx 476.0 cy 80.0 c 230.0)
(dia-say s "one cell the cut crosses" (- cx 10.0) 0 12 :t +dia_ink)
(defq a (list cx cy) b (list (+ cx c) cy) d (list cx (+ cy c)) e (list (+ cx c) (+ cy c))
	f1 (list (+ cx (* c 0.30)) cy) f2 (list (+ cx (* c 0.55)) (+ cy c)))
(dia-shape s (cwb-d-points (list cx cy (first f1) (second f1) (first f2) (second f2) cx (+ cy c)) :t) :fill front_tint :stroke 0)
(dia-shape s (cwb-d-points (list (first f1) (second f1) (+ cx c) cy (+ cx c) (+ cy c) (first f2) (second f2)) :t) :fill earth :stroke 0)
(dia-shape s (cwb-d-rect cx cy (+ cx c) (+ cy c)) :stroke +dia_line :width 1.4)
(dia-shape s (cwb-d-line (first f1) (second f1) (first f2) (second f2)) :stroke cut_ink :width 2.0)
;the fans, each from a corner not on the cut
(dia-shape s (cwb-d-line cx cy (first f2) (second f2)) :stroke front_ink :width 1.0)
(dia-shape s (cwb-d-line (+ cx c) (+ cy c) (first f1) (second f1)) :stroke back_ink :width 1.0)
(each (lambda ((x y)) (dia-shape s (cwb-d-ellipse x y 5.0) :fill +dia_line :stroke 0)) (list a b d e))
(each (lambda ((x y)) (dia-shape s (cwb-d-ellipse (- x 6.0) y 5.0) :fill front_ink :stroke 0)
		(dia-shape s (cwb-d-ellipse (+ x 6.0) y 5.0) :fill back_ink :stroke 0)) (list f1 f2))
(dia-say s "front" (+ cx 8.0) (+ cy (* c 0.55)) 12 :t front_ink)
(dia-say s "back" (+ cx (* c 0.72)) (+ cy (* c 0.45)) 12 :t back_ink)
(dia-say s "a place of the grid" (- cx 10.0) (- cy 14.0) 11 :nil +dia_ink)
(dia-say s "where the cut crosses a side:" (- cx 10.0) (+ cy c 26.0) 11 :nil +dia_ink)
(dia-say s "a point in front, one behind" (- cx 10.0) (+ cy c 42.0) 11 :nil +dia_ink)
(dia-say s "The face is square to the road and moved a few centimetres along it, (face-shift), so its cut" 0 (+ oy (* k 40.0) 30.0) 12 :nil +dia_ink)
(dia-say s "keeps clear of the grid's places. In front of the cut the land is the cutting's, behind it the" 0 (+ oy (* k 40.0) 48.0) 12 :nil +dia_ink)
(dia-say s "tunnel's earth, held to the block's top and the wings' tops and cut back from them. Past the" 0 (+ oy (* k 40.0) 66.0) 12 :nil +dia_ink)
(dia-say s "wings' ends nothing stands, the carve runs the land on from the cutting to the bank, and the" 0 (+ oy (* k 40.0) 84.0) 12 :nil +dia_ink)
(dia-say s "cut makes no step there. Where the cut crosses a cell's side it has a point in front and one" 0 (+ oy (* k 40.0) 102.0) 12 :nil +dia_ink)
(dia-say s "behind, each its side's height along the cut, between that side's places next to the cut;" 0 (+ oy (* k 40.0) 120.0) 12 :nil +dia_ink)
(dia-say s "behind, the top of what stands there. A wall of the land joins the two along the cut, hidden by" 0 (+ oy (* k 40.0) 138.0) 12 :nil +dia_ink)
(dia-say s "the block and wings, open across the mouth. A place of the grid within 1 cm of the cut is on it," 0 (+ oy (* k 40.0) 156.0) 12 :nil +dia_ink)
(dia-say s "its two points there, so no point is a hair from another. Plan to scale, the cut drawn wider." 0 (+ oy (* k 40.0) 174.0) 12 :nil +dia_ink)
(diagram "drive_portal" (dia-scene-doc s))
