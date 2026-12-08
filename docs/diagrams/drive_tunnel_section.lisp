;docs/apps/drive.md: a tunnel's earth, a road over a tunnel at a stack crossing, and a plain bridge, in section
(defq s (dia-scene) earth +dia_green land_ink 0xff4f8a3c
	ceil_ink 0xff5b8fc7 hard_ink 0xffc0392b road_ink 0xff303438 concrete 0xffd5d8dc tube_ink 0xff6c7a89
	k 9.0 cut 1.2 fill 0.7 top 20.0 low -6.0 oy 205.0 base (+ 205.0 (* 9.0 7.0)))

(defun px (ox x) (+ ox (* k x)))
(defun py (h) (- oy (* k h)))


(defun section (ox x_lo x_hi f)
	(defq out (list) x x_lo)
	(while (<= x x_hi)
		(defq h (f x))
		(if (<= low h top) (push out (px ox x) (py h)))
		(setq x (+ x 0.25)))
	out)

(defun earth-under (pts ox x_lo x_hi)
	(dia-shape-under s (cwb-d-points (cat pts (list (px ox x_hi) base (px ox x_lo) base)) :t) :fill earth :stroke 0))

(defun road-band (ox x0 x1 h)
	(dia-shape s (cwb-d-rect (px ox x0) (- (py h) 3.0) (px ox x1) (+ (py h) 3.0)) :fill road_ink :stroke 0))

(defun tube (ox)
	;the tube across, its shell 1.5 m, walls 4.5 m, arch 2.5 m to its crown at 7 m
	(defq hw 7.2 sw 8.7)
	(dia-shape s (cwb-d "M" (px ox (neg sw)) (py 0.0) "L" (px ox (neg sw)) (py 4.5)
			"A" (* k sw) (* k 4.0) 0 0 1 (px ox sw) (py 4.5) "L" (px ox sw) (py 0.0)
			"L" (px ox hw) (py 0.0) "L" (px ox hw) (py 4.5)
			"A" (* k hw) (* k 2.5) 0 0 0 (px ox (neg hw)) (py 4.5) "L" (px ox (neg hw)) (py 0.0) "Z")
		:fill concrete :stroke tube_ink :width 1.2)
	(dia-shape s (cwb-d-rect (px ox (neg hw)) (py 4.5) (px ox hw) (py 0.0)) :fill 0xfffaf7f0 :stroke 0)
	(dia-shape s (cwb-d "M" (px ox (neg hw)) (py 4.5) "A" (* k hw) (* k 2.5) 0 0 1 (px ox hw) (py 4.5) "Z") :fill 0xfffaf7f0 :stroke 0))

;a tunnel on its own: its earth, a hard floor 9 m over the road, banked down where the noise is lower
(defq ox 340.0 lo -36.0 hi 36.0 reach 14.7
	ground_a (lambda (x) (if (< x 0.0) (+ 2.0 (* 0.8 (sin (/ x 4.0)))) (+ (min 15.0 (+ 2.0 (* 0.75 x))) (* 0.6 (sin (/ x 5.0))))))
	floor_a (lambda (x) (if (<= (abs x) reach) 9.0 (- 9.0 (* fill (- (abs x) reach)))))
	land_a (lambda (x) (max (floor_a x) (ground_a x))))
(dia-say s "a tunnel: its earth over it" 0 0 12 :t +dia_ink)
(defq pts (section ox lo hi land_a))
(earth-under pts ox lo hi)
(dia-shape s (cwb-d-dashes (section ox lo hi ground_a) 6.0 4.0) :stroke +dia_line :width 1.4)
(tube ox)
(road-band ox -5.0 5.0 0.0)
(dia-shape s (cwb-d-line (px ox (neg reach)) (py 9.0) (px ox reach) (py 9.0)) :stroke hard_ink :width 1.6)
(dia-shape s (cwb-d-points pts) :stroke land_ink :width 2.6)
(dia-say s "hard floor 9 m over the road:" (px ox -34.0) (py 15.5) 11 :nil hard_ink)
(dia-say s "crown 7, cover 1.5, 0.5 more" (px ox -34.0) (py 13.3) 11 :nil hard_ink)
(dia-say s "a bank, 0.7, where" (px ox -35.0) (py 6.0) 11 :nil land_ink)
(dia-say s "the noise is low" (px ox -35.0) (py 4.0) 11 :nil land_ink)
(dia-say s "the hill kept where" (px ox 18.0) (py 5.0) 11 :nil land_ink)
(dia-say s "it is higher: no ceiling" (px ox 18.0) (py 3.0) 11 :nil land_ink)

;a road over a tunnel, a stack crossing: the road over 10.5 m up, its deck sitting on the tube's roof
(defq top_2 (+ base 34.0) oy (+ base 34.0 175.0) base (+ base 34.0 238.0))
(defq ox2 ox lo2 -36.0 hi2 36.0
	ground_b (lambda (x) (+ 2.0 (* 0.8 (sin (/ x 6.0)))))
	land_b (lambda (x) 10.2))
(dia-say s "a stack crossing: the road over sits on the tube" 0 top_2 12 :t +dia_ink)
(defq pts2 (section ox2 lo2 hi2 land_b))
(earth-under pts2 ox2 lo2 hi2)
(dia-shape s (cwb-d-dashes (section ox2 lo2 hi2 ground_b) 6.0 4.0) :stroke +dia_line :width 1.4)
(tube ox2)
(road-band ox2 -5.0 5.0 0.0)
(dia-shape s (cwb-d-dashes (list (px ox2 -10.0) (py 8.5) (px ox2 10.0) (py 8.5) (px ox2 10.0) (py 10.5) (px ox2 -10.0) (py 10.5) (px ox2 -10.0) (py 8.5)) 4.0 3.0) :stroke tube_ink :width 1.2)
(dia-shape s (cwb-d-line (px ox2 -14.7) (py 9.0) (px ox2 14.7) (py 9.0)) :stroke hard_ink :width 1.2)
(road-band ox2 lo2 hi2 10.5)
(dia-shape s (cwb-d-points pts2) :stroke land_ink :width 2.0)
(dia-say s "the road over, 10.5 m up, its land 0.3 m under it" (px ox2 -35.0) (py 16.0) 11 :nil +dia_ink)
(dia-say s "its deck, 2 m, on the roof at 8.5 m, in the earth" (px ox2 -35.0) (py 13.8) 11 :nil +dia_ink)
(dia-say s "the tunnel's hard floor, under the road over's ceiling" (px ox2 -35.0) (py -3.5) 11 :nil hard_ink)

;a plain bridge: 7.5 m over the road under, a ceiling only under its span, 4 m of room under the girder
(defq top_3 (+ base 34.0) oy (+ base 34.0 175.0) base (+ base 34.0 238.0))
(defq ox3 ox lo3 -36.0 hi3 36.0 span 22.0 room_ceil 1.5
	ground_c (lambda (x) (+ 5.0 (* 0.6 (sin (/ x 5.0)))))
	ceil_under (lambda (x) (if (<= (abs x) 14.0) 0.0 (* cut (- (abs x) 14.0))))
	ceil_span (lambda (x) (if (<= (abs x) span) room_ceil (+ room_ceil (* cut (- (abs x) span)))))
	floor_end (lambda (x) (if (>= (abs x) 30.0) 7.2 (- 7.2 (* fill (- 30.0 (abs x))))))
	land_c (lambda (x) (min (ceil_under x) (ceil_span x) (max (floor_end x) (ground_c x)))))
(dia-say s "a plain bridge: a ceiling only, under its span" 0 top_3 12 :t +dia_ink)
(defq pts3 (section ox3 lo3 hi3 land_c))
(earth-under pts3 ox3 lo3 hi3)
(dia-shape s (cwb-d-rect (px ox3 (neg span)) (py 7.5) (px ox3 span) (py 5.5)) :fill concrete :stroke tube_ink :width 1.2)
(road-band ox3 lo3 hi3 7.5)
(road-band ox3 -5.0 5.0 0.0)
(dia-shape s (cwb-d-line (px ox3 (neg span)) (py room_ceil) (px ox3 span) (py room_ceil)) :stroke ceil_ink :width 1.2)
(dia-shape s (cwb-d-dashes (section ox3 lo3 hi3 ground_c) 6.0 4.0) :stroke +dia_line :width 1.4)
(dia-shape s (cwb-d-points pts3) :stroke land_ink :width 2.6)
(dia-say s "the road over, 7.5 m up, its girder 2 m" (px ox3 -35.0) (py 16.0) 11 :nil +dia_ink)
(dia-say s "4 m of room under it, the land held down" (px ox3 -35.0) (py 13.8) 11 :nil ceil_ink)
(dia-say s "a valley, the road under's cutting" (px ox3 -16.0) (py -3.5) 11 :nil land_ink)

(dia-say s "Over a tunnel the carve gives a hard floor and no ceiling, so the tube is always under" 0 (+ base 26.0) 12 :nil +dia_ink)
(dia-say s "9 m of land: a natural hill where the noise is that high, else a bank of earth as long" 0 (+ base 44.0) 12 :nil +dia_ink)
(dia-say s "as the tunnel. A stack crossing's road over is 10.5 m up, its deck on the roof, its own" 0 (+ base 62.0) 12 :nil +dia_ink)
(dia-say s "ceiling and floor just under it: the earth is between the two. A plain bridge is 7.5 m" 0 (+ base 80.0) 12 :nil +dia_ink)
(dia-say s "up, its span a ceiling only, 4 m under its girder. Each to scale, the noise dashed." 0 (+ base 98.0) 12 :nil +dia_ink)
(diagram "drive_tunnel_section" (dia-scene-doc s))
