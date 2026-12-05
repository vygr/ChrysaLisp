;docs/apps/drive.md: the land across a road, its soft ceiling and floor over the noise, and two roads' land meeting
(defq s (dia-scene) ink 0xff202428 line 0xff3c4650 earth 0xffdff0d8 land_ink 0xff4f8a3c
	ceil_ink 0xff5b8fc7 floor_ink 0xffe0a030 road_ink 0xff303438 gravel_ink 0xffc8beb0
	k 5.0 cut 1.2 fill 0.7 berm 6.0 top 22.0 low -22.0 oy 150.0 base (+ 150.0 (* 5.0 24.0)))

(defun put-shape (d &rest kv) (push (second s) (apply (const cwb-shape) (cat (list d) kv))))
(defun under-shape (d &rest kv) (push (elem-get s 3) (apply (const cwb-shape) (cat (list d) kv))))

(defun dashed (pts on off)
	;a polyline of points (x y x y ...) as dashes, on and off long
	(defq out (list) pen :t left on ps (partition pts 2))
	(each! (lambda ((x0 y0) (x1 y1))
			(defq dx (- x1 x0) dy (- y1 y0) len (sqrt (+ (* dx dx) (* dy dy))) at 0.0)
			(while (< at len)
				(defq step (min left (- len at)) ax (+ x0 (* dx (/ at len))) ay (+ y0 (* dy (/ at len)))
					bx (+ x0 (* dx (/ (+ at step) len))) by (+ y0 (* dy (/ (+ at step) len))))
				(if pen (push out "M" ax ay "L" bx by))
				(setq at (+ at step) left (- left step))
				(when (<= left 0.0) (setq pen (not pen) left (if pen on off)))))
		(list (slice ps 0 -2) (rest ps)))
	(apply (const cwb-d) out))

(defun section (ox x_lo x_hi f)
	;the points of a height across, metres, k pixels a metre, those over
	;top or under low left out
	(defq out (list) x x_lo)
	(while (<= x x_hi)
		(defq h (f x))
		(if (<= low h top) (push out (+ ox (* k x)) (- oy (* k h))))
		(setq x (+ x 0.5)))
	out)

(defun earth-under (pts ox x_lo x_hi)
	(under-shape (cwb-d-points (cat pts (list (+ ox (* k x_hi)) base (+ ox (* k x_lo)) base)) :t) :fill earth :stroke 0))

(defun road-at (ox x h hw edge)
	(if edge (put-shape (cwb-d-rect (+ ox (* k (- x edge))) (- oy (* k h) 2.0) (+ ox (* k (+ x edge))) (+ (- oy (* k h)) 2.0)) :fill gravel_ink :stroke 0))
	(put-shape (cwb-d-rect (+ ox (* k (- x hw))) (- oy (* k h) 3.0) (+ ox (* k (+ x hw))) (+ (- oy (* k h)) 3.0)) :fill road_ink :stroke 0))

;one road: the noise high on the left, low on the right
(defq ox 260.0 hw 5.0 edge 8.0 flat (+ edge berm) lo -48.0 hi 48.0
	ground_f (lambda (x) (+ 2.0 (* (if (< x 0.0) -0.25 -0.6) x) (* 2.5 (sin (/ x 9.0)))))
	ceil_f (lambda (x) (if (<= (abs x) flat) 0.0 (* cut (- (abs x) flat))))
	floor_f (lambda (x) (if (<= (abs x) flat) 0.0 (* (neg fill) (- (abs x) flat))))
	land_f (lambda (x) (min (ceil_f x) (max (floor_f x) (ground_f x)))))
(dia-say s "one road: what the carve asks, and what the fit makes" 0 0 12 :t ink)
(defq pts (section ox lo hi land_f))
(earth-under pts ox lo hi)
(put-shape (cwb-d-points (section ox lo hi ceil_f)) :stroke ceil_ink :width 1.2)
(put-shape (cwb-d-points (section ox lo hi floor_f)) :stroke floor_ink :width 1.2)
(put-shape (dashed (section ox lo hi ground_f) 6.0 4.0) :stroke line :width 1.4)
(put-shape (cwb-d-points pts) :stroke land_ink :width 2.6)
(road-at ox 0.0 0.0 hw edge)
(dia-say s "the noise" (+ ox (* k -47.0)) (- oy (* k 18.5)) 11 :nil line)
(dia-say s "a cutting: held under" (+ ox (* k -47.0)) (- oy (* k 6.0)) 11 :nil land_ink)
(dia-say s "the ceiling, rising 1.2" (+ ox (* k -47.0)) (- oy (* k 3.6)) 11 :nil land_ink)
(dia-say s "a bank: held over the" (+ ox (* k 30.0)) (- oy (* k -4.0)) 11 :nil land_ink)
(dia-say s "floor, falling 0.7" (+ ox (* k 30.0)) (- oy (* k -6.4)) 11 :nil land_ink)
(dia-say s "the soft ceiling" (+ ox (* k 30.0)) (- oy (* k 19.0)) 11 :nil ceil_ink)
(dia-say s "the soft floor" (+ ox (* k -38.0)) (- oy (* k -21.0)) 11 :nil floor_ink)
(dia-say s "the road and its gravel," (+ ox (* k -14.0)) (+ oy 24.0) 11 :nil ink)
(dia-say s "a 6 m berm each side level" (+ ox (* k -14.0)) (+ oy 38.0) 11 :nil ink)

;two roads, one 8 m over the other, in high ground: their cuttings meet, under the first
(defq top_2 (+ base 30.0) oy (+ base 30.0 150.0) base (+ base 30.0 270.0))
(defq ox2 ox ha 0.0 hb 8.0 xa -16.0 xb 16.0 hw2 4.0 flat2 8.0 lo2 -44.0 hi2 44.0
	ground2 (lambda (x) (+ 21.0 (* 1.0 (sin (/ x 6.0)))))
	ceil_a (lambda (x) (if (<= (abs (- x xa)) flat2) ha (+ ha (* cut (- (abs (- x xa)) flat2)))))
	ceil_b (lambda (x) (if (<= (abs (- x xb)) flat2) hb (+ hb (* cut (- (abs (- x xb)) flat2)))))
	land2 (lambda (x) (min (ceil_a x) (ceil_b x) (ground2 x))))
(dia-say s "two roads: every place the lowest ceiling" 0 top_2 12 :t ink)
(defq pts2 (section ox2 lo2 hi2 land2))
(earth-under pts2 ox2 lo2 hi2)
(put-shape (cwb-d-points (section ox2 lo2 hi2 ceil_a)) :stroke ceil_ink :width 1.2)
(put-shape (cwb-d-points (section ox2 lo2 hi2 ceil_b)) :stroke ceil_ink :width 1.2)
(put-shape (dashed (section ox2 lo2 hi2 ground2) 6.0 4.0) :stroke line :width 1.4)
(put-shape (cwb-d-points pts2) :stroke land_ink :width 2.6)
(road-at ox2 xa ha hw2 :nil)
(road-at ox2 xb hb hw2 :nil)
(dia-say s "road A" (+ ox2 (* k (- xa 4.0))) (+ oy 20.0) 11 :nil ink)
(dia-say s "road B, 8 m higher" (+ ox2 (* k (- xb 8.0))) (+ (- oy (* k hb)) 20.0) 11 :nil ink)
(dia-say s "in blue each road's soft ceiling, rising 1.2 from its berm" 0 (+ top_2 20.0) 11 :nil ceil_ink)
(dia-say s "the ridge between, where" (+ ox2 (* k -20.0)) (+ oy 50.0) 11 :nil land_ink)
(dia-say s "their cuttings meet, no step" (+ ox2 (* k -20.0)) (+ oy 64.0) 11 :nil land_ink)

(dia-say s "Every sample of the road gives each place its slab reaches a soft ceiling and a soft floor: level with the road under the track" 0 (+ base 28.0) 12 :nil ink)
(dia-say s "and a 6 m berm past its edge, the ceiling rising at 1.2 and the floor falling at 0.7 past it. The spread carries each on, every place" 0 (+ base 46.0) 12 :nil ink)
(dia-say s "the lowest ceiling and the highest floor, and the fit holds the noise between them, the ceiling winning. To scale, a metre the same" 0 (+ base 64.0) 12 :nil ink)
(dia-say s "across and up; the noise dashed, the land solid." 0 (+ base 82.0) 12 :nil ink)
(diagram "drive_land_section" (dia-scene-doc s))
