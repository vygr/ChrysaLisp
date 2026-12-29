;docs/apps/voxel.md: a ray goes by the biggest empty thing it is in, flat here, the cube is the same with one way more
(defq s (dia-scene) +left_at 440.0 +one 22.0 +top 10.0 +cell 32.0 +wide 13 +high 8 +hue ''(0xffd7e6f7 0xffc4daf2 0xffb0cdec 0xff9cc0e6))
(defun on (c)
	; (on c) -> fixed
	;so many cells along the page
	(* +cell (n2q c)))

(defun in (c)
	; (in c) -> fixed
	;so many voxels
	(* +one (n2q c)))

(defun ground (x)
	; (ground x) -> fixed
	;how far down the ground is, cells
	(+ 6.2 (* -2.6 (max 0.0 (- (/ (n2q x) 5.0) 1.3)))))
(defun part? (x y)
	; (part? x y) -> :t | :nil
	;has a cell any ground in it
	(> (+ (n2q y) 1.0) (min (ground x) (ground (inc x)))))
(defun room (x y)
	; (room x y) -> num
	;how many cells off the nearest with any is, 0 for one that has
	(defq out 9 j 0)
	(while (< j +high)
		(defq i 0)
		(while (< i +wide)
			(if (part? i j) (setq out (min out (max (abs (- i x)) (abs (- j y))))))
			(++ i))
		(++ j))
	out)
(dia-say s "1. By cells: a number is how many cells off the nearest thing is" 0 0 12 :t +dia_ink)
(defq y 0)
(while (< y +high)
	(defq x 0)
	(while (< x +wide)
		(defq near (room x y))
		(dia-put s :nil (dia-box (if (= near 0) "" (str near)) +cell +cell (if (= near 0) +dia_grey (elem-get +hue (min 3 (dec near)))) 10) (on x) (+ 10.0 (on y)))
		(++ x))
	(++ y))
;the ground itself
(defq points (list 0 (+ 10.0 (on +high))) x 0)
(while (<= x +wide) (push points (on x) (+ 10.0 (on (ground x)))) (++ x))
(push points (on +wide) (+ 10.0 (on +high)))
(dia-shape s (cwb-d-points points :t) :fill 0xc08a6242 :stroke 0xff8a6242 :width 1.0)
;the ray, from wall to wall of the square of empty cells about it
(defq px 0.4 py 0.5 dx 0.93 dy 0.367 go :t)
(while go
	(defq cx (n2i px) cy (n2i py) near (room cx cy))
	(cond
		((= near 0) (setq go :nil))
		(:t (defq x1 (n2q (+ cx near)) y1 (n2q (+ cy near)) x0 (n2q (- cx near -1)) y0 (n2q (- cy near -1))
				far (min (/ (- x1 px) dx) (/ (- y1 py) dy)) qx (+ px (* far dx)) qy (+ py (* far dy)))
			(dia-shape s (cwb-d-rect (on (max 0.0 x0)) (+ 10.0 (on (max 0.0 y0))) (on x1) (+ 10.0 (on y1))) :stroke 0xffc05030 :width 1.6)
			(push (second s) (dia-arrow (on px) (+ 10.0 (on py)) (on qx) (+ 10.0 (on qy))))
			(setq px (+ qx 0.01) py (+ qy 0.004)))))
;one cell of the ground, by blocks, twos and voxels, to the surface
(dia-say s "2. In a cell: blocks, twos, voxels," +left_at -14 12 :t +dia_ink)
(dia-say s "then the surface itself" +left_at 0 12 :t +dia_ink)
(defun full? (x y)
	; (full? x y) -> :t | :nil
	(> (+ (n2q y) 0.5) (- 8.4 (* 0.62 (n2q x)))))
(defun any? (x y n)
	; (any? x y n) -> :t | :nil
	;has the square of n that a voxel is in any
	(defq x (* n (/ x n)) y (* n (/ y n)) i 0 out :nil)
	(while (< i (* n n)) (if (full? (+ x (% i n)) (+ y (/ i n))) (setq out :t)) (++ i))
	out)
(defq i 0)
(while (< i 64)
	(defq x (% i 8) y (/ i 8))
	(dia-put s :nil (dia-box "" +one +one (if (full? x y) 0xffc9a27c +dia_paper)) (+ +left_at (in x)) (+ +top (in y)))
	(++ i))
(defq px 0.05 py 1.3 dx 0.88 dy 0.475 go :t)
(while go
	(defq cx (n2i px) cy (n2i py) n (cond ((not (any? cx cy 4)) 4) ((not (any? cx cy 2)) 2) (1)))
	(cond
		((or (> cx 7) (> cy 7) (full? cx cy)) (setq go :nil))
		(:t (defq x0 (* n (/ cx n)) y0 (* n (/ cy n)) far (min (/ (- (n2q (+ x0 n)) px) dx) (/ (- (n2q (+ y0 n)) py) dy))
				qx (+ px (* far dx)) qy (+ py (* far dy)))
			(dia-shape s (cwb-d-rect (+ +left_at (in x0)) (+ +top (in y0)) (+ +left_at (in (+ x0 n))) (+ +top (in (+ y0 n)))) :stroke 0xffc05030 :width 1.6)
			(push (second s) (dia-arrow (+ +left_at (in px)) (+ +top (in py)) (+ +left_at (in qx)) (+ +top (in qy))))
			(setq px (+ qx 0.01) py (+ qy 0.005)))))
;the surface that the blocks say goes through them
(dia-shape s (cwb-d-line (+ +left_at (in 1.2)) (+ +top (in 8.0)) (+ +left_at (in 8.0)) (+ +top (in 3.8))) :stroke 0xff2f7f4c :width 2.4)
(dia-say s "green: where the leans of the" +left_at 206 11)
(dia-say s "blocks say the surface is, which" +left_at 220 11)
(dia-say s "is what is met, not a voxel's face" +left_at 234 11)
(diagram "voxel_leap" (dia-scene-doc s))
