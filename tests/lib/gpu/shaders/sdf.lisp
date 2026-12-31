(report-header "Shader sdf: how far a point is from a shape, less than 0 inside it")

(import "./shade_kit.inc")

(defq df_prog (shader-load (sk-file "sdf")))
(bind '(df_hash df_hash33 df_noise df_sphere df_box df_rounded df_smin df_segment df_ellipsoid df_rod df_cone df_ring)
	(map (# (shader-vp-func df_prog %0)) '(hash hash33 noise sphere box rounded_cube smin segment ellipsoid rod stood_cone flat_ring)))

;3 6 2 is 7 long. A box of half sizes 1 2 3: in it, on a face, off a face, an edge 3 4 5 and a corner 1 2 2 is 3
(assert-list-eq "a ball: its middle, its face, and past it, a box: a face, an edge and a corner" '(:t :t) (list
	(if (sk-near? '(-2.0 0.0 5.0)
	(map (# (sk-call df_sphere %0 '(1.0 1.0 1.0) 2.0)) '((1.0 1.0 1.0) (1.0 3.0 1.0) (4.0 7.0 3.0)))) :t)
	(if (sk-near? '(-1.0 -0.5 0.0 4.0 5.0 3.0)
	(map (# (sk-call df_box %0 '(1.0 2.0 3.0))) '((0.0 0.0 0.0) (0.5 0.0 0.0) (0.0 -2.0 0.0) (-5.0 0.0 0.0) (4.0 6.0 0.0) (2.0 -4.0 5.0)))) :t)))
;its corner is a ball of 0.5 about 0.5 1.5 2.5, 0.866 less 0.5 from the box's
(assert-list-eq "a rounded one the same at a face, and cut back at a corner" '(:t :t) (list
	(if (sk-near? '(0.0 4.0)
	(map (# (sk-call df_rounded %0 '(1.0 2.0 3.0) 0.5)) '((1.0 0.0 0.0) (0.0 -6.0 0.0)))) :t)
	(if (sk-near? 0.366 (sk-call df_rounded '(1.0 2.0 3.0) '(1.0 2.0 3.0) 0.5)) :t)))
;radii 1 2 3: at an end of each it is 0, and it is a ball if they are the same
(assert-list-eq "a line: beside it, and past each end, an ellipsoid: its three ends, and one that is a ball" '(:t :t) (list
	(if (sk-near? '(3.0 5.0 5.0 0.0)
	(map (# (sk-call df_segment %0 '(1.0 0.0 0.0) '(5.0 0.0 0.0))) '((2.0 0.0 3.0) (8.0 4.0 0.0) (-2.0 0.0 -4.0) (4.0 0.0 0.0)))) :t)
	(if (sk-near? '(0.0 0.0 0.0 3.0)
	(cat (map (# (sk-call df_ellipsoid %0 '(1.0 2.0 3.0))) '((1.0 0.0 0.0) (0.0 -2.0 0.0) (0.0 0.0 3.0)))
		(list (sk-call df_ellipsoid '(3.0 4.0 0.0) '(2.0 2.0 2.0))))) :t)))
;3 at the foot, 0 at the top, 4 high: its side leans 3 along for 4 up
(assert-list-eq "a rod: its middle, its side, its end and past its rim, a cone: under it, over its tip, and square off its side, a ring: in its hole, in it, and over it" '(:t :t :t) (list
	(if (sk-near? '(-1.0 2.0 1.0 5.0)
	(map (# (sk-call df_rod %0 1.0 4.0)) '((0.0 0.0 0.0) (0.0 0.0 3.0) (0.0 5.0 0.0) (4.0 8.0 0.0)))) :t)
	(if (sk-near? '(1.0 2.0 5.0)
	(map (# (sk-call df_cone %0 3.0 0.0 2.0)) '((0.0 -3.0 0.0) (0.0 4.0 0.0) (5.5 3.0 0.0)))) :t)
	(if (sk-near? '(3.0 -1.0 2.0)
	(map (# (sk-call df_ring %0 4.0 1.0)) '((0.0 0.0 0.0) (0.0 0.0 4.0) (4.0 3.0 0.0)))) :t)))
(assert-list-eq "the least of two far apart, smooth where they meet, a quarter of k under" '(:t :t) (list
	(if (sk-near? '(1.0 1.0) (list (sk-call df_smin 1.0 3.0 0.5) (sk-call df_smin 3.0 1.0 0.5))) :t)
	(if (sk-near? 1.875 (sk-call df_smin 2.0 2.0 0.5)) :t)))

(defq df_places (map! (# (list (- (/ (n2q (* (!) 7)) 9.0) 9.0) (/ (n2q (* (!) 5)) 11.0) (- 3.0 (/ (n2q (!)) 7.0)))) '() 0 40))
(assert-list-eq "its noise is 0 to 1, the number of a place where it is on the lattice, smooth across it" '(:t :t :t) (list
	(if (every (# (and (<= 0.0 (sk-call df_noise %0) 1.0)
	(every (# (<= 0.0 %0 1.0)) (sk-call df_hash33 %0)))) df_places) :t)
	(if (sk-near? (map (# (sk-call df_hash %0)) '(0.0 7.0 57.0 111.0))
	(map (# (sk-call df_noise %0)) '((0.0 0.0 0.0) (1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 0.0 1.0)))) :t)
	(if (every (lambda ((x y z)) (sk-near? (sk-call df_noise (list x y z)) (sk-call df_noise (list (+ x 0.01) y z)) 0.02)) df_places) :t)))
