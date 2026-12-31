(report-header "Shader noise: value noise on a lattice, an easing and what is made of them")

(import "./shade_kit.inc")

(defq sn_prog (shader-load (sk-file "noise")))
(bind '(sn_permute sn_lattice2 sn_lattice3 sn_noise2 sn_noise3 sn_ease sn_keep sn_fbm2 sn_round sn_line)
	(map (# (shader-vp-func sn_prog %0))
		'(permute lattice2 lattice3 noise2 noise3 ease layer-keep fbm2 round-noise line-near)))

;(34 x + 1) x mod 289, by hand: of 1 35, of 2 138, of 3 309 less 289, of 35
;41685 less 144 of 289; and so of a place of two and three numbers
(assert-list-eq "the permute, it has every number of its 289 once" '((0.0 35.0 138.0 20.0 69.0) 289) (list
	(map (# (sk-call sn_permute %0)) '(0.0 1.0 2.0 3.0 35.0))
	(length (unique (sort (map! (# (n2i (sn_permute (n2d (!))))) '() 0 289) (const -))))))
(assert-list-eq "a corner's number, of 1 0, of 1 2, of 1 2 3, the same each 289, either side of 0" (list :t (sk-call sn_lattice2 '(-280.0 295.0))) (list
	(if (sk-near? (list (/ 69.0 289.0) (/ 54.0 289.0) (/ 125.0 289.0))
	(list (sk-call sn_lattice2 '(1.0 0.0)) (sk-call sn_lattice2 '(1.0 2.0)) (sk-call sn_lattice3 '(1.0 2.0 3.0))) 0.0001) :t)
	(sk-call sn_lattice2 '(9.0 6.0))))

(defq sn_corners (map (# (sk-call sn_lattice2 %0)) '((4.0 7.0) (5.0 7.0) (4.0 8.0) (5.0 8.0)))
	sn_places (map! (# (list (- (/ (n2q (* (!) 7)) 9.0) 20.0) (/ (n2q (* (!) 5)) 11.0) (- 3.0 (/ (n2q (!)) 7.0)))) '() 0 60)
	sn_mean (# (/ (reduce (const +) %0 0.0) (n2q (length %0)))))
;eased, a quarter of the way over is 5 of 32
(assert-list-eq "on a corner the noise is its number, in the middle of four, their mean, and eased from one to the next" '(:t :t :t) (list
	(if (every (# (sk-near? %0 (sk-call sn_noise2 %1) 0.0001))
	sn_corners '((4.0 7.0) (5.0 7.0) (4.0 8.0) (5.0 8.0))) :t)
	(if (sk-near? (sn_mean sn_corners) (sk-call sn_noise2 '(4.5 7.5)) 0.0001) :t)
	(if (sk-near?
	(+ (first sn_corners) (* 0.15625 (- (second sn_corners) (first sn_corners)))) (sk-call sn_noise2 '(4.25 7.0)) 0.0002) :t)))
(assert-true "through space, on a corner and in the middle of eight" (and
	(sk-near? (sk-call sn_lattice3 '(-3.0 5.0 2.0)) (sk-call sn_noise3 '(-3.0 5.0 2.0)) 0.0001)
	(sk-near? (sn_mean (map! (# (sk-call sn_lattice3 (list (n2q (logand (!) 1)) (n2q (logand (>> (!) 1) 1)) (n2q (>> (!) 2))))) '() 0 8))
		(sk-call sn_noise3 '(0.5 0.5 0.5)) 0.0002)))
(assert-true "never under 0 nor over 1" (every (# (and (<= 0.0 (sk-call sn_noise3 %0) 1.0)
	(<= 0.0 (sk-call sn_noise2 (slice %0 0 2)) 1.0) (<= 0.0 (sk-call sn_fbm2 (slice %0 0 2)) 1.0))) sn_places))

(assert-list-eq "the easing: under, at each end, a quarter, half way and over, and down, of ends the other way round, a layer is all kept till a pixel is 0.4 of it, gone by 0.8" '((0.0 0.0 0.15625 0.5 1.0 1.0) (1.0 0.5 0.0) :t) (list
	(map (# (sk-call sn_ease 2.0 6.0 %0)) '(-9.0 2.0 3.0 4.0 6.0 7.0))
	(map (# (sk-call sn_ease 6.0 2.0 %0)) '(1.0 4.0 8.0))
	(if (sk-near? '(1.0 1.0 0.5 0.0 0.0)
	(map (# (sk-call sn_keep 10.0 %0)) '(1.0 4.0 6.0 8.0 20.0))) :t)))

;five sizes, each twice as fine, half as high and turned: 5 0 goes to 8 6,
;to 5.6 19.2, to -14.08 37.44, to -67.456 43.008
(assert-true "noise at five sizes is the sum of them" (sk-near? (sk-call sn_fbm2 '(5.0 0.0))
	(reduce (const +) (map (# (/ (sk-call sn_noise2 %0) %1))
		'((5.0 0.0) (8.0 6.0) (5.6 19.2) (-14.08 37.44) (-67.456 43.008)) '(2.0 4.0 8.0 16.0 32.0)) 0.0) 0.002))
(assert-list-eq "a picture's meets itself, side by side and one over the other, and is the noise, away from its edge" '(:t :t) (list
	(if (every (lambda ((x y &ignore))
		(defq at (sk-call sn_round (list x y) '(8.0 4.0)))
		(and (sk-near? at (sk-call sn_round (list (+ x 8.0) y) '(8.0 4.0))) (sk-near? at (sk-call sn_round (list x (- y 4.0)) '(8.0 4.0)))))
	sn_places) :t)
	(if (sk-near? (sk-call sn_noise2 '(2.3 1.6)) (sk-call sn_round '(2.3 1.6) '(8.0 4.0))) :t)))
(assert-true "a line of a grid: 1 on one, half so 0.03 of a square off, 0 between them" (sk-near? '(1.0 1.0 0.5 0.5 0.0 0.0)
	(map (# (sk-call sn_line %0 4.0)) '(0.0 0.25 0.2575 0.2425 0.125 0.3)) 0.005))
