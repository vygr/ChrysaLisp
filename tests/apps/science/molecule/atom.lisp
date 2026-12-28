(report-header "Molecule: the light and the colours of its atoms, and the ball its shader draws")
;makes the shader's native code the first time a CPU meets it

(import "gui/lisp.inc")
(import "apps/science/molecule/atom.inc")
(import "lib/gpu/vp.inc")

;the light an atom gets
(assert-true "all of the light at the front" (= (atom-light (dec +atom_levels)) +double_1))
(assert-true "two thirds of it at the back" (< (abs (- (atom-light 0) (/ +double_2 +double_3))) (const (n2d 0.0001))))
(assert-true "and more at each level between"
	(some! (# (< (atom-light (!)) (atom-light (inc (!))))) '() :t 0 (dec +atom_levels)))

;the colours, each its place in +palette
(assert-eq "a colour for each name" +atom_color_size (length +palette))
(assert-list-eq "white, red, green, cyan, blue, yellow and magenta are what they say"
	'((1.0 1.0 1.0) (1.0 0.0 0.0) (0.0 1.0 0.0) (0.0 1.0 1.0) (0.0 0.0 1.0) (1.0 1.0 0.0) (1.0 0.0 1.0))
	(map (# (map (const identity) (elem-get +palette %0))) (list +atom_color_white +atom_color_red +atom_color_green
		+atom_color_cyan +atom_color_blue +atom_color_yellow +atom_color_magenta)))
(bind '(ma_r ma_g ma_b) (elem-get +palette +atom_color_grey))
(assert-true "the grey of one it does not know is no colour, and not black, which is only a highlight"
	(and (= ma_r ma_g ma_b) (> ma_r 0.0)))

;its image, a red one all lit, as the child draws it: a pixel is its colour
;by its cover, and its cover
(defq ma_prog (shader-load "apps/science/molecule/atom.shader") ma_native (shader-vp ma_prog) +ma_side 17
	ma_red (shader-vp-pixels ma_native (shader-vp-frame ma_prog ma_native
			(list (list 'resolution (list (n2q +ma_side) (n2q +ma_side)))
				(list 'color (elem-get +palette +atom_color_red)) (list 'light_level 1.0)))
		0 0 +ma_side +ma_side)
	ma_half (shader-vp-pixels ma_native (shader-vp-frame ma_prog ma_native
			(list (list 'resolution (list (n2q +ma_side) (n2q +ma_side)))
				(list 'color (elem-get +palette +atom_color_red)) (list 'light_level 0.5)))
		0 0 +ma_side +ma_side))
(defun ma-at (x y) (elem-get ma_red (+ (* y +ma_side) x)))
(assert-true "clear at each corner, all four of its numbers 0"
	(every (# (every (# (= %0 +double_0)) %0)) (list (first ma_red) (ma-at (dec +ma_side) 0) (ma-at 0 (dec +ma_side)) (last ma_red))))
(bind '(ma_r ma_g ma_b ma_a) (ma-at (/ +ma_side 2) (/ +ma_side 2)))
(assert-true "solid in the middle, and red"
	(and (= ma_a +double_1) (> ma_r +double_1/2) (< ma_g (* ma_r +double_1/2)) (= ma_g ma_b)))
(assert-true "no more colour than cover, as a premultiplied pixel must"
	(every (lambda ((r g b a)) (<= (max r g b) a)) ma_red))
;a ball of radius 8.5 is 0.785 of the frame, one a pixel less 0.611
(defq ma_cover (/ (reduce (# (+ %0 (last %1))) ma_red +double_0) (n2d (* +ma_side +ma_side))))
(assert-true "its cover is that of a ball that fills the frame, or up to a pixel less for its smooth edge"
	(< (const (n2d 0.611)) ma_cover (const (n2d 0.786))))
(assert-true "half the light is half the colour and the same cover"
	(every (lambda (p q)
			(and (= (last p) (last q)) (< (abs (- (* (first p) +double_1/2) (first q))) (const (n2d 0.0001))))) ma_red ma_half))
