(report-header "Raymarch: its film goes round with no jump")
;the native code of a few pixels is tests/lib/gpu/shader's; here a frame of
;them against another. Makes that code the first time a CPU meets it

(import "lib/gpu/vp.inc")

(defq fm_prog (shader-load "apps/demos/raymarch/film.shader") fm_native (shader-vp fm_prog) +fm_side 16)

(defun fm-frame (z)
	; (fm-frame z) -> pixels
	;a small frame with the camera so far along
	(shader-vp-pixels fm_native (shader-vp-frame fm_prog fm_native
			(list (list 'resolution (list (n2q +fm_side) (n2q +fm_side))) (list 'cam_z z) (list 'light_x -0.1)))
		0 0 +fm_side +fm_side))

;a ball in every unit cube, coloured by the cube, odd or even each way, so
;the lattice is the same again two cubes on: how far the film's camera goes
(defq fm_first (fm-frame -3.0) fm_last (fm-frame -1.0))
(assert-eq "a pixel each" (* +fm_side +fm_side) (length fm_first))
(assert-true "the frame at its end is that at its start"
	(every (lambda (a b) (every (# (< (abs (- %0 %1)) (const (n2d 0.02)))) a b)) fm_first fm_last))
(assert-true "half way is another, the balls coloured the other way about"
	(some (lambda (a b) (some (# (> (abs (- %0 %1)) +double_1/10)) a b)) fm_first (fm-frame -2.0)))
(assert-true "straight ahead is between the balls, black to the end of sight"
	(= (reduce (const max) (most (elem-get fm_first (* (/ +fm_side 2) (inc +fm_side))))) +double_0))
