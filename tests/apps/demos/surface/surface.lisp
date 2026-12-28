(report-header "Surface: what its settings do to a frame")
;the native code of a few pixels is tests/lib/gpu/shader's; here a small
;frame against another. Makes that code the first time a CPU meets it

(import "lib/gpu/vp.inc")

(defq sf_prog (shader-load "apps/demos/surface/surface.shader") sf_native (shader-vp sf_prog) +sf_side 13)

(defun sf-frame (&rest vals)
	; (sf-frame [name val] ...) -> pixels
	;5 seconds in, the camera half a unit up its way, looking back down it
	(shader-vp-pixels sf_native (shader-vp-frame sf_prog sf_native
			(cat (list (list 'time 5.0) (list 'resolution (list (n2q +sf_side) (n2q +sf_side)))) (partition vals 2)))
		0 0 +sf_side +sf_side))

(defun sf-off (a b)
	; (sf-off a b) -> double
	;the most any number of any pixel of two frames differs by
	(reduce (const max) (map (lambda (p q) (reduce (const max) (map (# (abs (- %0 %1))) p q))) a b)))

(defq sf_plain (sf-frame) sf_mid (elem-get sf_plain (/ (* +sf_side +sf_side) 2)))
(assert-true "every pixel is solid" (every (# (= (last %0) +double_1)) sf_plain))
(assert-true "a ball in the middle of each cube, so down the edge of four there is none to see"
	(= (reduce (const max) (most sf_mid)) +double_0))
(assert-true "and there are off it" (some (# (> (first %0) +double_1/10)) sf_plain))
(assert-true "no light reflected is the same as no reflections"
	(= (sf-off (sf-frame 'arg_depth 0) (sf-frame 'arg_ref 0.0)) +double_0))
(assert-true "with some there is more light, never less"
	(every (lambda (p q) (every (const >=) p q)) sf_plain (sf-frame 'arg_depth 0)))
(assert-true "smoothed only where a ray took more steps than any does, it is not smoothed"
	(= (sf-off sf_plain (sf-frame 'arg_aa 1 'arg_aa_adaptive 1 'arg_aa_limit 1000.0)) +double_0))
(assert-true "and where it is, whatever it took, it is as it is smoothed all over"
	(< (sf-off (sf-frame 'arg_aa 1) (sf-frame 'arg_aa 1 'arg_aa_adaptive 1 'arg_aa_limit -1.0)) (const (n2d 0.0001))))
