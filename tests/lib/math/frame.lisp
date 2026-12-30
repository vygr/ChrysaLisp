(report-header "A frame, (at turn): places into it and out, one on another, and back")

(import "lib/math/frame.inc")

(defun tfm-at (x y z)
	(doubles (n2d x) (n2d y) (n2d z)))
(defun tfm-near (a b)
	(< (vec-dist a b) (const (/ +double_1 (n2d 1000000)))))

(defq tfm_a (list (tfm-at 3 -2 7) (quat-axis-angle (vec-norm (tfm-at 1 2 -1)) (const (n2d 0.7))))
	tfm_b (list (tfm-at -1 4 2) (quat-axis-angle (vec-norm (tfm-at 0 1 3)) (const (n2d -1.9)))) tfm_p (tfm-at 5 6 -8))

(assert-true "a frame's own middle is where it is" (tfm-near (frame-out (tfm-at 0 0 0) tfm_a) (first tfm_a)))
(assert-true "a place out of it and in is as it was" (tfm-near (frame-in (frame-out tfm_p tfm_a) tfm_a) tfm_p))
(assert-true "out of one that is on another is out of the one, then the other"
	(tfm-near (frame-out tfm_p (frame-on tfm_a tfm_b)) (frame-out (frame-out tfm_p tfm_b) tfm_a)))
(assert-true "out of it back is into it" (tfm-near (frame-out tfm_p (frame-back tfm_a)) (frame-in tfm_p tfm_a)))
(assert-true "its matrix has a place where it does" (tfm-near (slice (mat4x4-vec4-mul (frame-model tfm_a) (cat tfm_p (doubles +double_1))) 0 3) (frame-out tfm_p tfm_a)))
(bind '(tfm_from tfm_way) (frame-ray tfm_p (tfm-at 2 -3 1) tfm_a))
(assert-true "a line taken into it goes through the same places" (every (lambda (k)
		(tfm-near (nums-add tfm_from (nums-scale tfm_way (n2d k))) (frame-in (nums-add tfm_p (nums-scale (tfm-at 2 -3 1) (n2d k))) tfm_a)))
	'(0 1 -4)))
