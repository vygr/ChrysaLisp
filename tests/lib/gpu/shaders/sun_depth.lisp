(report-header "Shader sun_depth: how far from the sun, packed in a pixel's red and green")

(import "./shade_kit.inc")

(defq pd_px (sk-pixel "sun_depth") pd_far (shader-vp-func (shader-load (sk-file "sun_far")) 'sun-far))
(defun pd-at (depth)
	(sk-lit pd_px (list (list 'sun_depth depth))))

(assert-true "at the sun all of both, solid" (sk-near? '(1.0 1.0 0.0 1.0) (pd-at 0.0)))
(assert-true "as far as can be none, as a pixel nothing is drawn on" (sk-near? '(0.0 0.0 0.0 1.0) (pd-at 1.0)))
(assert-true "nearer and further than the map is deep, its ends" (and (sk-near? (pd-at 0.0) (pd-at -0.5)) (sk-near? (pd-at 1.0) (pd-at 3.0))))
;32767 of 65535 left, 127 of 256 and 255
(assert-true "half way" (sk-near? '(0.498 1.0 0.0 1.0) (pd-at 0.5)))
(assert-true "each byte a whole one, as a pixel has it" (every (# (sk-near? 0.0 (abs (- (* 255.0 %0) (floor (+ 0.5 (* 255.0 %0))))) 0.01))
	(cat (pd-at 0.3) (pd-at 0.7123))))
(assert-true "sun_far reads it back" (every (# (sk-near? %0 (sk-call pd_far (pd-at %0)) 0.0001)) '(0.0 0.1 0.25 0.3333 0.5 0.7123 0.999 1.0)))
(assert-true "every GPU's language has it" (sk-langs "part_sun" "sun_depth"))
