;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the sheet of a polished stone's veins, a pixel shader for
; ./bake_sheets.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture. It goes on into itself every way it is laid. Of no colour of
; its own, that is the stone's: how much of a place is a vein in the red, of
; one of the hair lines between them in the green, and how clouded it is in
; the blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

;how far the noise the veins are of is pushed about by more of it, and how
;near the middle of that noise a place is that is in a vein, and in a hair
(defconst push 0.34 vein 0.035 hair 0.018)

;noise at five sizes from so many across the sheet, 0 to 1, going round
(defun cloud :float (:vec2 at :float many key)
	(defq out 0.0 much 0.516 wide many)
	(for (i 0 5)
		(setq out (+ out (* much (round-noise (+ (* at wide) (* key (+ 1.0 (float i)))) (vec2 wide)))) much (* much 0.5) wide (* wide 2.0)))
	out)

;1 where noise is near its middle, a line that wanders and never ends
(defun line-of :float (:float noise wide)
	(- 1.0 (ease 0.0 wide (abs (- noise 0.5)))))

(defun main :vec4 (:vec2 frag)
	(defq at (* (+ screen 1.0) 0.5) by (vec2 (cloud at 3.0 5.0) (cloud at 3.0 11.0))
		bent (+ at (* push (- by 0.5))) more (+ at (* push 0.7 (- (:yx by) 0.5)))
		;a vein is wide here and next to nothing there
		wide (cloud at 6.0 23.0) thick (* vein (+ 0.1 (* 2.0 wide wide)))
		veins (max (line-of (cloud bent 5.0 3.0) thick) (* 0.8 (line-of (cloud more 7.0 13.0) (* 0.7 thick))))
		hairs (max (line-of (cloud more 9.0 17.0) hair) (line-of (cloud bent 13.0 37.0) hair)))
	(vec4 (* veins (ease 0.25 0.6 wide)) (* hairs (ease 0.3 0.7 (cloud at 5.0 29.0))) (cloud bent 4.0 41.0) 1.0))
