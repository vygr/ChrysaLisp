;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A bolt of light, a pixel shader, lib/gpu/bolts.inc's. It goes with
; part_vertex.shader, a bolt a thin box placed by its
; matrix from its tail to its head: white hot where it faces the eye, its colour to its edges, glowing of itself;
; the more of its colour's brightest it is, the whiter its core, so a bolt
; at full is white hot and a dimmer colour, a fading spark or the port's
; beam, keeps its hue. A bolt in flight, tip 1, is white hot at its
; head, the front of the box, fading to its colour along to its tail,
; whichever way it is seen, with a little of the white where it faces
; the eye; a missile, tip -1, at its tail, its motor.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;its colour, and the eye; 1 if a bolt in flight, white at its head, -1
;white at its tail, 0 all else the box is
(definput :vec3 colour eye)
(definput :float tip)

(defvarying :vec3 place facing local)

(defun main :vec4 (:vec2 frag)
	(defq face (abs (dot (normalize facing) (normalize (- eye place)))))
	(defq most (max (max (:x colour) (:y colour)) (:z colour))
		hot (mix (* colour 1.3) (vec3 1.0) (* most most most most)))
	(defq white (* face face))
	(cond
		((> tip 0.0) (setq white (max (ease -0.35 0.0 (:z local)) (* 0.25 white))))
		((< tip 0.0) (setq white (max (- 1.0 (ease -1.0 -0.65 (:z local))) (* 0.25 white)))))
	(vec4 (min (mix (* colour 1.3) hot white) (vec3 1.0)) 1.0))
