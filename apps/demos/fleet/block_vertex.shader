;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a ship's hull or of what is inside it, a vertex shader
; for ./station_lit.shader: a shape of ./block.inc or ./fittings.inc, a
; corner where it is, 1, or 2 and the kind of its face inside, and its
; normal, placed by its instance as lib/wreck/ keeps it, in the frame of
; its block, then by model in the world. Its panels laid by where it
; stood, ./hull_round.shader, as the ring's are, ./section_vertex.shader.
; One moved from where it stood has lost its power: its ports, its
; screens and its lights are out, a quarter over its kind.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "apps/demos/fleet/hull_round.shader")
(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 model lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)
;how far it has fallen, all of a draw as one, lib/wreck/'s (wreck-drop)
(definput :float drop 0.0)
;how far up the hull's middle is from its lower face, its chamfer, and a
;hull panel's width round
(definput :float hull_mid hull_cut hull_step)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing marks sun_at close_at way)

(defun main :vec4 ()
	(defq l (* (:xyz position) (:xyz size)) q0 (vec4 (:z own) 0.0 0.0 (:w own))
		stood (+ (:xyz start) (quat-turn q0 l)) n0 (quat-turn q0 normal)
		inside (if (> (:w position) 1.5) (- (:w position) 2.0) (:w size))
		out (if (> (length (- (:xyz at) (:xyz start))) 0.05) 0.25 0.0))
	;a face inside by where it is on its leaf, one of the hull as laid
	(setq marks (if (> inside 9.5)
		(vec3 (if (> (abs (:x normal)) 0.9) (:z l) (:x l)) (if (> (abs (:y normal)) 0.9) (:z l) (:y l)) (+ inside out))
		(vec3 (if (> (abs (:x n0)) 0.9) (:y stood) (:x stood))
			(hull-round stood n0 (:x own) (:y own) hull_mid hull_cut hull_step) (+ (hull-kind n0 (:w size)) out))))
	(defq p (- (+ (:xyz at) (quat-turn turn l)) (vec3 0.0 drop 0.0))
		n (quat-turn turn (/ normal (max (:xyz size) (vec3 0.0001))))
		along (quat-turn turn (if (> (abs (:x normal)) 0.9) (vec3 0.0 0.0 1.0) (vec3 1.0 0.0 0.0))))
	(setq place (:xyz (* model (vec4 p 1.0))) facing (normalize (:xyz (* model (vec4 n 0.0)))) way (:xyz (* model (vec4 along 0.0))))
	(setq sun_at (:xyz (* sun_lens (sun-place place facing sun_push)))
		close_at (:xyz (* close_lens (sun-place place facing close_push))))
	(* lens (vec4 place 1.0)))
