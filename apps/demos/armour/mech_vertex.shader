;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a bone's mesh of a mech or a tank, units.inc, a vertex shader,
; for mech_lit.shader.
;
; Its instance, (definstance): where its joint is and the machine's hash,
; how it is turned, a quaternion, x y z w, its first paint and how hurt it
; is, 0 to 1, and its second and is the walker seen by it, 0 or 1.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")

;its depth reversed, (view-lens) :reversed
(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)
(definput :mat4 sun_lens near_lens close_lens)
(definput :float sun_push 0.0)
(definput :float near_push 0.0)
(definput :float close_push 0.0)

;a corner of it, from its joint, its normal and what it is of, mech.inc.
;The last of its place is 1, or, of a track's links and wheels, where it is
;on what moves, so its marks go with it, tank.inc
(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :float kind)
(definstance :vec4 at turn coat second)

(defvarying :vec3 place facing sun_at near_at close_at)
;where its marks are, on the bone or on what moves, its normal there, the way the bone looks,
;its paints
(defvarying :vec3 stood square ahead)
(defvarying :vec4 paint trim)
(defvarying :float of apart far)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (quat-turn turn (:xyz position))) n (quat-turn turn normal))
	(setq place world stood (mix (:xyz position) (vec3 (:x position) (:w position) 0.4) (clamp (- (:w position) 2.0) 0.0 1.0)) square normal ahead (quat-turn turn (vec3 0.0 0.0 -1.0)) facing n of kind apart (:w at) far (length (- world eye))
		paint coat trim second
		sun_at (:xyz (* sun_lens (vec4 (+ world (* n sun_push)) 1.0)))
		near_at (:xyz (* near_lens (vec4 (+ world (* n near_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ world (* n close_push)) 1.0))))
	(* lens (vec4 world 1.0)))
