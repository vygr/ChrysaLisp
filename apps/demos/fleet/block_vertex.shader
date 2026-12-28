;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a ship's hull or of what is inside it, a vertex shader
; for ./station_lit.shader: a shape of ./block.inc or ./fittings.inc, a
; corner where it is, 1, or 2 and the kind of its face, and its normal,
; placed by its instance as lib/wreck/ keeps it, in the frame of its
; vessel, ./vessel.shader, then by model in the world. Its panels are
; laid by where it stood in its section, in metres from the section's
; axis, a chamfer's from its edge; a wall of ports has a row of them along
; the middle of each of its leaves, so one to a deck. One moved from
; where it stood has lost its power: its ports, its screens and its
; lights are out, a quarter over its kind.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.shader")
(import "lib/gpu/shaders/sun_place.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/fleet/kinds.inc")

(defreversed)

(definput :mat4 model lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)
;how far it has fallen, all of a draw as one, lib/wreck/'s (wreck-drop)
(definput :float drop 0.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing marks sun_at close_at way)

;how high the panel of a wall of ports is, ./station_lit.shader
(defconst port_high 8.5)

(defun main :vec4 ()
	(defq whole (vessel-size (:xyz size) own) l (* (:xyz position) whole) q0 (vessel-turn own)
		stood (+ (:xyz start) (quat-turn q0 l)) n0 (quat-turn q0 normal)
		kind (if (> (:w position) 1.5) (- (:w position) 2.0) (:w size)) side (abs (:z n0))
		out (* 0.25 (vessel-moved (:xyz at) (:xyz start) turn own))
		s0 (vessel-scales (:z own)) s1 (vessel-scales (:w own)) s (mix s0 s1 (:x position)))
	;a face inside by where it is on its leaf; an engine's plasma, how far
	;along it; a bulkhead; a side wall, its ports a row along the middle of
	;it, those of a bulkhead too, not of a wall's edge, a name by how far up the hull it is; an upper or a lower face; and
	;a chamfer; and the ways its marks along and round it grow, as it stood
	(defq go (vec3 1.0 0.0 0.0) up (quat-turn q0 (vec3 0.0 0.0 1.0)) along (:x stood) round (:z l) plain (if (or (kind-to kind +face_windows) (is-kind kind +face_name)) (float +face_hull) kind) row (floor (:y start)))
	(cond
		((kind-from kind +face_leaf_first)
			(if (> (abs (:x normal)) 0.9) (setq along (:z l) go up) (setq along (:x l)))
			(if (< (abs (:y normal)) 0.9) (setq round (:y l) up (quat-turn q0 (vec3 0.0 1.0 0.0)))))
		((is-kind kind +face_plasma) (setq along (:x position)))
		((and (> (abs (:x n0)) 0.9) (is-kind kind +face_windows) (< (:x whole) (:z whole)))
			(setq go (vec3 0.0 0.0 1.0) up (vec3 0.0 1.0 0.0) along (:z stood) round (+ (* port_high (+ row 0.5)) (- (:y l) (* 0.5 (:y whole))))))
		((> (abs (:x n0)) 0.9) (setq go (vec3 0.0 1.0 0.0) up (vec3 0.0 0.0 1.0) along (:y stood) round (:z stood) kind plain))
		((> side 0.9)
			(setq round (:y stood) up (vec3 0.0 1.0 0.0))
			(if (kind-from kind +face_name) (setq round (* round (:x s))))
			(if (is-kind kind +face_windows) (setq round (+ (* port_high (+ row 0.5)) (- (:y l) (* 0.5 (:y whole)))))))
		(:t (if (> (abs (:y n0)) 0.9) (setq round (:z stood) up (vec3 0.0 0.0 1.0))) (setq kind plain)))
	;a fighter's squad for its colour, ./craft.inc
	(if (is-kind kind +face_squad) (setq round (:w size)))
	(setq marks (vec3 along round (+ kind out)))
	;its face as its taper turns it
	(defq grow (/ (- s1 s0) (max (:x whole) 0.0001)) nu (/ normal (max whole (vec3 0.0001)))
		nl (quat-turn q0 (normalize nu)) nyz (/ (:yz nl) s) nx (- (:x nl) (dot (* (:yz stood) grow) nyz))
		p (- (vessel-place (:xyz position) (:xyz at) (:xyz start) (:xyz size) turn own) (vec3 0.0 drop 0.0))
		q1 (vec4 (- 0.0 (:x q0)) 0.0 0.0 (:w q0)) n (quat-turn turn (quat-turn q1 (vec3 nx nyz)))
		;two long where the two ways are left handed, ./station_lit.shader
		ran (* (quat-turn turn (quat-turn q1 go)) (if (< (dot (cross n0 go) up) 0.0) 2.0 1.0)))
	(setq place (:xyz (* model (vec4 p 1.0))) facing (normalize (:xyz (* model (vec4 n 0.0)))) way (:xyz (* model (vec4 ran 0.0))))
	(setq sun_at (:xyz (* sun_lens (sun-place place facing sun_push)))
		close_at (:xyz (* close_lens (sun-place place facing close_push))))
	(* lens (vec4 place 1.0)))
