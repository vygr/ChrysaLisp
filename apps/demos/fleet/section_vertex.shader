;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a section of the ring as what can be wrecked,
; ./section.inc, a vertex shader for ./station_lit.shader: a box of
; (block-leaf-mesh), or a shape of ./fittings.inc, a corner where it is,
; 1, or 2 and the kind of its face, and its normal, placed
; by its instance as lib/wreck/ keeps it, in the ring's frame, then bent
; back round onto the ring, ./section_bend.shader. Its panels laid in
; metres by where it stood and the way it faced, so they go with it as
; it is thrown, and a leaf's run on from the next's: how far round its section at the ring's middle, how far round the hull
; from the edge of a side wall, (hull-round), and of the side walls' and
; ends' ports, or of plain hull, (hull-kind). Its instance's own, the
; half width and depth of the hull it is of, the ring's or its collar's,
; and its turn as it stood, about x, (qx qw).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/fleet/kinds.inc")
(import "apps/demos/fleet/section_bend.shader")
(import "apps/demos/fleet/hull_round.shader")
(import "lib/gpu/shaders/sun_place.shader")

(defreversed)

(definput :mat4 lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)
;the ring's frame in the world, across, along and up its axis, how far
;it has turned now and the radius of its outer face
(definput :vec3 ring_x ring_y ring_z)
(definput :float ring_angle ring_out)
;1 what has left the ring, (ring-parted), in the world's frame and not
;bent, its ways given as that frame's
(definput :float ring_flat 0.0)
;the radius its panels are laid at and the angle a section spans
(definput :float ring_mid ring_arc)
;how far it has fallen, all of a draw as one, lib/wreck/'s (wreck-drop)
(definput :float drop 0.0)
;how far up the hull's middle is from its outer face, and its chamfer
(definput :float hull_mid 25.0)
(definput :float hull_cut 8.0)
(definput :float hull_step 4.0)

(defattr :vec4 position)
(defattr :vec3 normal)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing marks sun_at close_at way)

(defun main :vec4 ()
	;its panels by where it stood and the way it faced, its turn then
	;about x, (qx qw) of its own
	(defq l (* (:xyz position) (:xyz size)) q0 (vec4 (:z own) 0.0 0.0 (:w own))
		stood (+ (:xyz start) (quat-turn q0 l)) n0 (quat-turn q0 normal))
	;one moved further than a shake takes it has its lights out, as
	;(vessel-moved), ./vessel.shader. Along it from where its section starts, its number one more than the
	;section's, but on a face across the ring, a bulkhead, up it
	(defq kind (if (> (:w position) 1.5) (- (:w position) 2.0) (hull-kind n0 (:w size))) moved (if (> (length (- (:xyz at) (:xyz start))) 0.11) 0.25 0.0))
	(setq marks (vec3 (if (> (abs (:x n0)) 0.9) (:y stood) (* (- (/ (:x stood) ring_out) (* (- (:w at) 1.0) ring_arc)) ring_mid))
		(hull-round stood n0 (:x own) (:y own) hull_mid hull_cut hull_step) (+ kind moved)))
	;a face inside by where it is on its leaf
	(if (kind-from kind +face_leaf_first)
		(setq marks (vec3 (if (> (abs (:x normal)) 0.9) (:z l) (:x l)) (if (< (abs (:y normal)) 0.9) (:y l) (:z l)) (+ kind moved))))
	;where it is in the frame, then bent round onto the ring, and the ways
	;out from the axis and round it there
	(defq p (- (+ (:xyz at) (quat-turn turn l)) (vec3 0.0 drop 0.0)) a (+ ring_angle (if (> ring_flat 0.5) 0.0 (/ (:x p) ring_out)))
		out (ring_away ring_x ring_y a) round (ring_round ring_x ring_y a))
	(setq place (if (> ring_flat 0.5) p (ring_place ring_x ring_y ring_z p a ring_out)))
	;its normal and the way along its panels, from the frame's ways, round,
	;in toward the axis and along it
	(defq n (quat-turn turn (/ normal (max (:xyz size) (vec3 0.0001)))))
	(setq facing (* round (:x n)))
	(setq facing (- facing (* out (:y n))))
	(setq facing (normalize (+ facing (* ring_z (:z n)))))
	;round the ring, but on an end, which faces that way, any way across it
	(setq n (quat-turn turn (if (> (abs (:x normal)) 0.9) (vec3 0.0 0.0 1.0) (vec3 1.0 0.0 0.0))))
	(setq way (* round (:x n)))
	(setq way (- way (* out (:y n))))
	(setq way (+ way (* ring_z (:z n))))
	(setq sun_at (:xyz (* sun_lens (sun-place place facing sun_push)))
		close_at (:xyz (* close_lens (sun-place place facing close_push))))
	(* lens (vec4 place 1.0)))
