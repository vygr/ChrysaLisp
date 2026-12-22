;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a leaf of a section of the ring as what can be wrecked,
; ./section.inc, a vertex shader for ./station_lit.shader: a box of
; (section-leaf-mesh), a corner where it is, 1, and its normal, placed
; by its instance as lib/wreck/ keeps it, in the ring's frame laid out
; flat, then bent back round onto the ring as it turns now: x round it
; at its outer face from where the first section starts, y in toward
; the axis, z along it, as (section-world) does. Its panels laid in
; metres by where it stood and the way it faced, so they go with it as
; it is thrown, as the station's own section has them, ./station.inc:
; how far round its section at the ring's middle, how far round the hull
; from the edge of a side wall, (hull-round), and of the side walls' and
; ends' ports, or of plain hull, (hull-kind). Its instance's own, the
; half width and depth of the hull it is of, the ring's or its collar's,
; and its turn as it stood, about x, (qx qw).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(defreversed)

(definput :mat4 lens sun_lens close_lens)
(definput :float sun_push 0.0)
(definput :float close_push 0.0)
;the ring's frame in the world, across, along and up its axis, how far
;it has turned now, the radius of its outer face, the radius its panels
;are laid at and the angle a section spans
(definput :vec3 ring_x ring_y ring_z)
(definput :float ring_angle ring_out ring_mid ring_arc)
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

(defun panel-on :float (:float r)
	;how far round the next whole hull panel starts, from r on
	(* hull_step (- 0.0 (floor (/ (- 0.0 r) hull_step)))))

(defun hull-round :float (:vec3 s n :float w h)
	;how far round the hull from the edge of a side wall a place s is on a
	;face of the normal n, of a hull so wide and deep, as the station's
	;section is marked: up the +z wall from its chamfer, down the -z wall
	;from its own, round the outer and inner faces and their chamfers on
	;from the walls before them; an end across it
	(defq c hull_cut q (* hull_cut "1.4142135") e (* 2.0 (- h c)) f (* 2.0 (- w c))
		lo (- hull_mid h) hi (+ hull_mid h) y (:y s) z (:z s)
		;where each face of plain hull starts, from the next whole panel
		;round on, hull_step, as ./station.inc's (station-round) lays them
		c1 (panel-on e) f1 (panel-on (+ c1 q)) c2 (panel-on (+ f1 f))
		c3 (panel-on (+ c2 q e)) f2 (panel-on (+ c3 q)) c4 (panel-on (+ f2 f)))
	(cond
		((> (abs (:x n)) 0.9) (- 0.0 z))
		((< (:z n) -0.9) (- (- hi c) y))
		((> (:z n) 0.9) (- y (+ lo c)))
		((< (:y n) -0.9) (+ f1 (- w c) z))
		((> (:y n) 0.9) (- (+ f2 (- w c)) z))
		((< (:y n) 0.0)
			(if (< (:z n) 0.0) (+ c1 (* (- (+ lo c) y) "1.4142135")) (+ c2 (* (- y lo) "1.4142135"))))
		((> (:z n) 0.0) (+ c3 (* (- y (- hi c)) "1.4142135")))
		(:t (+ c4 (* (- hi y) "1.4142135")))))

(defun hull-kind :float (:vec3 n :float kind)
	;a panel of the side walls ports on its faces across the axis, the
	;rest plain hull, its edges and the bulkheads; main puts a moved
	;piece's ports out, a quarter over it, ./station_lit.shader
	(if (and (> kind 0.5) (> (abs (:z n)) 0.9)) 1.0 0.0))

(defun main :vec4 ()
	;its panels by where it stood and the way it faced, its turn then
	;about x, (qx qw) of its own
	(defq l (* (:xyz position) (:xyz size)) q0 (vec4 (:z own) 0.0 0.0 (:w own))
		stood (+ (:xyz start) (quat-turn q0 l)) n0 (quat-turn q0 normal))
	;along it from where its section starts, its number one more than the
	;section's, so its far end is as far along as the station has it
	;along, but on a face across the ring, a bulkhead, up it
	(setq marks (vec3 (if (> (abs (:x n0)) 0.9) (:y stood) (* (- (/ (:x stood) ring_out) (* (- (:w at) 1.0) ring_arc)) ring_mid))
		(hull-round stood n0 (:x own) (:y own)) (+ (hull-kind n0 (:w size)) (if (> (length (- (:xyz at) (:xyz start))) 0.05) 0.25 0.0))))
	;where it is in the frame, then bent round onto the ring: out from the
	;axis and round it where it is now
	(defq p (- (+ (:xyz at) (quat-turn turn l)) (vec3 0.0 drop 0.0))
		a (+ ring_angle (/ (:x p) ring_out)) c (cos a) s (sin a) out (* ring_x c) round (* ring_y c))
	(setq out (+ out (* ring_y s)) round (- round (* ring_x s)))
	(setq place (* out (- ring_out (:y p))))
	(setq place (+ place (* ring_z (:z p))))
	;its normal and the way along its panels, from the frame's ways, round,
	;in toward the axis and along it
	(defq n (quat-turn turn (/ normal (max (:xyz size) (vec3 0.0001)))))
	(setq facing (* round (:x n)))
	(setq facing (- facing (* out (:y n))))
	(setq facing (normalize (+ facing (* ring_z (:z n)))))
	;round the ring, but on an end, which faces that way, any way across
	;it, as the station's own ends have
	(setq n (quat-turn turn (if (> (abs (:x normal)) 0.9) (vec3 0.0 0.0 1.0) (vec3 1.0 0.0 0.0))))
	(setq way (* round (:x n)))
	(setq way (- way (* out (:y n))))
	(setq way (+ way (* ring_z (:z n))))
	(setq sun_at (:xyz (* sun_lens (vec4 (+ place (* facing sun_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ place (* facing close_push)) 1.0))))
	(* lens (vec4 place 1.0)))
