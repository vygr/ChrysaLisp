;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what a place gives back of a light, a lamp's or the craft's own,
; and how much of its own a thing has that is on only by night,
; how big a sheet laid by the world is, and the ripples of water,
; ./lit.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./names.inc")

;what a place gives back of a light that comes to it from a way: its colour,
;the more it faces it, and a glint, the sharper the glossier it is
(defun given-back :vec3 (:vec3 dir s glance tone tint :float gloss)
	(+ (* tone (max (dot s dir) 0.0))
		(* tint (if (> gloss 0.5) (* gloss gloss 0.003 (pow (max (dot glance dir) 0.0) (pow 2.0 (+ 1.5 (* 0.4 gloss))))) 0.0))))

;how much of its light a thing has that is on only by night, 0 to 1, by how
;dark it is, 0 to 1, and a chance of its own: as it gets dark one comes on
;and then another, and by day none is
(defun woken :float (:float dark chance)
	(ease (* 0.7 chance) (+ 0.08 (* 0.7 chance)) dark))

;how far across a sheet of about so big is, by one way of a world that goes round so far that
;way, 0 if it does not: so many whole ones go round, and there is no jump in it at the side
(defun sheet-by :float (:float big round)
	(if (> round 0.0) (/ round (max 1.0 (floor (+ 0.5 (/ round big))))) big))

;the ripples of water, three ways they go, each by how many there are of it in a sheet's width
;along x and z, so that there are whole ones round a world, and how much they bend the way out;
;and how many of each go by in a turn of the clock, whole ones, the shorter they are the sooner
(defconst ripple_turn "6.28318531" ripple_big (float +vox_walls_big) ripple_one (vec2 5.0 2.0) ripple_two (vec2 -3.0 6.0) ripple_three (vec2 7.0 -6.0)
	ripple_go (vec3 5.0 6.0 7.0) ripple_deep 0.004)

(defun rippled :vec3 (:vec3 p :float clock)
	(defq at (* (:xz p) (/ ripple_turn ripple_big)) gone (* ripple_go (* ripple_turn clock))
		bend (+ (* ripple_one (cos (- (dot at ripple_one) (:x gone)))) (* ripple_two (cos (- (+ 1.0 (dot at ripple_two)) (:y gone))))
			(* 0.6 ripple_three (cos (- (+ 2.0 (dot at ripple_three)) (:z gone))))))
	(* ripple_deep (vec3 (:x bend) 0.0 (:y bend))))

;the way a ray goes on by, over a side that faces s, back at it, into what light is so much
;slower in, as a part of how slow it is where it comes from, and 1 with it, or -1 if none gets over
(defun bent-into :vec4 (:vec3 way s :float part)
	(defq c (abs (dot way s)) k (- 1.0 (* part part (- 1.0 (* c c)))))
	(if (< k 0.0) (return (vec4 way -1.0)))
	(vec4 (normalize (+ (* way part) (* s (- (* part c) (sqrt k))))) 1.0))
