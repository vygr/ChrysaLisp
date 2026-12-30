;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, what a place gives back of a light, a lamp's or the craft's own,
; and how much of its own a thing has that is on only by night,
; and how big a sheet laid by the world is, ./lit.shader
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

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
