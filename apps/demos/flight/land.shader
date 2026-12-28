;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The land of the flight, functions for a shader to import. How
; high the ground is at a place, rolling hills of noise at a few
; sizes, a big one and smaller ones laid over it, and water where it
; goes down under the water's level. No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;how high the water is, and how big the hills are and how high
(defconst water -4.0 hill_size 0.009 hill_height 95.0 hill_floor -20.0)

;how high the ground is at a place, across and along: the noise to a
;power, so the low land stays low and the high is lifted into peaks
(defun ground :float (:vec2 p)
	(+ hill_floor (* hill_height (pow (fbm2 (* p hill_size)) 1.6))))
