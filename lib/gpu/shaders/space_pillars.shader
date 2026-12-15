;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, where the Pillars are on the sky and how much of a way they
; are, for a pixel shader to import: space_sky_bake.shader lays them on the
; sky's map so. No textures, the importer's are its own.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;where a way toward the Pillars is on them, across and up on the flat of
;them a distance of 1 away, as a fraction of how far they reach, their
;edge at 1: at their way, at, their across and up, and their size
(defun pillars-xy :vec2 (:vec3 d at across up :vec2 size)
	(defq toward (dot d at))
	(vec2 (/ (dot d across) (* toward (:x size))) (/ (dot d up) (* toward (:y size)))))

;how much of a way the Pillars are, at xy on them: all of it within, none
;from three quarters of the way out to their edge, their edge uneven
(defun pillars-seen :float (:vec3 d :vec2 xy)
	(defq out (+ (max (abs (:x xy)) (abs (:y xy))) (* 0.16 (- (noise3 (* d 7.0)) 0.5))))
	(- 1.0 (ease 0.72 0.97 out)))
