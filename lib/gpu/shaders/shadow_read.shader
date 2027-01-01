;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What every map of the shade is read with, whichever it is, functions
; for ./shadow_slot.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far from the light, 0 to 1, a pixel of a map says, packed by
;./shadow_depth.shader
(defun shadow-far :float (:vec4 c)
	(- 1.0 (/ (+ (floor (+ (* (:x c) 255.0) 0.5)) (/ (+ (floor (+ (* (:y c) 255.0) 0.5)) (:z c)) 255.0)) 255.0)))

;how far in a place is on a map, 1 from a little in, as quickly as ease
;says, falling to 0 at its edge, 0 off it, and past its far face or so
;near the light that what casts there was laid flat on its near one
(defun shadow-in :float (:vec3 p :float ease)
	(if (or (< (:z p) 0.0125) (> (:z p) 1.0)) (return 0.0))
	(clamp (* ease (min (- 1.0 (abs (:x p))) (- 1.0 (abs (:y p))))) 0.0 1.0))

;a turn for the reads of a dither, by chance at each place, and on by a
;sixteenth of a round from each of four sub-frames to the next: they lie
;evenly round a ring, lib/gpu/sub_frames.inc, and this takes the one way
;across it that has them in a row, evenly spaced
(defun shadow-turn :float (:vec2 p)
	(+ (dot (jitter) (vec2 -0.2509 1.7562)) (* 6.2832 (fract (* 52.983 (fract (dot p (vec2 0.0671 0.0058))))))))
