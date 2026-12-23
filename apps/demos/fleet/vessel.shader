;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, where a leaf of a vessel is, ./vessel.inc: a shape a unit
; across, sized, turned about x as it stood in its section, tapered as
; its section is there, and that, as it stood, moved and turned as its
; instance is now, as one rigid thing. Of an instance: at where its
; corner is, tapered; size its size, across x by the mean of its scales;
; start where its corner stood in its section, not tapered, from the
; section's axis; own how far it was turned about x, where its section is
; along +way_check, and its scales, up and across, at each of its ends, two
; to a number, ./vessel.inc's (vessel-pack).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(defun vessel-scales :vec2 (:float packed)
	;the scales up and across of one number
	(defq up (floor (/ packed 4096.0)))
	(/ (vec2 up (- packed (* up 4096.0))) 2048.0))

(defun vessel-taper :vec3 (:vec3 p :float along :vec4 own)
	;a place in a section tapered, along how far along its leaf it is
	(vec3 (:x p) (* (:yz p) (mix (vessel-scales (:z own)) (vessel-scales (:w own)) along))))

(defun vessel-turn :vec4 (:vec4 own)
	;the turn of a leaf as it stood
	(vec4 (sin (* 0.5 (:x own))) 0.0 0.0 (cos (* 0.5 (:x own)))))

(defun vessel-size :vec3 (:vec3 size :vec4 own)
	;the size of a leaf not tapered
	(defq s (+ (vessel-scales (:z own)) (vessel-scales (:w own))))
	(/ size (vec3 1.0 (vec2 (* 0.25 (+ (:x s) (:y s)))))))

(defun vessel-place :vec3 (:vec3 position at start size :vec4 turn own)
	;where a corner of a leaf is in its vessel's frame
	(defq q (vessel-turn own) l (* position (vessel-size size own)) stood (+ start (quat-turn q l))
		from (vessel-taper start 0.0 own) to (vessel-taper stood (:x position) own)
		back (quat-turn (vec4 (- 0.0 (:x q)) 0.0 0.0 (:w q)) (- to from)))
	(+ at (quat-turn turn back)))

(defun vessel-moved :float (:vec3 at start :vec4 turn own)
	;has a leaf moved from where it stood, 1 or 0: by more than one only
	;shaken is, +shake_most each way, lib/wreck/wreck.inc, or its lights
	;would go out and come on again as it shakes; or turned at all, half
	;a degree, which one shaken never is, as the one number of where it
	;is may come back to what it was as what is loose goes round
	(defq off (- at (vessel-taper start 0.0 own)) sum (dot off (vec3 1.0 1.7 2.3)) q (vessel-turn own)
		;what of its turn is not that it stood at, its axis by half its sine
		spun (- (+ (* (:w q) (:xyz turn)) (cross (:xyz turn) (vec3 (:x q) 0.0 0.0))) (vec3 (* (:w turn) (:x q)) 0.0 0.0)))
	(if (or (> (abs (- sum (:y own))) 0.31) (> (length spun) 0.0045)) 1.0 0.0))
