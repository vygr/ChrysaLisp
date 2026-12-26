;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The light of lamps that stay, street lamps, floodlights, on a place. Each
; has a reach, past which there is none of it at all, so a mesh is lit by the
; four nearest it, as lib/gpu/lights.inc's (lamps-vals) gives them, however
; many there are, and one meets the next with no seam. The app's pixel shader
; has the inputs, an imported file having none:
;
;	(definput :vec4 lamp0 lamp1 lamp2 lamp3)
;	(definput :vec3 tone0 tone1 tone2 tone3)
;	(definput :float lamps_on)
;	...
;	(if (> lamps_on 0.0) (setq all (+ all (* lamps_on
;		(lamps-four lamp0 lamp1 lamp2 lamp3 tone0 tone1 tone2 tone3 place n)))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the light of a lamp, where it is and how far it reaches, 0 none, of a colour
;that is as bright as it is right under it, a metre off, on a place of its
;normal: it shines down, and a little out sideways
(defun lamp-one :vec3 (:vec4 l :vec3 tone p n)
	(defq v (- (:xyz l) p) dd (dot v v) left (- 1.0 (/ dd (max (* (:w l) (:w l)) 0.001))))
	(if (<= left 0.0) (return (vec3 0.0)))
	(defq to (/ v (sqrt (max dd 0.0001))))
	(* tone (* left left (/ 5.0 (+ 4.0 dd)) (clamp (+ 0.2 (* 1.6 (:y to))) 0.0 1.0) (+ (* 0.92 (max (dot n to) 0.0)) 0.08))))

;the light of four
(defun lamps-four :vec3 (:vec4 a b c d :vec3 tone_a tone_b tone_c tone_d p n)
	(+ (lamp-one a tone_a p n) (lamp-one b tone_b p n) (lamp-one c tone_c p n) (lamp-one d tone_d p n)))
