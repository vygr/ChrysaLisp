;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, where a leaf of the ring's sections is, ./section.inc, for
; ./section_vertex.shader that draws it and ./section_sun.shader that
; draws it into the maps of the shade: the ring's frame, laid out flat, x round
; it at its outer face from where the first section starts, y in toward
; the axis, z along it, bent back round onto the ring as it turns now,
; as (section-world) does.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;Each given the ring's frame in the world, across, along and up its axis,
;x y z, and where on it: how far round from x now, radians

(defun ring_away :vec3 (:vec3 x y :float a)
	;the way out from the axis there
	(defq out (* x (cos a)))
	(+ out (* y (sin a))))

(defun ring_round :vec3 (:vec3 x y :float a)
	;the way round the ring there
	(defq round (* y (cos a)))
	(- round (* x (sin a))))

(defun ring_place :vec3 (:vec3 x y z p :float a radius)
	;a place p of the frame in the world, the ring's outer face so far out
	(defq place (* (ring_away x y a) (- radius (:y p))))
	(+ place (* z (:z p))))
