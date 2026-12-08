;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space, a rock, a vertex shader, for rock_lit.shader.
;
; A vertex where it is on the rock and its normal, rock.inc, and its
; place and normal on the rock a level of detail coarser,
; lib/mesh/morph.inc, brought as far to them as morph says, so the rock
; is the coarser's shape by where that takes its place and none pops;
; placed by the rock's matrix, how it is turned, how big and where, and
; then by that of the view. Where it is on the rock itself is handed on, for
; what is drawn on it to stay put on it as it turns; and what is the
; rock's own, the same over all of it, so the pixel shader's inputs are
; the same for all rocks and are packed the once a frame.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the rock in the world and how the world is seen; where it is seen
;from, where on the moon's map the rock is, and the lamp lighting it; how
;big it is, and how far it is brought to the coarser shape
(definput :mat4 model lens)
(definput :vec3 eye rock_patch rock_lamp_at rock_lamp)
(definput :float rock_bulk)
(definput :float morph 0.0)

(defattr :vec4 position)
(defattr :vec3 normal coarse coarse_normal)

(defvarying :vec3 place facing local patch buoy_at buoy_light)
(defvarying :float far bulk)

(defun main :vec4 ()
	(defq p (mix (:xyz position) coarse morph) at (* model (vec4 p 1.0)))
	(setq place (:xyz at) local p
		facing (:xyz (* model (vec4 (mix normal coarse_normal morph) 0.0)))
		far (length (- place eye))
		patch rock_patch bulk rock_bulk buoy_at rock_lamp_at buoy_light rock_lamp)
	(* lens at))
