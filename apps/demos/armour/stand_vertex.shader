;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, what still stands of a live building far off, a vertex
; shader, for building_lit.shader.
;
; A box a unit across, (wreck-box-mesh), drawn as each part standing,
; its instances, (definstance): where its middle is and the building's
; hash, its size and its mass's kind, its mass's least corner, x z and
; its foot, and the height of a storey, and the width of its bays along
; x and along z. Its walls are marked as the mass's far off are,
; buildings.inc's (box-faces), by bays along from its corner and
; storeys up from its foot, so the shader paints its windows where they
; stood; its top and its bottom a roof's, in metres.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;its depth reversed, (view-lens) :reversed
(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)
(definput :mat4 sun_lens near_lens close_lens)
(definput :float sun_push 0.0)
(definput :float near_push 0.0)
(definput :float close_push 0.0)

;a corner of the box, its normal, where it is across its face, 0 to 1,
;and the box's ways that are across it and up it
(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 across)
(defattr :vec3 way_u way_v)
(definstance :vec4 at dims grid bays)

(defvarying :vec3 place facing sun_at near_at close_at)
;where it is as it stood, so a pattern on it moves and turns with it
(defvarying :vec3 stood)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (* (:xyz position) (:xyz dims))) n normal k (:w dims)
		u (/ (- (:x world) (:x grid)) (:x bays)) v (/ (- (:y world) (:z grid)) (:w grid)))
	(if (> (abs (:x n)) 0.5) (setq u (/ (- (:z world) (:y grid)) (:y bays))))
	;its top and bottom a roof
	(if (> (abs (:y n)) 0.5) (setq k 16.0 u (:x world) v (:z world)))
	(setq place world stood world facing n marks (vec4 k u v (:w at)) apart 0.0 far (length (- world eye))
		sun_at (:xyz (* sun_lens (vec4 (+ world (* n sun_push)) 1.0)))
		near_at (:xyz (* near_lens (vec4 (+ world (* n near_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ world (* n close_push)) 1.0))))
	(* lens (vec4 world 1.0)))
