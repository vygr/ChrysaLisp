;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the pieces of a live building, a vertex shader, for
; building_lit.shader.
;
; A box a unit across, (wreck-box-mesh), drawn as each piece, its
; instances, (definstance): where its middle is and the building's hash,
; how it is turned, a quaternion, x y z w, its size along each of its
; ways and its kind, and where its front starts on the face it was of,
; along and up, and which bay and storey. A face is marked in metres
; across it from there, so a wall's courses run on across the pieces it
; broke into, and a pane's or a door's across it, 0 to 1, of its bay and
; storey.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")
(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/armour/kinds.inc")

;its depth reversed, (view-lens) :reversed
(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)
(definput :mat4 sun_lens near_lens close_lens)

;a corner of the box, its normal, where it is across its face, 0 to 1,
;and the box's ways that are across it and up it
(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 across)
(defattr :vec3 way_u way_v)
(definstance :vec4 at turn dims off)

(defvarying :vec3 place facing sun_at near_at close_at)
;where it is as it stood, so a pattern on it moves and turns with it
(defvarying :vec3 stood)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq world (+ (:xyz at) (quat-turn turn (* (:xyz position) (:xyz dims)))) n (quat-turn turn normal)
		k (:w dims) along (+ (:x off) (* (:x across) (dot (:xyz dims) way_u)))
		high (+ (:y off) (* (:y across) (dot (:xyz dims) way_v))))
	;a window's or a door's marks are its bay and storey, the rest metres
	(if (kind-from k +skin_window_first)
		(if (kind-to k +skin_window_last)
			(setq along (+ (:z off) (* (:x across) +pane_across)) high (+ (:w off) (* (:y across) +pane_across)))))
	(setq place world stood world facing n marks (vec4 k along high (:w at)) apart 0.0 far (length (- world eye))
		sun_at (:xyz (* sun_lens (vec4 world 1.0)))
		near_at (:xyz (* near_lens (vec4 world 1.0)))
		close_at (:xyz (* close_lens (vec4 world 1.0))))
	(* lens (vec4 world 1.0)))
