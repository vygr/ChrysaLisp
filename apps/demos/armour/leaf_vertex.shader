;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a leaf of a building, a shape of the library of leaves at
; unit size, leaves.inc, a vertex shader, for building_lit.shader.
;
; Its instance, (definstance): where its corner is and the building's
; hash, how it is turned, a quaternion, x y z w, its size and kind, its
; start on each of its ways, and its own start of each mark and its bay
; and storey. The shape is stretched to its size, its normals the other
; way, so it is lit as it is; its marks are made again in metres, not
; stretched, so a wall's courses are as wide on every leaf, and a
; pane's are its bay and storey and 0 to 1 across it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/armour/live.shader")
(import "apps/demos/armour/leaf.shader")

;its depth reversed, (view-lens) :reversed
(defreversed)

(definput :mat4 lens)
(definput :vec3 eye)
(definput :mat4 sun_lens near_lens close_lens)
(definput :float sun_push 0.0)
(definput :float near_push 0.0)
(definput :float close_push 0.0)
;how far it is brought to what stands far off, 0 near to 1, (leaf-morphed)
(definput :float morph 0.0)
;how far it has fallen, all of a draw as one, wreck.inc's (wreck-drop)
(definput :float drop 0.0)

;a corner of the shape, its normal, its kind or 0 for the instance's,
;and the codes of its marks, (leaf-codes)
(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec4 mark)
(defattr :float away)
(definstance :vec4 at turn size start own)

(defvarying :vec3 place facing sun_at near_at close_at)
;where it is as it stood, so a pattern on it moves and turns with it
(defvarying :vec3 stood)
(defvarying :vec4 marks)
(defvarying :float apart far)

(defun main :vec4 ()
	(defq l (leaf-morphed (:xyz position) (:xyz size) morph) p (* l (:xyz size)) world (- (+ (:xyz at) (quat-turn turn p)) (vec3 0.0 drop 0.0))
		n (normalize (quat-turn turn (/ normal (max (:xyz size) (vec3 0.0001)))))
		k (:x mark))
	(if (< k 0.5) (setq k (:w size)))
	(setq place world stood (+ (:xyz start) p) facing n apart away far (length (- world eye))
		marks (vec4 k (leaf-mark (:y mark) l p (:xyz start) (:x own) (:z own))
			(leaf-mark (:z mark) l p (:xyz start) (:y own) (:w own)) (:w at))
		sun_at (:xyz (* sun_lens (vec4 (+ world (* n sun_push)) 1.0)))
		near_at (:xyz (* near_lens (vec4 (+ world (* n near_push)) 1.0)))
		close_at (:xyz (* close_lens (vec4 (+ world (* n close_push)) 1.0))))
	(defq out (* lens (vec4 world 1.0)))
	;its faces hidden, (leaf-hide), each its bit in its vertices' places,
	;drawn nowhere
	(if (> (mod (floor (/ (:w start) (:w position))) 2.0) 0.5) (setq out (vec4 2.0 2.0 2.0 1.0)))
	out)
