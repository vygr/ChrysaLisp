;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, the room a wooden box is in, a pixel shader for
; lib/gpu/shaders/sky_vertex.shader: what is seen past the box and its
; table, which is only ever in the ball. A warm room, its ceiling, its
; window and the lamp over the table; by the dark world's light a cold
; one, its window full of night.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the eye's ways and half how much it sees, in the room, up its y
(definput :vec3 forward right up)
(definput :vec2 spread)
;the way to the light, in the room, its colour, and how dark the world is
(definput :vec3 sun_room sun_light)
(definput :float dark lit_up)

(defvarying :vec2 screen)

;a pane of a window, from lo to hi, its edges soft
(defun pane :float (:vec2 p lo hi)
	(* (ease (- (:x lo) 0.01) (+ (:x lo) 0.01) (:x p)) (- 1.0 (ease (- (:x hi) 0.01) (+ (:x hi) 0.01) (:x p)))
		(ease (- (:y lo) 0.01) (+ (:y lo) 0.01) (:y p)) (- 1.0 (ease (- (:y hi) 0.01) (+ (:y hi) 0.01) (:y p)))))

(defun main :vec4 (:vec2 frag)
	(defq d (normalize (+ forward (* right (* (:x screen) (:x spread))) (* up (* (:y screen) (:y spread)))))
		high (clamp (:y d) 0.0 1.0)
		wall (mix (vec3 0.30 0.19 0.12) (vec3 0.05 0.06 0.11) dark) top (mix (vec3 0.62 0.52 0.40) (vec3 0.10 0.12 0.20) dark)
		colour (mix wall top (ease 0.25 0.75 high))
		;the window, four panes in the north wall
		w (vec2 (/ (:x d) (max (neg (:z d)) 0.001)) (/ (:y d) (max (neg (:z d)) 0.001))))
	(if (< (:z d) 0.0)
		(setq colour (+ colour (* (mix (vec3 0.95 1.05 1.2) (vec3 0.16 0.24 0.5) dark)
			(+ (pane w (vec2 -0.62 0.42) (vec2 -0.03 0.86)) (pane w (vec2 0.03 0.42) (vec2 0.62 0.86))
				(pane w (vec2 -0.62 0.92) (vec2 -0.03 1.36)) (pane w (vec2 0.03 0.92) (vec2 0.62 1.36)))))))
	;the lamp, its shade and the light round it
	(defq to (max (dot d sun_room) 0.0))
	(setq colour (+ colour (* sun_light (+ (* 1.6 (ease 0.975 0.985 to)) (* 0.22 (pow to 12.0))))))
	(vec4 (min (* colour lit_up) (vec3 1.0)) 1.0))
