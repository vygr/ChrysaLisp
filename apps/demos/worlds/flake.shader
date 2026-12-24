;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a flake of the snow that flies in a globe, a pixel shader for
; ./flake_vertex.shader: six arms, soft at their ends.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defseen)

;the light there is, and how much there is of it
(definput :vec3 sun_light sky_light)
(definput :float cover lit_up)

(defvarying :vec2 on)
(defvarying :float strong)

(defun main :vec4 (:vec2 frag)
	(defq far (length on) arm (abs (cos (* 3.0 (atan2 (:y on) (:x on))))) edge (- (mix 0.5 1.0 (* arm arm)) far))
	(vec4 (min (* lit_up (+ (* 1.1 sky_light) (* 0.75 sun_light) (vec3 0.08 0.09 0.12))) (vec3 1.0)) (* cover strong 0.95 (ease 0.0 0.3 edge))))
