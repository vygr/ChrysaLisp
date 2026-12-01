;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water, a chunk of the reef, a vertex shader, for reef_lit.shader.
;
; A vertex where it is in its chunk, its normal and its light, the
; sun's and the sky's, chunk.inc, placed by where the chunk is nearest
; the eye, from the eye, and then by the view's turn: small numbers, so
; singles keep the depth exact anywhere round the world, the place the
; world's again for the pixel shader. A chunk is only moved, never
; turned, so its normals are the world's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(definput :mat4 model lens)
(definput :vec3 eye)

(defattr :vec4 position)
(defattr :vec3 normal)
(defattr :vec2 light)

(defvarying :vec3 place facing)
(defvarying :float far)
(defvarying :vec2 lit)

(defun main :vec4 ()
	(defq at (* model position))
	(setq place (+ (:xyz at) eye) facing normal far (length (:xyz at)) lit light)
	(* lens at))
