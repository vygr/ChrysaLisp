;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, the trench and the station's face, a vertex shader, for
; trench_lit.shader.
;
; A chunk's corners as ring.inc makes them: where it is, 1, its normal,
; and its marks, how far along the ring, how far round the section and
; its kind. The pixel shader is handed where it is, its normal and its
; marks, how far it is from the eye, and where it is in the sun's map.
; All of it moved by shift, a building as it falls, else none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")

(definput :mat4 lens)
(definput :vec3 eye)
;the sun's view, lib/gpu/sun.inc, and how far out from a face, along its
;normal, the map is looked up, so a face slanted along the light does not
;fall into its own place in the map
(definput :mat4 sun_lens)
(definput :float sun_push 0.0)
(definput :vec3 shift)

(defattr :vec4 position)
(defattr :vec3 normal mark)

(defvarying :vec3 place facing marks sun_at)
(defvarying :float far)

(defun main :vec4 ()
	(defq at (+ (:xyz position) shift))
	(setq place at facing normal marks mark far (length (- at eye))
		sun_at (:xyz (* sun_lens (sun-place at normal sun_push))))
	(* lens (vec4 at 1.0)))
