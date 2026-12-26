;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid in the light's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a corner of a bone as
; ./droid_vertex.shader has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(definput :mat4 sun_lens)

(defattr :vec3 position normal mark spare)
(definstance :vec4 stands turn)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (vec4 (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (:y position) (* (:z position) (:w stands))))) 1.0)))
	(setq sun_depth (:z at))
	at)
