;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The droid in the light's map, a vertex shader, for
; lib/gpu/shaders/sun_depth.shader, lib/gpu/sun.inc: a corner of a bone as
; ./droid_vertex.shader has it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")

(definput :mat4 sun_lens)

(defattr :vec3 position normal mark spare)
(definstance :vec4 stands turn)
;not used here, an instance is the same for both
(definstance :vec4 by_lamp0 by_lamp1 by_lamp2 by_lamp3)
(definstance :vec3 by_tone0 by_tone1 by_tone2 by_tone3)
(definstance :vec3 by_coat)
(definstance :vec4 by_eye)

(defvarying :float sun_depth)

(defun main :vec4 ()
	(defq at (* sun_lens (vec4 (+ (:xyz stands) (quat-turn turn (vec3 (:x position) (:y position) (* (:z position) (:w stands))))) 1.0)))
	(setq sun_depth (:z at))
	at)
