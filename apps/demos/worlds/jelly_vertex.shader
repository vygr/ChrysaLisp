;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a level with walls of jelly, a vertex shader for ./jelly.shader:
; as ./level_vertex.shader, but a wall stands on its foot and all over that
; goes to and fro, the more the higher it is. All of them lean as the box
; does, and shake after, and a knock goes out from where it was as a ring.
; Every corner goes by where it is and nothing else, so what meets at one
; stays together. Steel does not shake, nor the frame. A thing that is on
; top of a wall goes as that does so high up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sun_place.shader")
(import "lib/gpu/shaders/kind.shader")
(import "./marks.inc")

(definput :mat4 model lens sun_lens)
(definput :float sun_push)
;how far the tops lean, east and south, cells, and how long since the last
;knock, seconds; and that, where it was, east and south, and which way and
;how hard it went
(definput :vec4 wobble jolt)
;how high on a wall what is drawn rides, 0 what is not on one
(definput :float rides)

(defattr :vec3 position normal mark)

(defvarying :vec3 place facing local skin sun_at)

;how high a wall is, how far its top goes at the hardest knock, how fast the
;ring of that goes out, cells a second, and shakes, and how soon it is gone,
;by the time and by how far it is
(defconst tall 0.5 hardest 0.34 goes 5.0 shakes 24.0 calms 3.2 fades 0.55)

(defun main :vec4 ()
	(defq at (* model (vec4 position 1.0)) lean (vec2 0.0))
	(setq place (:xyz at) local position skin mark
		facing (:xyz (* model (vec4 normal 0.0)))
		;its shade is that of a wall that stands straight
		sun_at (:xyz (* sun_lens (sun-place place (normalize facing) sun_push))))
	(when (or (> rides 0.0) (is-kind (:x mark) +skin_wall))
		(defq up (max (/ (if (> rides 0.0) rides (:y position)) tall) 0.0) far (length (- (:xz at) (:xy jolt))) late (- (:z wobble) (/ far goes)))
		(setq lean (* (:xy wobble) (+ 1.0 (* 0.35 (sin (+ (* 2.3 (:x at)) (* 1.7 (:z at))))))))
		(if (> late 0.0)
			(setq lean (+ lean (* (:zw jolt) hardest (sin (* shakes late)) (exp (- (+ (* calms late) (* fades far))))))))
		(setq lean (* lean up (+ 0.4 (* 0.6 up))))
		;what leans is a little less high
		(setq at (+ at (vec4 (:x lean) (* -1.2 up (dot lean lean)) (:y lean) 0.0)) place (:xyz at)
			facing (- facing (vec3 0.0 (* 1.6 (dot lean (:xz facing))) 0.0))))
	(* lens at))
