;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a metallic paint under a clear coat, a car's, a machine's, for a pixel
; shader to import: what the coat gives back over the paint, (coat-seen),
; the world mirrored in it, more as it is seen edge on, the sun's glint,
; a broader glow of the paint's own colour round it, and flakes of the
; metal that catch the sun, lost far off. The paint itself, lit as all
; else is, is the app's, about three quarters of its colour.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the clear coat's glint, how tight and how bright, and the paint's own
;glow round it; how few flakes catch the sun and how bright
(defconst coat_tight 400.0 coat_bright 6.0 coat_glow_tight 24.0 coat_glow_bright 0.7
	coat_flake_few 18.0 coat_flake_bright 2.5)

;how much a coat mirrors, on how square to it the eye is, 1 to 0 edge on
(defun coat-edge :float (:float on)
	(+ 0.04 (* 0.96 (pow (- 1.0 on) 5.0))))

;what the coat gives over a paint: seen what it mirrors, edge how much,
;(coat-edge), toward how near the sun's own mirror the eye is, glinted how
;much of the sun reaches it, at where it is on the thing painted, in
;flakes, so fine, and near how much of them is seen, 1 to 0 far off
(defun coat-seen :vec3 (:vec3 paint daylight seen at :float edge toward glinted near)
	(defq sparkle (pow (noise3 at) coat_flake_few))
	(+ (* seen edge)
		(* daylight (* glinted (pow toward coat_tight) coat_bright))
		(* paint daylight (* glinted (pow toward coat_glow_tight) coat_glow_bright))
		(* paint daylight (* glinted near sparkle coat_flake_bright))))
