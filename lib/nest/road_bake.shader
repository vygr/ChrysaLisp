;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the sheet of a road's grain, a pixel shader for
; ./bake_sheets.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture: stones on patches, as Drive's tarmac has them, on +vox_road_big voxels,
; going on into itself every way. The slope of it each way is in the red
; and the green, a half where it is flat, and how light a stone is in the
; blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

(defvarying :vec2 screen)

;how many stones and how many patches of them are across it, how far a slope
;is measured, and how steep is all of what a byte can say
(defconst stones 64.0 patches 12.0 reach 0.002 steepest 90.0)

(defun rough :float (:vec2 at)
	(+ (round-noise (* at stones) (vec2 stones)) (* 0.7 (round-noise (* at patches) (vec2 patches)))
		(* 0.4 (round-noise (+ (* at 2.0 stones) 7.0) (vec2 (* 2.0 stones))))))

(defun main :vec4 (:vec2 frag)
	(defq at (* (+ screen 1.0) 0.5)
		slope (/ (vec2 (- (rough (+ at (vec2 reach 0.0))) (rough (- at (vec2 reach 0.0)))) (- (rough (+ at (vec2 0.0 reach))) (rough (- at (vec2 0.0 reach))))) (* 2.0 reach steepest))
		stone (round-noise (* at stones) (vec2 stones)) fleck (round-noise (+ (* at 2.0 stones) 7.0) (vec2 (* 2.0 stones))))
	(vec4 (clamp (+ 0.5 (* 0.5 slope)) 0.0 1.0) (clamp (+ 0.05 (* 0.45 stone) (* 0.25 fleck) (* 0.2 (round-noise (* at patches) (vec2 patches)))) 0.0 1.0) 1.0))
