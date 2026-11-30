;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A rock, a field of lib/math/surface.inc made a mesh by (Mesh-iso) at 0.
; A ball squashed along its three axes, its radius each way of the noise
; of that way, at two sizes, and ridged noise over that, sharp crests and
; not lumps; cut by planes, flat faces broken off it meeting at edges, as
; a chunk split from something bigger is; and with bites out of it where
; balls are taken away, craters, pits. Its noise is the shaders' own,
; native, lib/gpu/shaders/noise.shader, so a shader that roughens it
; close to is of the same noise. Space's rocks and Water's boulders.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./surface.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/vp.inc")

;module
(env-push)

;its ridges, the scale of their noise and their height; its lumps, how
;far out they are if not said and the scales of their big and small noise
(defq +rock_ridge_scale (n2d 3.1) +rock_ridge_height (n2d 0.12) +rock_mid (n2d 0.55)
	+rock_big (n2d 1.7) +rock_small (n2d 4.3) +rock_tiny (/ +double_1 (n2d 1000000)))

(defclass Iso-rock (size seed squash cuts bites &optional mid) (Iso-field size)
	; (Iso-rock size seed squash cuts bites [mid]) -> iso
	;a field of size cubed samples of a rock: seed where in the noise its
	;lumps are, a doubles, squash its three axes, (x y z), cuts a list of
	;(x y z d) of the planes it is broken by, each a way out and how far,
	;(iso-way), bites a list of (x y z r) of the balls taken out of it, and
	;mid how far out its lumps are, 0.55 if not said
	(def this :seed seed :squash squash :cuts cuts :bites bites :mid (ifn mid +rock_mid)
		:noise (shader-vp-func (shader-load "lib/gpu/shaders/noise.shader") 'noise3))

	(defmethod :field (px py pz)
		; (. iso :field x y z) -> double
		(raise :seed :squash :cuts :bites :mid :noise)
		(bind '(sx sy sz) squash)
		(defq qx (/ px sx) qy (/ py sy) qz (/ pz sz)
			r (sqrt (+ (* qx qx) (* qy qy) (* qz qz) +rock_tiny))
			;the way out from the middle, its lumps big and small
			way (nums-add (doubles (/ qx r) (/ qy r) (/ qz r)) seed)
			;and ridges, noise folded at its middle, sharp where it folds
			ridge (- +double_1 (abs (- (* +double_2 (noise (nums-scale way +rock_ridge_scale))) +double_1)))
			lumps (+ mid (* +double_1/4 (noise (nums-scale way +rock_big)))
				(* +double_1/10 (noise (nums-scale way +rock_small))) (* +rock_ridge_height ridge ridge))
			d (- r lumps))
		;each cut, all past a plane broken off
		(each (lambda ((nx ny nz cd))
				(setq d (max d (- (+ (* px nx) (* py ny) (* pz nz)) cd))))
			cuts)
		;each bite, a ball taken out
		(each (lambda ((bx by bz br))
				(defq ex (- px bx) ey (- py by) ez (- pz bz))
				(setq d (max d (- br (sqrt (+ (* ex ex) (* ey ey) (* ez ez)))))))
			bites)
		d))

;module
(export-classes '(Iso-rock))
(env-pop)
