;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A rock, a field of lib/mesh/surface.inc made a mesh by (Mesh-iso) at 0.
; A ball squashed along its three axes, its radius each way of the noise
; of that way, at two sizes, and ridged noise over that, sharp crests and
; not lumps; cut by planes, flat faces broken off it meeting at edges, as
; a chunk split from something bigger is; with bites out of it where
; balls are taken away, craters, pits; and chips, small chunks cracked out
; of its face, each what is past a plane and inside a ball, a flat broken
; face with a step round it. Its noise is the shaders' own,
; native, lib/gpu/shaders/noise.shader, so a shader that roughens it
; close to is of the same noise. Space's rocks and Water's boulders.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./surface.inc")
(import "./field.inc")
(import "././gpu/shader.inc")
(import "././gpu/vp.inc")

;module
(env-push)

;its ridges, the scale of their noise and their height; its lumps, how
;far out they are if not said and the scales of their big and small noise
(defq +rock_ridge_scale (n2d 3.1) +rock_ridge_height (n2d 0.12) +rock_mid (n2d 0.55)
	+rock_big (n2d 1.7) +rock_small (n2d 4.3) +rock_tiny (/ +double_1 (n2d 1000000)))

(defclass Iso-rock (size seed squash cuts bites &optional mid chips) (Iso-field size)
	; (Iso-rock size seed squash cuts bites [mid chips]) -> iso
	;a field of size cubed samples of a rock: seed where in the noise its
	;lumps are, a doubles, squash its three axes, (x y z), cuts a list of
	;(x y z d) of the planes it is broken by, each a way out and how far,
	;(iso-way), bites a list of (x y z r) of the balls taken out of it,
	;mid how far out its lumps are, 0.55 if not said, and chips a list of
	;(x y z r nx ny nz d) of the chunks cracked out of it, each a ball,
	;where and how big, and a plane, a way out and how far, what is past
	;the plane and in the ball taken away, none if not said
	(def this :seed seed :squash squash :cuts cuts :bites bites :mid (ifn mid +rock_mid) :chips (ifn chips '())
		:noise (shader-vp-func (shader-load "lib/gpu/shaders/noise.shader") 'noise3))

	(defmethod :field (px py pz)
		; (. iso :field x y z) -> double
		(raise :seed :squash :cuts :bites :mid :noise :chips)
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
		;each chip, what is past its plane and in its ball cracked out
		(each (lambda ((cx cy cz cr nx ny nz cd))
				(defq ex (- px cx) ey (- py cy) ez (- pz cz))
				(setq d (max d (min (- (+ (* px nx) (* py ny) (* pz nz)) cd)
					(- cr (sqrt (+ (* ex ex) (* ey ey) (* ez ez))))))))
			chips)
		d))

(defun rock-form (seed squash cuts bites &optional mid chips)
	; (rock-form seed squash cuts bites [mid chips]) -> (vals bufs)
	;a rock as its field has it, rock.shader, lib/mesh/field.inc, its
	;inputs and its buffers: seed where in the noise its lumps are, a
	;doubles, squash its three axes, (x y z), cuts a list of (x y z d) of
	;the planes it is broken by, each a way out and how far, (iso-way), no
	;more than 8, bites a list of (x y z r) of the balls taken out of it,
	;no more than 8, mid how far out its lumps are, 0.55 if not said, and
	;chips a list of (x y z r nx ny nz d) of the chunks cracked out of it,
	;each a ball, where and how big, and a plane, a way out and how far,
	;what is past the plane and in the ball taken away, no more than 16,
	;none if not said
	(defq chips (ifn chips '())
		flat_of (# (if (empty? %0) (floats +float_0)
			(nums-convert (apply (const cat) (map (# (apply (const doubles) %0)) %0)) (floats)))))
	(if (or (> (length cuts) 8) (> (length bites) 8) (> (length chips) 16))
		(throw "rock-form: more cuts, bites or chips than its field takes" (list (length cuts) (length bites) (length chips))))
	(list
		(list (list 'rock_seed seed) (list 'rock_squash (apply (const doubles) squash)) (list 'rock_mid (ifn mid +rock_mid))
			(list 'rock_cuts_n (length cuts)) (list 'rock_bites_n (length bites)) (list 'rock_chips_n (length chips)))
		(list (flat_of cuts) (flat_of bites) (flat_of chips))))

(defun rock-corners (size seed squash cuts bites &optional mid chips)
	; (rock-corners size seed squash cuts bites [mid chips]) -> floats
	;the mesh of a rock, (rock-form), at size samples each way: its
	;corners, x y z 1 and the normal, as the shaders want them
	(bind '(vals bufs) (rock-form seed squash cuts bites mid chips))
	(field-corners (field-load "lib/mesh/rock.shader") size vals bufs))

;module
(export-symbols '(rock-form rock-corners))
(export-classes '(Iso-rock))
(env-pop)
