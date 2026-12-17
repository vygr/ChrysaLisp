;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A rock, a field written as a shader, rock.shader, made a mesh by
; lib/mesh/field.inc where it is 0. A ball squashed along its three axes,
; its radius each way of the noise of that way, at two sizes, and ridged
; noise over that, sharp crests and not lumps; cut by planes, flat faces
; broken off it meeting at edges, as a chunk split from something bigger
; is; with bites out of it where balls are taken away, craters, pits; and
; chips, small chunks cracked out of its face, each what is past a plane
; and inside a ball, a flat broken face with a step round it. Its noise
; is the shaders' own, lib/gpu/shaders/noise.shader, so a shader that
; roughens it close to is of the same noise. Its numbers are given here,
; (rock-form), of whatever the app makes them of, a seed's picks. Space's
; rocks and Water's boulders.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./surface.inc")
(import "./field.inc")
(import "././gpu/shader.inc")
(import "././gpu/vp.inc")

;module
(env-push)

;how far out a rock's lumps are if not said
(defq +rock_mid (n2d 0.55))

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
	;corners, x y z 1 and the normal, as the shaders want them, the one
	;piece, (mesh-mainland), no speck of a part of it finer than the grid
	(bind '(vals bufs) (rock-form seed squash cuts bites mid chips))
	(mesh-mainland (field-corners (field-load "lib/mesh/rock.shader") size vals bufs)))

;module
(export-symbols '(rock-form rock-corners))
(env-pop)
