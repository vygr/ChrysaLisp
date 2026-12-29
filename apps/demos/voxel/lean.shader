;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, a way and how far off a surface is, as the 32 bits of a block,
; ./leans.shader: the way by where it goes through an eight sided solid,
; that laid flat as a square, 12 bits across and 12 down, then 8 bits of how
; far, +vox_off_most voxels in to as far out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./names.inc")

(defconst way_steps (float (- (<< 1 +vox_lean_y_at) 1)) off_steps (float +vox_byte))

;the half of the solid that is behind, folded out over the corners, and
;back again: the same for both
(defun lean-fold :vec2 (:vec2 v)
	(vec2 (* (- 1.0 (abs (:y v))) (if (< (:x v) 0.0) -1.0 1.0)) (* (- 1.0 (abs (:x v))) (if (< (:y v) 0.0) -1.0 1.0))))

(defun lean-pack :int (:vec3 way :float off)
	(defq v (/ way (+ (abs (:x way)) (abs (:y way)) (abs (:z way)))) flat (if (< (:z v) 0.0) (lean-fold (:xy v)) (:xy v))
		at (floor (+ (* (clamp (+ 0.5 (* 0.5 flat)) 0.0 1.0) way_steps) 0.5))
		far (floor (+ (* (clamp (+ 0.5 (/ (* 0.5 off) (float +vox_off_most))) 0.0 1.0) off_steps) 0.5)))
	(logior (int (:x at)) (<< (int (:y at)) +vox_lean_y_at) (<< (int far) +vox_lean_off_at)))

;the way, and how far off
(defconst way_low (- (<< 1 +vox_lean_y_at) 1))

(defun lean-unpack :vec4 (:int packed)
	(defq flat (- (* (/ (vec2 (float (logand packed way_low)) (float (logand (>> packed +vox_lean_y_at) way_low))) way_steps) 2.0) 1.0)
		z (- 1.0 (abs (:x flat)) (abs (:y flat))) at (if (< z 0.0) (lean-fold flat) flat))
	(vec4 (normalize (vec3 at z)) (* (- (* (/ (float (logand (>> packed +vox_lean_off_at) +vox_byte)) off_steps) 2.0) 1.0) (float +vox_off_most))))
