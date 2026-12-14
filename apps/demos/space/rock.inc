;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Space's rocks, the shapes they are and the farm that makes them.
;
; A rock is the rock of lib/mesh/rock.inc, a field written as a shader,
; run over its whole grid in native code and marched, lib/mesh/field.inc,
; its corners as the shaders want them, lit smooth by the field's slope,
; all its numbers of its seed: lumps, ridges, the planes it is broken by
; and its craters. The buoy and the missile are Iso-fields of
; lib/mesh/surface.inc, their parts run together. The app gives a child of its farm a
; rock to make, its number and the numbers it is made of, and the child
; sends back the mesh. A rock is made at three levels of detail, many
; samples each way close to and few far off, where it is fogged into the
; sky, each with its place and normal on the level coarser,
; lib/mesh/morph.inc, so one becomes the next as it goes further off and
; none pops; what makes it rough closer still is its shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/mesh/rock.inc")
(import "lib/mesh/mesh.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/vp.inc")

;a rock for a child to make, its number, its level of detail, and the
;form that makes it
(structure +rock +job_size
	(uint num level)
	(offset command))

;its answer, its shape in the world, (bake-of), +bake_bytes of it, then
;the mesh as the shaders want it
(structure +rock_reply +job_reply_size
	(uint num level)
	(offset data))

;how many levels of detail a rock has, 0 the finest
(defq +rock_levels 3)

;module
(env-push)

;the numbers of the shapes: how many samples across a rock's field is at
;each level of detail, the finest fine enough for its chips; how far apart in the noise rocks' lumps are;
;how a rock is squashed, the least of its x and z and their spread and the
;spread of its y; how far out its bites are and
;their least size, and how far out its cuts are and their spread; its
;chips, how many, how far out, of its squashed size, their least size
;and spread, how far their face is tilted off the way out, and how deep
;they go at least and the spread. The
;buoy: how far down its float is and its size, its ring's thickness, its
;mast's thickness, middle and half height, where its lamp is and its size,
;and how they are run together. The missile: its radius and half length,
;where its nose starts and how long it is, the square of its radius over
;the nose's, where its tail is and its half length, the span of its fins
;and how they are run on
(defq +rock_sizes ''(64 32 16) +lumps_spread (n2d 50)
	+squash_x_least (n2d 0.75) +squash_z_least (n2d 0.7) +squash_spread (n2d 0.4)
	+squash_y_spread (n2d 0.35) +bite_out (n2d 0.85) +bite_least (n2d 0.15) +cut_least (n2d 0.32)
	+cut_spread (n2d 0.28) +chips 6 +chip_out (n2d 0.62) +chip_least (n2d 0.1) +chip_spread (n2d 0.12)
	+chip_tilt (n2d 0.6) +chip_deep_least (n2d 0.04) +chip_deep_spread (n2d 0.06) +buoy_drop (n2d 0.3) +buoy_float (n2d 0.42) +buoy_ring (n2d 0.08)
	+buoy_mast (n2d 0.06) +buoy_mast_mid (n2d 0.35) +buoy_mast_half (n2d 0.3)
	+buoy_lamp_at (n2d 0.72) +buoy_lamp (n2d 0.16) +buoy_ring_blend (n2d 0.06)
	+buoy_mast_blend (n2d 0.08) +missile_radius (n2d 0.16) +missile_half (n2d 0.55)
	+nose_at (n2d 0.35) +nose_long (n2d 0.55) +nose_r2 (n2d 0.0256) +tail_at (n2d 0.6)
	+tail_half (n2d 0.16) +fin_span (n2d 0.4) +fin_blend (n2d 0.03))

(defun rock-seeded (seed level)
	; (rock-seeded seed level) -> floats
	;the mesh of a rock, its corners as the shaders want them, lit smooth
	;by its field's own slope, all its numbers of its seed: where in the noise its
	;lumps are, its three axes squashed, four planes it is broken by, two
	;bites out of it at its surface, each a ball of its own size, and its
	;chips, each a ball at its squashed surface and a face across it,
	;tilted off the way out, so much taken off it; level its level of detail
	(defq picks (iso-picks seed (+ 26 (* +chips 6)))
		lumps_at (doubles (* (first picks) +lumps_spread) (* (second picks) +lumps_spread)
			(* (third picks) +lumps_spread))
		squash (list (+ +squash_x_least (* (elem-get picks 3) +squash_spread))
			(+ +double_1/2 (* (elem-get picks 4) +squash_y_spread))
			(+ +squash_z_least (* (elem-get picks 5) +squash_spread)))
		bites (map (lambda (at)
				(push (iso-way (elem-get picks at) (elem-get picks (inc at)) +bite_out)
					(+ +bite_least (* (elem-get picks (+ at 2)) +double_1/5))))
			'(6 9))
		cuts (map (lambda (at)
				(push (iso-way (elem-get picks at) (elem-get picks (inc at)))
					(+ +cut_least (* (elem-get picks (+ at 2)) +cut_spread))))
			'(12 15 18 21))
		chips (map! (lambda ()
				(defq at (+ 26 (* (!) 6))
					way (apply (const doubles) (iso-way (elem-get picks at) (elem-get picks (inc at))))
					face (nums-add way (apply (const doubles) (iso-way (elem-get picks (+ at 3)) (elem-get picks (+ at 4)) +chip_tilt)))
					at_surface (nums-scale (nums-mul way (apply (const doubles) squash)) +chip_out))
				(nums-scale face (/ +double_1 (sqrt (nums-dot face face))) face)
				(bind '(cx cy cz) at_surface)
				(bind '(nx ny nz) face)
				(list cx cy cz (+ +chip_least (* (elem-get picks (+ at 2)) +chip_spread)) nx ny nz
					(- (nums-dot face at_surface) (+ +chip_deep_least (* (elem-get picks (+ at 5)) +chip_deep_spread)))))
			'() 0 +chips))
	(rock-corners (elem-get +rock_sizes level) lumps_at squash cuts bites :nil chips))

(defclass Iso-buoy (size) (Iso-field size)
	; (Iso-buoy size) -> iso
	;a marker buoy: a round float, a fender ring round its middle, a mast
	;up from it and a lamp on top, run together, upright along y

	(defmethod :field (px py pz)
		; (. iso :field x y z) -> double
		(defq r (sqrt (+ (* px px) (* pz pz)))
			float (- (sqrt (+ (* px px) (* (+ py +buoy_drop) (+ py +buoy_drop)) (* pz pz))) +buoy_float)
			ring (- (sqrt (+ (* (- r +double_1/2) (- r +double_1/2)) (* (+ py +buoy_drop) (+ py +buoy_drop))))
				+buoy_ring)
			mast (max (- r +buoy_mast) (- (abs (- py +buoy_mast_mid)) +buoy_mast_half))
			lamp (- (sqrt (+ (* px px) (* (- py +buoy_lamp_at) (- py +buoy_lamp_at)) (* pz pz))) +buoy_lamp))
		(iso-smooth-min (iso-smooth-min (iso-smooth-min float ring +buoy_ring_blend) mast +buoy_mast_blend) lamp +double_1/20)))

(defun buoy-mesh ()
	; (buoy-mesh) -> mesh
	(Mesh-iso (Iso-buoy 20) +double_0))

(defclass Iso-missile (size) (Iso-field size)
	; (Iso-missile size) -> iso
	;a missile: a round body along y, a pointed nose up, and four fins at
	;its tail, run together

	(defmethod :field (px py pz)
		; (. iso :field x y z) -> double
		(defq r (sqrt (+ (* px px) (* pz pz)))
			body (max (- r +missile_radius) (- (abs (+ py +double_1/5)) +missile_half))
			;the nose, a long half ball, near enough a distance
			ny (/ (- py +nose_at) +nose_long)
			nose (* (- (sqrt (+ (/ (* r r) +nose_r2) (* ny ny))) +double_1) +missile_radius)
			;the fins, two thin blades across each other at the tail
			tail (- (abs (+ py +tail_at)) +tail_half)
			fins (min (max (- (abs px) +double_1/20) (- (abs pz) +fin_span) tail)
				(max (- (abs pz) +double_1/20) (- (abs px) +fin_span) tail)))
		(iso-smooth-min (iso-smooth-min body nose +double_1/20) fins +fin_blend)))

(defun missile-mesh ()
	; (missile-mesh) -> mesh
	(Mesh-iso (Iso-missile 28) +double_0))

;module, the meshes and their classes: the numbers of the shapes,
;prebound into them as they are made, go with it
(export-symbols
	'(rock-seeded buoy-mesh missile-mesh))
(export-classes '(Iso-buoy Iso-missile))
(env-pop)
