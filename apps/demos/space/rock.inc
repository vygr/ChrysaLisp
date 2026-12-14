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
(import "lib/mesh/field.inc")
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
;they go at least and the spread. The buoy's and the missile's are in
;their shaders, parts/
(defq +rock_sizes ''(64 32 16) +lumps_spread (n2d 50)
	+squash_x_least (n2d 0.75) +squash_z_least (n2d 0.7) +squash_spread (n2d 0.4)
	+squash_y_spread (n2d 0.35) +bite_out (n2d 0.85) +bite_least (n2d 0.15) +cut_least (n2d 0.32)
	+cut_spread (n2d 0.28) +chips 6 +chip_out (n2d 0.62) +chip_least (n2d 0.1) +chip_spread (n2d 0.12)
	+chip_tilt (n2d 0.6) +chip_deep_least (n2d 0.04) +chip_deep_spread (n2d 0.06))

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

(defun buoy-mesh ()
	; (buoy-mesh) -> floats
	;a marker buoy, its field parts/buoy.shader, its corners smooth
	(field-corners (field-load "apps/demos/space/parts/buoy.shader") 20))

(defun missile-mesh ()
	; (missile-mesh) -> floats
	;a missile, its field parts/missile.shader, its corners smooth
	(field-corners (field-load "apps/demos/space/parts/missile.shader") 28))

;module
(export-symbols
	'(rock-seeded buoy-mesh missile-mesh))
(env-pop)
