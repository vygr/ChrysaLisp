;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Voxel, the sheet of a city's walls, a pixel shader for
; ./bake_sheets.lisp, with lib/gpu/shaders/sky_vertex.shader over all of
; the picture. It is 64 voxels across, eight cells, and goes on into itself
; every way: a cell is four courses of bricks and two bricks along, and a
; slab is two cells each way, so a course and a slab end where a window
; does. Of bricks, how much of a place is mortar in the red, and how light
; its brick is in the green, and how light it is of concrete in the blue.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./lit_names.inc")

(defvarying :vec2 screen)

;how many voxels the sheet is across, how long and high a brick is, how
;wide the mortar and the joint between slabs are, and how big a slab is
(defconst across (float +vox_walls_big) long 4.0 course 2.0 mortar 0.28 joint 0.22 slab 16.0)

;how near a line a place is, those lines so far apart: 1 on it
(defun lined :float (:float at apart wide)
	(- 1.0 (ease (* 0.3 wide) (* 0.6 wide) (* apart (- 0.5 (abs (- (fract (/ at apart)) 0.5)))))))

(defun main :vec4 (:vec2 frag)
	(defq at (* (+ screen 1.0) 0.5) p (* at across)
		;each course half a brick along from the one under it
		row (floor (/ (:y p) course)) along (+ (:x p) (* 0.5 long (mod row 2.0)))
		grain (round-noise (* at 128.0) (vec2 128.0)) cloud (round-noise (* at 8.0) (vec2 8.0))
		brick (lattice2 (mod (vec2 (+ (floor (/ along long)) 31.0) row) (vec2 (/ across long) (/ across course))))
		one (lattice2 (+ (floor (/ p slab)) 5.0))
		;rain runs down from a slab's top
		runs (* (round-noise (* at (vec2 48.0 4.0)) (vec2 48.0 4.0)) (fract (/ (:y p) slab))))
	(vec4 (max (lined along long mortar) (lined (:y p) course mortar))
		(clamp (+ 0.2 (* 0.45 brick) (* 0.2 grain) (* 0.15 cloud)) 0.0 1.0)
		(* (- 1.0 (* 0.75 (max (lined (:x p) slab joint) (lined (:y p) slab joint))))
			(clamp (- (+ 0.55 (* 0.15 one) (* 0.16 grain) (* 0.24 cloud)) (* 0.22 runs)) 0.0 1.0)) 1.0))
