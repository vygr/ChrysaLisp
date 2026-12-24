;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water's stones, the shapes the reef is strewn with, and the job a child of
; its farm does to make one. Each is a field in the cube -1 to 1, less than
; 0 inside, written in the shader language and run over its whole grid in
; native code, lib/mesh/field.inc, its mesh the surface where it is 0, lit
; smooth by the field's own slope, as Space's rocks are; its numbers are
; made here of its picks and given to its field. A few of each kind are
; made the once, at three levels of detail, each
; with its place and normal on the level coarser, lib/mesh/morph.inc, so
; one becomes the next as it goes further off and none pops; and each
; stone on the floor one of them, turned and sized; chunk.inc says where
; they lie.
;
; Sandstone: layered, each bed of it set in or out a little from the next,
; ledges all round it; a slab of a whole bed, wide and flat, lying level,
; or a piece broken off one, blockier, lying as the floor does. Basalt:
; a ragged boulder, ridged and cut by planes meeting at sharp edges, pitted
; with the holes of the gas it cooled round. And basalt's columns: a cluster
; of six sided pillars, each its own height, their tops broken off askew.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/mesh/rock.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/field.inc")
(import "lib/mesh/morph.inc")
(import "lib/math/scene.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/vp.inc")

;module
(env-push)

;the kinds of stone: sandstone slabs, basalt boulders, basalt columns, how
;many of each, and of all; how fine each of the three meshes of a kind
;is, near to, further off and far off, where the water hides most of it
(defq +sandstones 6 +boulders 5 +columns 3 +stone_kinds (+ +sandstones +boulders +columns)
	+stone_sizes ''(44 22 11) +stone_fines 3
	;the sandstones that are slabs of a whole bed, the rest pieces broken off
	+slabs 3)

;how many of basalt are columns; how big
;each kind is at least and how much more at most; how far in each is sunk,
;of its size, a slab the more the steeper the floor, as it lies level and
;the sand has settled round it; and how far a broken piece leans
(defq +columns_share (n2d 0.15) +column_least (n2d 1.8) +column_bulk (n2d 2.5) +boulder_least (n2d 0.25)
	+boulder_bulk (n2d 1.8) +slab_least (n2d 2.5) +slab_bulk (n2d 4.5) +piece_least (n2d 0.4) +piece_bulk (n2d 1.8)
	+column_sink (n2d -0.8) +sink (n2d 0.1) +slab_sink (n2d 0.12) +slab_steep (n2d 0.8) +slab_lean (n2d 0.025) +slab_rise (n2d 0.1) +piece_sink (n2d 0.2)
	+piece_lean (n2d 0.12))

;the numbers of the shapes, but those of a place of a field, which are
;its shader's, sandstone.shader, columns.shader and lib/mesh/rock.shader:
;a slab's and a piece's form, each its least width and
;spread, least depth and spread, least height and spread, how many beds at
;least and their spread, how far a bed is set in or out at most, how
;square it is, how far in its cuts are and their spread, and how steep
;they may be from upright, 1 any way; a boulder's lumps, how far out,
;its cuts and its pits, the rock's of lib/mesh/rock.inc; a cluster's
;columns, how far apart, how high at most and least, and how
;askew their tops, which of those at the rim are kept, how much the tops
;rise to the high side and how much each is its own
(defq +lumps_mid (n2d 0.6) +lumps_spread (n2d 50) +boulder_cut (n2d 0.38) +boulder_cut_spread (n2d 0.25) +pits 7 +pit_out (n2d 0.62)
	+pit_least (n2d 0.05) +pit_spread (n2d 0.09)
	+squash_least (n2d 0.75) +squash_spread +double_1/4 +squash_low (n2d 0.55) +squash_low_spread (n2d 0.3)
	+column_apart (n2d 0.28) +column_high (n2d 0.95) +column_low (n2d -0.1) +column_askew (n2d 0.3)
	+column_kept (n2d 0.35) +hex_across (n2d 0.866) +column_rise (n2d 0.8) +column_jitter (n2d 0.5))

(enums +stone_form 0
	(enum wide wide_spread deep deep_spread high high_spread beds beds_spread bed_in square cut cut_spread steep))
(defq +slab_form ''(0.85 0.15 0.6 0.4 0.25 0.15 8 8 0.04 2.8 0.7 0.25 0.3)
	+piece_form ''(0.6 0.3 0.5 0.35 0.3 0.3 3 4 0.06 3.0 0.35 0.3 0.35))

(defun sandstone-form (picks broken)
	; (sandstone-form picks broken) -> (vals bufs)
	;sandstone of its picks, numbers from 0 to 1, as its field has it,
	;sandstone.shader, lib/mesh/field.inc: a slab of a whole bed, wide and
	;flat, of many thin beds, only its edges broken; or broken, a piece
	;broken off one, blockier, of fewer beds, cut more. The field's inputs
	;and its buffers, each bed's inset and the planes it is cut by
	(defq form (map (const n2d) (if broken +piece_form +slab_form))
		beds (n2i (+ (elem-get form +stone_form_beds) (* (elem-get picks 3) (elem-get form +stone_form_beds_spread)))))
	(enum-bind +stone_form form wide wide_spread deep deep_spread high high_spread bed_in square cut cut_spread steep)
	(list
		(list (list 'wide (+ wide (* (first picks) wide_spread)))
			(list 'deep (+ deep (* (second picks) deep_spread)))
			(list 'high (+ high (* (third picks) high_spread)))
			(list 'beds beds) (list 'square square)
			(list 'seed (doubles (* (elem-get picks 26) +lumps_spread) (* (elem-get picks 27) +lumps_spread) +double_0)))
		(list
			;each bed set in or out of the stone a little
			(nums-convert (apply (const doubles) (map! (# (* bed_in (- (* +double_2 (elem-get picks (+ 28 (% (!) 16)))) +double_1)))
				'() 0 beds)) (floats))
			;broken off by planes, near upright, joints, so it breaks along its
			;beds and keeps a flat top and bottom, a piece more than a slab
			(nums-convert (apply (const cat) (map (lambda (at)
					(defq a (* (elem-get picks at) +double_2pi) b (* steep (- (* +double_2 (elem-get picks (inc at))) +double_1))
						across (sqrt (- +double_1 (* b b))))
					(doubles (* (cos a) across) b (* (sin a) across) (+ cut (* (elem-get picks (+ at 2)) cut_spread))))
				'(4 7 10 13 16 19))) (floats)))))

(defun boulder-corners (size picks)
	; (boulder-corners size picks) -> floats
	;a ragged boulder of basalt of its picks, a rock of lib/mesh/rock.inc:
	;squashed, lumped and ridged, cut by planes meeting at sharp edges, and
	;pitted with the holes of the gas it cooled round
	(rock-corners size
		(doubles (* (elem-get picks 3) +lumps_spread) (* (elem-get picks 4) +lumps_spread) (* (elem-get picks 5) +lumps_spread))
		(list (+ +squash_least (* (first picks) +squash_spread)) (+ +squash_low (* (second picks) +squash_low_spread))
			(+ +squash_least (* (third picks) +squash_spread)))
		(map (lambda (at)
				(push (iso-way (elem-get picks at) (elem-get picks (inc at)))
					(+ +boulder_cut (* (elem-get picks (+ at 2)) +boulder_cut_spread))))
			'(6 9 12 15 18))
		(map! (lambda ()
				(bind '(nx ny nz) (iso-way (elem-get picks (+ 21 (* (!) 2))) (elem-get picks (+ 22 (* (!) 2)))))
				(list (* nx +pit_out) (* ny +pit_out) (* nz +pit_out)
					(+ +pit_least (* (elem-get picks (+ 36 (!))) +pit_spread))))
			'() 0 +pits)
		+lumps_mid))

(defun columns-form (picks)
	; (columns-form picks) -> (vals bufs)
	;a cluster of basalt columns of its picks, as its field has it,
	;columns.shader, lib/mesh/field.inc: as the lava cracked cooling, six
	;sided, upright along y, packed edge to edge on a hexagonal lattice two
	;round one in the middle, a thin crack between, some at the rim left
	;out; their tops stepping down from a high side, each broken off askew.
	;Each column where it stands, its top and how askew, five numbers
	(defq high_way (* (first picks) +double_2pi) hx (cos high_way) hz (sin high_way)
		columns (reduce (lambda (out (q r))
				(defq i (/ (length out) 5) at (+ 1 (* i 4))
					cx (* +column_apart q +hex_across) cz (* +column_apart (+ r (* q +double_1/2))))
				;the middle and the ring round it, and some of the rim
				(if (or (< (+ (abs q) (abs r) (abs (+ q r))) +double_4) (> (elem-get picks at) +column_kept))
					(push out cx cz
						;its top, higher to the high side, and how askew
						(- (+ +column_low (* (- +column_high +column_low)
							(max +double_0 (min +double_1 (+ +double_1/2 (* (+ (* cx hx) (* cz hz)) +column_rise)
								(* (- (elem-get picks (+ at 1)) +double_1/2) +column_jitter))))))
							+double_1)
						(* +column_askew (- (elem-get picks (+ at 2)) +double_1/2))
						(* +column_askew (- (elem-get picks (+ at 3)) +double_1/2)))
					out))
			(map (lambda ((q r)) (list (n2d q) (n2d r)))
				'((0 0) (1 0) (-1 0) (0 1) (0 -1) (1 -1) (-1 1)
				(2 0) (-2 0) (0 2) (0 -2) (2 -2) (-2 2) (2 -1) (-2 1) (1 1) (-1 -1) (1 -2) (-1 2)))
			(doubles)))
	(list (list (list 'columns_n (/ (length columns) 5))) (list (nums-convert columns (floats)))))

(defun stone-slab (h r)
	; (stone-slab h r) -> (kind bulk)
	;which slab of a whole bed and how big, of a hash and a number 0 to 1
	(list (% h +slabs) (+ +slab_least (* +slab_bulk r))))

(defun stone-pick (basalt pick h r)
	; (stone-pick basalt pick h r) -> (kind bulk)
	;which kind of stone and how big, of its rock, two numbers from 0 to 1
	;and a hash: a piece of sandstone, or basalt, some of it columns; mostly
	;small
	(cond
		((not basalt) (list (+ +slabs (% h (- +sandstones +slabs))) (+ +piece_least (* +piece_bulk r r))))
		((< pick +columns_share) (list (+ +sandstones +boulders (% h +columns)) (+ +column_least (* +column_bulk r r))))
		((list (+ +sandstones (% h +boulders)) (+ +boulder_least (* +boulder_bulk r r r))))))

(defun stone-lie (kind n lx lz)
	; (stone-lie kind n lx lz) -> (up sink)
	;how a kind of stone lies on a floor of up n, lx and lz from -1 to 1:
	;columns stand up, boulders lie as the floor does, a whole slab lies
	;near level, a little higher or lower, so that where slabs overlap they
	;are one bed bent and broken, the sand settled round it, deeper the
	;steeper the floor, and a
	;broken piece lies in line with the floor, a little off it; and how
	;far in it is sunk, of its size
	(cond
		((>= kind (+ +sandstones +boulders)) (list (doubles +double_0 +double_1 +double_0) +column_sink))
		((>= kind +sandstones) (list n +sink))
		((< kind +slabs)
			(defq u (doubles (* lx +slab_lean) +double_1 (* lz +slab_lean)))
			(list (nums-scale u (recip (sqrt (nums-dot u u))))
				(+ +slab_sink (* +slab_rise lx) (* +slab_steep (- +double_1 (second n))))))
		((defq u (nums-add n (doubles (* lx +piece_lean) +double_0 (* lz +piece_lean))))
			(list (nums-scale u (recip (sqrt (nums-dot u u)))) +piece_sink))))

(defun stone-corners (kind fine)
	; (stone-corners kind fine) -> floats
	;a kind of stone at a level of detail, its corners, each where it is
	;and its normal, lit smooth; fine, 0 near to, 1 further off, 2 far off
	(defq picks (iso-picks (+ 7919 (* kind 104729)) 80) size (elem-get +stone_sizes fine))
	(cond
		;sandstone, its field a shader's, run over the grid in one, lib/mesh/field.inc
		((< kind +sandstones)
			(bind '(vals bufs) (sandstone-form picks (>= kind +slabs)))
			(mesh-mainland (field-corners (field-load "apps/demos/water/sandstone.shader") size vals bufs)))
		((< kind (+ +sandstones +boulders)) (boulder-corners size picks))
		((bind '(vals bufs) (columns-form picks))
			(field-corners (field-load "apps/demos/water/columns.shader") (* size 2) vals bufs))))

(defun stone-mesh (kind fine)
	; (stone-mesh kind fine) -> floats
	;the mesh of a kind of stone, as the shaders want it, a vertex where it
	;is and its normal, and its place and normal on the level coarser, its
	;own at the coarsest
	(mesh-morph (stone-corners kind fine) (if (< fine (dec +stone_fines)) (stone-corners kind (inc fine)))))

;module
(export-symbols '(sandstone-form stone-mesh stone-slab stone-pick stone-lie +stone_kinds +stone_fines))
(env-pop)
