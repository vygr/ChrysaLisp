;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What is shot down: a building, or what is like one, one object of the
; world while it is whole, (:whole), broken as it is first hit into its sub-objects, its
; tree of parts, tree.inc, each a thing of a Physics world,
; lib/physics/world.inc, asleep till it is wanted.
;
; Its parts go down the tree, a rung a blow: each mass of it a whole,
; which a blast near opens into its storeys, each whole, a blast near one
; into its patches, its sections near each other, and a blast near one
; into its sections, a cell of its walls or a bay square of its floors,
; (wreck-open): so a blast makes only the sections it reaches, not every
; one of each storey it reaches. A section near a blast breaks into its leaves,
; further off it is knocked loose whole, and further again it shakes and
; stays; a leaf blasted goes, a window's glass shattered, reported for
; the app to show in its particles, (:dusted). A still thing standing on nothing wakes and falls, looked for
; the lowest first after anything moves or goes, (wreck-stands), and what
; stood on it after it as it goes; one that lands hard breaks a rung
; down. What has come to rest goes to sleep where it
; lies, rubble, and costs the step nothing.
;
; All is drawn of its leaves, format.inc, as the buildings whole
; are: a mass's wall sections' instances by their shapes, each shape's
; one buffer of those that stand there still, (wreck-show), (wreck-drawn),
; and its floors of each storey as few boxes as cover the bay squares
; that stand, where each square was four pieces, (wreck-floor); what moves its leaves placed as it now is each frame,
; (wreck-place); what has come to rest placed the once among the rubble's
; buffers. Every part is placed where it was in its parent, its faces as
; they were, so nothing jumps as it breaks.
;
; What is the app's own, of no building, its class made over this one
; gives: what more is fixed that holds what lies on it, and what more is
; loose, (:fixed_types) (:loose_types), by their types after the
; library's, from +type_size; a rung of its own, from +rung_size, which it
; breaks, (:break_own), and a blast breaks anywhere it reaches; what a
; blast does to what is its own after it, (:blast_own), how it throws a
; thing, (:blown), and what a fixed body is kept as, (:fixed_key). Armour's
; trees and lamps are so, apps/demos/armour/city_wreck.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././physics/world.inc")
(import "././physics/bake.inc")
(import "././math/frame.inc")
(import "././nest/nest.inc")

;the types of what is in its world: a part, loose, the ground and a
;building whole, fixed; an app's own types from +type_size,
;(:fixed_types) (:loose_types)
(bits +type 0
	(bit part ground whole))
;the records it keeps, each list a field by its name: a mass, its
;details, (:make-tree), their floors and how they are seen far off,
;flat; an island falling, a clump falling, a wave of a big blast; a
;square of the ground seen far off, (wreck-cell); a slot, its head the
;same of a section, node, a leaf, leaf, and a whole, whole; a pile of
;rubble's instances; puffs joined, (wreck-puffs-join); the cells lost
;of a mass, (wreck-lost-rows); where the app looks from, (:look); and a
;clump's part, clumped
(enums +mass 0
	(enum perim floors wcells bcells ni nj det low square))
(enums +det 0
	(enum nodes keys perim bays rows bufs runs meshes made hidden shown boxes lkeys names lplaces secs slots lohi snames srows sboxes box floors flat isle))
(enums +flat 0
	(enum mesh dirty key slabs was far cell look nth whole))
(enums +look 0
	(enum key insts mesh))
(enums +isle 0
	(enum dy vel front bands under))
(enums +clump 0
	(enum dy vel gap got below parts box isle))
(enums +wave 0
	(enum at far step broke now fresh))
(enums +square 0
	(enum fars mesh dirty lo hi off wholes lost_mesh))
(enums +slot 0
	(enum name at det lo hi))
(enums +pile 0
	(enum insts mesh dirty box))
(enums +joined 0
	(enum lo hi vel n glass))
(enums +loss 0
	(enum mass rows all))
(enums +clumped 0
	(enum key insts mesh))
(enums +gaze 0
	(enum x z far section))
(enums +wreck_node +slot_size
	(enum leaves))
(enums +leaf +slot_size
	(enum key))
(enums +whole +slot_size
	(enum det row parts))
(import "././math/quaternion.inc")
(import "././math/random.inc")
(import "./format.inc")

;the grid's cell, several pieces wide, as a piece over many small cells
;is filed and looked for in each; how far apart two wrecks' mesh numbers are, and the
;first of its batches', after its box's mesh; the types, a part, the
;ground, and a building whole; gravity; a blast's reach, the share of it
;in which a section breaks, beyond which one shakes, how fast at its
;middle it throws what it breaks and how much of that up; how hard a land
;breaks a section or a storey and a leaf; how slow a thing is at rest and
;for how long before it sleeps; how long and how far a section shakes; how
;heavy a cubic metre; a part's box of its cell, so none touches its
;neighbour; how far under its ground a thing is lost; how fast at most a
;broken piece tumbles; the side of a patch of a storey's sections, and of
;a big one, what a storey opens into out of a blast's reach, and the most
;sections that open as they are, not in patches, (wreck-parts); how many
;small things a missile's aim looks past, those whose longest side is less
;than +aim_small, (:aim_small), and how far past the box of what stands
;the way is looked along again; and what the nests of boxes kept of a
;mass are kept by, its number times +aim_masses and a section's, or
;+aim_sections that of all its sections, (wreck-aim-nest)
(defq ;a patch loose is of more boxes than one if those are no more than so
	;much of it
	+leg_waste (n2d 0.7)
	;and as far out its mass is, squared, of the square of its size
	+leg_gyre (/ +double_1 (n2d 18))
	+aim_past 32 +aim_skip (n2d 0.01) +aim_masses 0x100000000 +aim_sections 0x80000000 +aim_small (n2d 2.5) +patch_side (n2d 8) +patch_big (n2d 24) +patch_least 12
	;more masses than any wreck has, for (:take_loose)
	+kin_most 4096
	;how many steps till what drifts is looked at again, (wreck-strayed)
	+stray_every 60
	;slower than which nothing is, so what drifts never settles
	+settle_never +double_-1
	;the most things moving at once, those over puffed to dust, out of the
	;app's view, (:seen?), then the lowest, then the longest moving, a second
	;longer as a tenth of a metre lower, so many a step at most, (wreck-thin);
	;and the room among them a blast is given, a missile's and a shot's, so
	;what it breaks is seen thrown however much already moves, (wreck-room)
	;and how big a whole is taken to be for how far off is too far, metres,
	;as it is let go of only where it is not seen
	+clear_look 48 +clear_most 8 +clear_whole +double_4 +clear_mass (n2d 60)
	+moving_most 600 +thin_most 256 +thin_seen (n2d 100000) +thin_age (n2d 0.1)
	+room_missile 160 +room_shot 40
	;how many steps a big blast takes to go out as far as it reaches, (:wave)
	+wave_steps 3
	;how far out of its box a mass's details stand, at most
	+box_pad (doubles +double_2 +double_2 +double_2)
	;of an island come down, (wreck-crushed): the most of a storey's pieces
	;that are rubble, not dust; the share of its speed it keeps as each is
	;crushed, the share of a storey's height the pile of it is, and how
	;many crashes it is heard as
	+isle_rubble 120 +isle_slow (n2d 0.88) +isle_pile (n2d 0.12) +isle_heard 24
	;how many of a storey shot as it falls are thrown out, and the share of
	;its speed what is over it keeps, (wreck-split)
	;a blast bigger than a shot's, a missile's, makes dust of what it
	;breaks, but one in so many of its parts thrown out of it, and of
	;those it knocks loose further off, one in so many thrown whole
	;its dust a puff for each so many metres
	+pulverise 6 +pulverise_loose 4 +puff_cell +double_6 +isle_burst 90 +isle_held (n2d 0.7)
	;what falls in a step within cells so big beside each other, offsets to
	;them, falls as one, a clump, if it is so many, no more of them at
	;once, (wreck-clumps); the
	;columns, twice so wide, the lowest of each looked under, so many at
	;most, (wreck-gap); one come down slower than +clump_soft is laid as it
	;is, else so many of it fall on and so many are laid, the rest dust,
	;(wreck-landed)
	+clump_cell +double_8 +clump_least 4 +clump_most 24 +clump_column +double_4 +clump_lows 24
	;how fast a lot let go together with no weight go, (wreck-parted)
	+parted_speed +double_2
	+clump_round ''(-4295032833 -4295032832 -4295032831 -4294967297 -4294967296 -4294967295 -4294901761 -4294901760 -4294901759 -65537 -65536 -65535 -1 1 65535 65536 65537 4294901759 4294901760 4294901761 4294967295 4294967296 4294967297 4295032831 4295032832 4295032833)
	+clump_soft +double_5 +clump_rubble 48 +clump_laid 80 +wreck_cell +double_8
	;the still things asked what is under them, (wreck-stands): a step asks
	;+stand_least, then more till +stand_time us are gone, or if the step
	;is long +stand_rate us a second of it, a fifth, so the slower the
	;frames the more a step; +whole_time us of wholes landed broken;
	;those standing as built and rubble by turns, each the lowest first,
	;the rest the next; how far
	;over and under a thing's foot looked, more than the gaps between the
	;storeys and sections as they are built, more under, what it stands on
	;fixed a body under +shrink of a plinth; how far in from its sides;
	;how much lower than its foot what holds it reaches; and how much
	;wider bodies are looked for, as a body is +shrink of its part; and
	;how fast what is off balance is set turning over the edge it tips on;
	;how far its middle may be off what holds it and be held, tipped once
	+stand_tip +double_1/2 +stand_edge (n2d 0.3) +stand_least 8 +stand_time 10000 +stand_rate (n2d 200000) +whole_time 6000 +stand_grow +double_2 +stand_up (n2d 0.25) +stand_down (n2d 0.5) +stand_in (n2d 0.05)
	;how much of what a part standing as built joins to outside itself must
	;still carry it, (wreck-carried?), and how near the roof of a mass under
	;another's foot is for it to stand on it
	+carry_share (n2d 0.3) +carry_near +double_1
	;how many cells round a storey's walls a wall cell carried beside is
	;held from one carried from under, and how far from what carries a
	;floor, in bay squares, one may be that holds the next out,
	;(wreck-reach), so it overhangs two past those at its edge
	+carry_wall 2 +carry_bays 1
	;the more share of a storey's wall ring must stand for each storey
	;standing over it, no more than +load_most, and how far off the middle
	;of the ring, as a share of half its width, the middle of what stands
	;of it may be, (wreck-weak)
	+load_storey (n2d 0.005) +load_most (n2d 0.6) +load_off +double_1/2
	+stand_lower (n2d 0.02)
	;never, as far as the app looks, (:look)
	+look_never (n2d 1000000000)
	;how far across a square of the ground drawn as one far off is, (wreck-cell)
	+far_cell (n2d 128) +wreck_meshes 100000000 +wreck_batch 1000 +rubble_most 4096
	+gravity (doubles +double_0 (n2d -9.8) +double_0) +still_spin (doubles +double_0 +double_0 +double_0)
	+blast_reach (n2d 7) +blast_break (n2d 0.5) +blast_on (n2d 0.3) +blast_shake (n2d 1.8) +blast_speed (n2d 18) +blast_lift (n2d 0.4)
	+break_section (n2d 6) +break_piece (n2d 9)
	;what is drawn in to a place, (:draw_in): the share a second it loses
	;of how fast it goes any way but in, so it falls in and does not go
	;round and round, and how hard it is turned round it, of how hard in
	+draw_slow +double_4 +draw_round (n2d 0.15)
	;how long a thing drawn that goes no faster than so is held, before it
	;is crushed, and how many a step
	+draw_held (n2d 1.5) +draw_still +double_2 +draw_crush 4
	;and so many times its size near it, gone, not broken: a heap round it
	+draw_near +double_4
	;how sharp a jolt, of its velocity in a step, is a crash heard, (:crashed)
	+crash_jolt (n2d 3)
	;the share a second a section or a leaf that touches something loses
	;of its speed along and of its spin, so one tumbling along is slowed as
	;one sliding is, (:step); it touches something if it gained less than
	;this of what falling gives it
	+roll_slow (n2d 5) +roll_turn (n2d 2) +roll_air (n2d 0.6)
	;how slow is at rest, and for how long before it sleeps; the share of
	;its time that counts while it rocks, slower than +settle_speed, and
	;while it is laid flat on the ground, (:step)
	+rest_speed (n2d 0.5) +rest_for (n2d 0.6) +rest_rock (n2d 0.4) +rest_lean (n2d 0.25)
	+shake_for (n2d 0.5) +shake_most (n2d 0.06)
	;how much less than the box square to the building one turned must be to
	;be taken, (wreck-fit), and the corners of a leaf that fills its own
	+fit_win (n2d 0.9) +leaf_corners (apply (const cat) (map (lambda (i) (doubles (n2d (logand i 1)) (n2d (logand (>> i 1) 1)) (n2d (>> i 2)))) '(0 1 2 3 4 5 6 7)))
	+density +double_2 +shrink (n2d 0.97) +lost (n2d 60) +tumble_most +double_3
	;how near the road's height the lowest corner of a thing slowed is, the
	;kerb's and more, for it to be on the ground and topple flat, (wreck-move);
	;how far it may lean and rest, in radians, 3 degrees, more than the
	;ground slopes; how fast it is turned over for each radian it leans,
	;a second, and how fast at most; how much thicker than it is thin a
	;thing is that is laid on its largest face, not its nearest; and how far
	;it may lean and rest propped on rubble, 12 degrees, and how fast it is
	;turned over there, that it lies flat by when it sleeps
	+flat_near (n2d 0.3) +topple_from (n2d 0.052) +topple_rate +double_4 +topple_most +double_2
	+topple_thick (n2d 1.25) +prop_from (n2d 0.21) +prop_rate (n2d 4) +prop_most (n2d 4)
	;how near its ground a mass's foot is to stand on it, not on a mass
	;under it, (:make-tree)
	+plinth_near +double_5
	+break_turn +double_1 +strike_turn +double_1/2
	+settle_speed +double_2
	+bounce (n2d 0.15) +grind (n2d 0.6) +gyre (n2d 0.3) +drag (n2d 0.05)
	;two that meet pushed apart up and down, (. physics :boxes), not as the least
	;they are in each other says, if that way leans more than 45 degrees,
	;they close more up and down than across, and they are in each other up
	;and down less than so many times as far
	+up_way (n2d 0.7) +up_bias +double_3 +up_most (n2d 0.2)
	;those of what is loose that a step goes by, (wreck-move), a doubles as
	;+mk has them from +mk_tuned_first, and which of them are not lengths or
	;speeds, (:scale)
	+tuned (doubles +crash_jolt +break_piece +break_section +settle_speed +rest_for +rest_speed +rest_lean +rest_rock
		+flat_near +topple_thick (cos +topple_from) (cos +prop_from) +topple_rate +topple_most +prop_rate +prop_most)
	*tuned_bare* (map (# (- %0 +mk_tuned_first)) (list +mk_rest_for +mk_rest_lean +mk_rest_rock +mk_topple_thick +mk_topple_cos +mk_prop_cos
		+mk_topple_rate +mk_topple_most +mk_prop_rate +mk_prop_most)))

;the things that move, their leaves placed, and those that stand, in VP,
;lib/wreck/lisp.vp
(ffi "lib/wreck/carry" wreck-carry)
; (wreck-carry places spins recs things from order jolts) -> at
(ffi "lib/wreck/move" wreck-move)
; (wreck-move places vels spins recs things going rested broke turn crash_at state nums) -> want
(ffi "lib/wreck/drawn" wreck-drawn)
; (wreck-drawn runs shown buf) -> floats
;and what carries what stands, (wreck-reach)
(ffi "lib/wreck/spread_ring" wreck-spread-ring)
; (wreck-spread-ring cells at under under_at perim most) -> nums
(ffi "lib/wreck/spread_floor" wreck-spread-floor)
; (wreck-spread-floor cells at ring walled ni nj most) -> nums
(ffi "lib/wreck/unheld" wreck-unheld)
; (wreck-unheld cells at reach most) -> (k ...)
(ffi "lib/wreck/walk" wreck-walk)
; (wreck-walk from to cells anchors) -> nums

;the joins of the masses met so far, (wreck-joins)
(defq *wreck_joins* (Fmap 31))

;module
(env-push)

(defun wreck-pose (mover thing rec)
	; (wreck-pose mover thing rec) -> (p q)
	;how a thing is now, from where it stood: its
	;leaves turned by q, then moved by p, (wreck-place)
	(defq p (. mover :place thing) q (. mover :turned thing))
	(list (nums-sub p (quat-vec3-rot q (elem-get rec +rec_origin))) q))

(defun wreck-place (src p q)
	; (wreck-place src p q) -> floats
	;instances, (wreck-inst), each turned by q about the origin, then moved
	;by p, (quat-place)
	(quat-place (cat src) +inst_size p q))

(defun wreck-hide (work at n)
	; (wreck-hide work at n)
	;n instances of a buffer from at hidden, their sizes none
	(defq i (+ (* at +inst_size) +inst_sx) e (+ i (* n +inst_size)))
	(while (< i e)
		(elem-set work i +float_0) (elem-set work (inc i) +float_0) (elem-set work (+ i 2) +float_0)
		(setq i (+ i +inst_size))))

(defun wreck-turn (dims dv)
	; (wreck-turn dims dv) -> doubles
	;the spin a push of dv gives a part of a size: struck at a place on it,
	;off its middle, it turns about the cross of the two, the faster the
	;smaller it is
	(defq r (nums-mul (nums-scale dims +double_1/2)
			(doubles (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1)))
		rr (vec-length-squared r))
	(if (> rr +double_1/10)
		(nums-scale (vec-cross-3d r dv) (/ +strike_turn rr))
		(const (doubles +double_0 +double_0 +double_0))))

(defun wreck-kick (this v at blast)
	; (wreck-kick this v at blast) -> doubles
	;the velocity of a part thrown from at: v, and if a blast, out from it,
	;the nearer the faster, and up, and a little of its own
	(defq unit (get :unit this) out (nums-add v (nums-scale (doubles (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1) (rnd-between +double_-1 +double_1)) unit)))
	(when blast
		(defq d (nums-sub at blast) far (vec-length d)
			k (* +blast_speed unit (max (const (n2d 0.15)) (- +double_1 (/ far (get :blast_reach this))))))
		(if (> far +double_0) (setq out (nums-add out (nums-scale d (/ k far)))))
		(elem-set out 1 (+ (second out) (* k +blast_lift))))
	out)

(defun wreck-rec (this thing rec)
	; (wreck-rec this thing rec)
	(defq recs (get :recs this))
	(while (<= (length recs) thing) (push recs :nil))
	(while (<= (length rec) +rec_lay) (push rec :nil))
	(elem-set recs thing rec))

(defun wreck-dirty (this rec)
	; (wreck-dirty this rec)
	;the still instances of a thing's batch to be made again
	(case (elem-get rec +rec_batch)
		;a section, its storey's, (wreck-show)
		(:storey
			(when (defq mass (elem-get rec +rec_mass))
				(defq det (elem-get (get :details this) (elem-get mass +mass_det)) rows (elem-get det +det_rows))
				(case (first rec)
					;a mass whole, all its storeys'
					(+rung_mass (each (lambda (&) (elem-set rows (!) :nil)) rows))
					(:t (elem-set rows (if (within (first rec) +rung_opened) (elem-get rec +rec_cell)
							(/ (elem-get rec +rec_cell) (elem-get det (if (= (first rec) +rung_wall) +det_perim +det_bays)))) :nil)))))))

(defun wreck-cell (this d box far)
	; (wreck-cell this d box far) -> cell
	;the square of the ground, +far_cell a side, a mass's middle is in, the
	;mass put in it: the masses of it as they are seen far off, (parts-far),
	;which of them have lost nothing, (wreck-look-lost), those one mesh and
	;the rest another, made again if dirty, and the box round them
	(bind '(lo hi) box)
	(defq m (nums-scale (nums-add lo hi) +double_1/2) cells (get :cells this)
		k (+ (n2i (floor (/ (first m) +far_cell))) (* (n2i (floor (/ (third m) +far_cell))) 65536)))
	(cond
		((defq cell (. cells :find k))
			(elem-set cell +square_lo (nums-min (elem-get cell +square_lo) lo)) (elem-set cell +square_hi (nums-max (elem-get cell +square_hi) hi)))
		(:t (. cells :insert k (setq cell (list (list) :nil :t lo hi :nil (list) :nil)))))
	(push (elem-get cell +square_fars) far)
	(push (elem-get cell +square_wholes) :t)
	(elem-set cell +square_dirty :t)
	cell)

(defun wreck-far-show (det p on)
	; (wreck-far-show det p on)
	;section p of a mass as it is seen far off shown if on, else of no size
	(bind '(& & & & was far cell &ignore) (elem-get det +det_flat))
	(when (nempty? far)
		(defq i (+ (* p +inst_size) +inst_sx))
		(each (# (elem-set far %0 (if on (elem-get was %0) +float_0))) (list i (inc i) (+ i 2)))
		(elem-set cell +square_dirty :t)))

(defun wreck-look-lost (this det)
	; (wreck-look-lost this det)
	;a mass that has lost something is drawn by its leaves from now on, its
	;look while whole, if it has one, (:make-tree), let go of, and no more
	;one of the whole, nor of the whole of its square
	(defq flat (elem-get det +det_flat) cell (elem-get flat +flat_cell))
	(elem-set flat +flat_whole :nil)
	(when cell
		(elem-set (elem-get cell +square_wholes) (elem-get flat +flat_nth) :nil)
		(elem-set cell +square_dirty :t))
	(each (# (. this :mesh_of (elem-get %0 +look_mesh) (const (floats)) :nil)) (ifn (elem-get flat +flat_look) '()))
	(elem-set flat +flat_look :nil))

(defun wreck-node (det mass p)
	; (wreck-node det mass p) -> (name slots d lo hi (first count))
	;section p of a mass, made from its numbers in its details the first
	;time it is wanted, (wreck-tree)
	(defq nodes (elem-get det +det_nodes))
	(unless (defq node (elem-get nodes p))
		(enum-bind +det det secs slots lohi snames)
		(defq b (* p +sec_size) at (elem-get secs (+ b +sec_at)) o (* p +lohi_size))
		(elem-set nodes p (setq node (list (elem-get snames (dec (elem-get secs (+ b +sec_name))))
			(slice slots at (+ at (elem-get secs (+ b +sec_slots)))) (elem-get mass +mass_det)
			(slice lohi o (+ o +lohi_hi_first)) (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size))
			(nums (elem-get secs (+ b +sec_first)) (elem-get secs (+ b +sec_leaves)))))))
	node)

(defun wreck-row-nodes (this slot)
	; (wreck-row-nodes this slot) -> (node ...)
	;the sections of a whole, its slot (name :nil 0 lo hi d j ps)
	(bind '(& & & & & d & ps) slot)
	(defq det (elem-get (get :details this) d) mass (elem-get (get :masses this) d))
	(map (# (wreck-node det mass %0)) ps))

(defun wreck-patches (det ps side)
	; (wreck-patches det ps side) -> ((p ...) ...)
	;sections ps of a storey in patches, those whose middles are in the
	;same square so big a side, in the order first met
	(defq lohi (elem-get det +det_lohi) keys (list) out (list) side (+ side side))
	(each (lambda (p)
			(defq o (* p +lohi_size)
				k (+ (n2i (floor (/ (+ (elem-get lohi o) (elem-get lohi (+ o +lohi_x1))) side)))
					(* 65536 (n2i (floor (/ (+ (elem-get lohi (+ o +lohi_z0)) (elem-get lohi (+ o +lohi_z1))) side))))))
			(cond
				((defq i (find k keys)) (push (elem-get out i) p))
				(:t (push keys k) (push out (list p)))))
		ps)
	out)

(defun wreck-slots (det nodes)
	; (wreck-slots det nodes) -> ((key insts) ...)
	;the leaves of sections of a mass's details by their shapes' keys, their
	;instances as they stand, each with the faces no other of its section
	;hides
	(enum-bind +det det keys bufs)
	(defq got (Fmap 11) order (list))
	(each (lambda (node)
			(defq slots (second node) i 0)
			(while (< i (length slots))
				(bind '(k at n) (slice slots i (setq i (+ i +sec_run_size))))
				(unless (defq g (. got :find k)) (push order k) (. got :insert k (setq g (list))))
				(push g (slice (elem-get bufs k) (* at +inst_size) (* (+ at n) +inst_size)))))
		nodes)
	(map (# (list (elem-get keys %0) (apply (const cat) (. got :find %0)))) order))

(defun wreck-leaves (det sec)
	; (wreck-leaves det sec) -> (leaf ...)
	;the leaves of a section of a mass's details, each (name at d lo hi
	;key), of its mass's, (wreck-tree)
	(bind '(first_leaf count) (elem-get sec +wreck_node_leaves))
	(enum-bind +det det boxes lkeys names)
	(defq d (third sec) boxes (nums-convert (slice boxes (* first_leaf +lohi_size) (* (+ first_leaf count) +lohi_size)) (doubles)))
	(map! (lambda ()
			(defq i (!) b (* (- i first_leaf) +lohi_size) k (elem-get lkeys i))
			(list (elem-get names (% k +parts_names)) i d (slice boxes b (+ b +lohi_hi_first)) (slice boxes (+ b +lohi_hi_first) (+ b +lohi_size)) (/ k +parts_names)))
		'() first_leaf (+ first_leaf count)))

(defun wreck-many (this)
	; (wreck-many this) -> num
	;how many things move, of it and of the wreck that takes what comes
	;loose of it, (:beside), if one does: no more than +moving_most of all
	(+ (length (get :moving this)) (if (defq by (get :beside this)) (length (get :moving by)) 0)))

(defun wreck-from (this d)
	; (wreck-from this d) -> :nil | from
	;where mass d of it came from, (:take_loose), :nil its own
	(defq froms (get :froms this))
	(if (< d (length froms)) (elem-get froms d)))

(defun wreck-celled (this got &optional from)
	; (wreck-celled this ((key insts) ...) [from]) -> ((key insts cell) ...)
	;a thing's leaves, as (wreck-carry) takes them: their instances
	;floats, a tree's pieces doubles, and with them the cell of their key,
	;all the wreck's of it the one, (key placed), where those that move are
	;placed each frame, (:batches), those from each other wreck apart
	(defq cells (if from (. (get :carried_from this) :memoize from (const (lambda () (Fmap 11)))) (get :carried this)))
	(map (lambda ((key insts))
			(unless (defq cell (. cells :find key)) (. cells :insert key (setq cell (list key (floats)))))
			(list key (if (floats? insts) insts (nums-convert insts (floats))) cell))
		got))

(defun wreck-leaf-inst (det i)
	; (wreck-leaf-inst det i) -> (key inst)
	;leaf i of a mass's details, its shape's key and its instance as it
	;stood, all its faces shown
	(defq place (elem-get (elem-get det +det_lplaces) i)
		buf (if (< place +parts_at) (elem-get det +det_hidden) (elem-get (elem-get det +det_bufs) (dec (/ place +parts_at))))
		o (* (% place +parts_at) +inst_size) one (slice buf o (+ o +inst_size)))
	(elem-set one +inst_hide +float_0)
	(list (elem-get (elem-get det +det_keys) (/ (elem-get (elem-get det +det_lkeys) i) +parts_names)) one))

(defun wreck-groups (this rec)
	; (wreck-groups this rec) -> ((key insts cell) ...)
	;the leaves of a part by their shapes' keys, their instances as they
	;stood: a leaf's whole, a section's its own, a whole's all its
	;sections', made the first time they are wanted
	(unless (defq got (elem-get rec +rec_groups))
		(defq slot (elem-get rec +rec_slot) dets (get :details this))
		(setq got (wreck-celled this (case (first rec)
			;a leaf alone, all its faces shown
			(+rung_leaf (list (wreck-leaf-inst (elem-get dets (elem-get slot +slot_det)) (elem-get slot +slot_at))))
			((+rung_wall +rung_floor) (wreck-slots (elem-get dets (elem-get slot +slot_det)) (list slot)))
			(:t (wreck-slots (elem-get dets (elem-get slot +whole_det)) (wreck-row-nodes this slot))))
			(wreck-from this (elem-get slot (if (within (first rec) +rung_whole) +whole_det +slot_det)))))
		(elem-set rec +rec_groups got))
	got)

(defun wreck-laid (groups (mid turn &ignore))
	; (wreck-laid groups (mid turn &ignore))
	;a thing's leaves, (wreck-groups), as they are in its box, whose middle
	;was at mid and turned by turn as it stood, (wreck-fit)
	(defq back (quat-conj turn) off (quat-vec3-rot back (nums-scale mid +double_-1)))
	(each (# (elem-set %0 +group_insts (wreck-place (elem-get %0 +group_insts) off back))) groups))

(defun wreck-fit (this groups dims)
	; (wreck-fit this groups dims) -> :nil | (mid turn dims)
	;the box of a thing of these leaves, as they stood, if one turned is
	;less than that square to the building, dims: a leaf's turned as it is,
	;an awning's, or if one of them does not fill its own, (:leaf_verts), a
	;panel of a sloped roof, that baked of all their corners, (bound-bake).
	;A box square to the building round a thin slope is as deep as the
	;slope is high, and it lies, and what lies on it, held up by nothing
	;seen
	(defq fits (map (lambda ((key &ignore)) (. this :leaf_verts key)) groups) insts (elem-get (first groups) +group_insts) out :nil)
	(cond
		((some (const identity) fits)
			(defq points (list))
			(each (lambda (verts (& insts &ignore))
					(setq verts (ifn verts +leaf_corners) insts (nums-convert insts (doubles)))
					(times (/ (length insts) +inst_size)
						(defq o (* (!) +inst_size) inst (slice insts o (+ o +inst_size)) at (slice inst +inst_at_first (const (inc +inst_at_last)))
							size (slice inst +inst_dims_first (const (inc +inst_dims_last))) corners (map (# (nums-mul %0 size)) (partition verts 3)))
						(each (# (push points (nums-add %0 at))) (partition (quat-vec3-rot (wreck-inst-turn inst) (apply (const cat) corners)) 3))))
				fits groups)
			(bind '(mid turn bound) (bound-bake (apply (const cat) points)))
			(if turn (setq out (list mid turn (nums-scale (apply (const doubles) (rest bound)) +double_2)))))
		((and (= (length groups) 1) (= (length insts) +inst_size))
			(defq inst (nums-convert insts (doubles)) turn (wreck-inst-turn inst) size (slice inst +inst_dims_first (const (inc +inst_dims_last))))
			(setq out (list (nums-add (slice inst +inst_at_first (const (inc +inst_at_last))) (quat-vec3-rot turn (nums-scale size +double_1/2))) turn size))))
	(and out (< (reduce (const *) (third out)) (* (reduce (const *) dims) +fit_win)) out))

(defun wreck-unrubble (this rec)
	; (wreck-unrubble this rec)
	;a thing no longer among the rubble at rest: its places in the
	;rubble's buffers hidden
	(when (defq slots (elem-get rec +rec_rubble))
		(each (lambda ((c at n)) (wreck-hide (elem-get c +pile_insts) at n) (elem-set c +pile_dirty :t)) slots)
		(elem-set rec +rec_rubble :nil)))

(defun wreck-tree-rest (this thing rec)
	; (wreck-tree-rest this thing rec)
	;a section or leaf come to rest: its leaves placed where it lies, among
	;the rubble's buffers, each key's in parts of +rubble_most at most, each
	;part (floats mesh dirty box), its box grown round each come to it,
	;never shrunk, (:draws)
	(defq mover (. (get :world this) :mover) mid (. mover :place thing))
	(bind '(p q) (wreck-pose mover thing rec))
	(defq rubble (get :rubble this) r (* (vec-length (elem-get rec +rec_dims)) +double_1/2)
		lo (nums-sub mid (doubles r r r)) hi (nums-add mid (doubles r r r)))
	(elem-set rec +rec_rubble (map (lambda ((key src &))
			(defq n (/ (length src) +inst_size) parts (. rubble :find key))
			(unless parts (. rubble :insert key (setq parts (list))))
			(defq c (if (nempty? parts) (last parts)))
			(if (or (not c) (> (+ (/ (length (elem-get c +pile_insts)) +inst_size) n) +rubble_most)) (push parts (setq c (list (floats) :nil :t :nil))))
			(defq at (/ (length (elem-get c +pile_insts)) +inst_size))
			(elem-set c +pile_insts (cat (elem-get c +pile_insts) (wreck-place src p q)))
			(elem-set c +pile_dirty :t)
			(elem-set c +pile_box (if (defq box (elem-get c +pile_box)) (list (nums-min (first box) lo) (nums-max (second box) hi)) (list lo hi)))
			(list c at n))
		(wreck-groups this rec))))

(defun wreck-still (this thing rec &optional batch)
	; (wreck-still this thing rec [batch])
	;a thing still, standing in a storey's mesh, :storey, or come to rest
	;among the rubble, :tree, or of the one it was in, if it was shaken
	(elem-set rec +rec_state :still)
	(when batch
		(elem-set rec +rec_batch batch)
		(if (eql batch :tree) (wreck-tree-rest this thing rec)))
	(wreck-dirty this rec))

(defun wreck-mirror (this thing rec)
	; (wreck-mirror this thing rec)
	;a part that stands met where it is in the world this wreck stands in,
	;(:stand_in), if it does: its box a wall there; one of a mass whole
	;only if it is said so
	(when (defq in (get :stands_in this))
		(enum-bind +stands in world key at spin type whole moves of)
		(when (or whole (/= (first rec) +rung_mass))
			(defq mover (. (get :world this) :mover) half (nums-scale (elem-get rec +rec_dims) (* +double_1/2 +shrink)))
			(. (get :mirrored this) :insert thing (. world :fix (+ key thing) :ground at
				(list (cat (. mover :place thing)) (cat (. mover :turned thing)) (list :box (first half) (second half) (third half)))
				:spin spin :still (not moves) :type type :mask +type_part :of of)))))

(defun wreck-unmirror (this thing)
	; (wreck-unmirror this thing)
	;a part that stands no more met no more there, (wreck-mirror)
	(when (defq in (get :stands_in this))
		(. (elem-get in +stands_world) :unfix (+ (elem-get in +stands_key) thing))
		(. (get :mirrored this) :erase thing)))

(defun wreck-unhold (this thing rec)
	; (wreck-unhold this thing rec)
	;a thing no longer in its cell, of its walls or floors, the cells lost
	;kept, (mass ps), or (mass :all) of a mass whole, for what stood on
	;them to be looked at, (wreck-carrying)
	(when (defq m (elem-get rec +rec_mass))
		;of an island falling, (wreck-drop), nothing stood on it any more
		(defq lost (if (eql (elem-get m +mass_low) -1) (list) (get :lost this)))
		(cond
			;a mass whole, all its cells, it the only thing in them
			((= (first rec) +rung_mass)
				(each (# (fill %0 (length %0) -1)) (list (elem-get m +mass_wcells) (elem-get m +mass_bcells)))
				(push lost (list m :all)))
			((within (first rec) +rung_opened)
				;a storey or a patch whole, the cells of its sections
				(defq walls (* (elem-get m +mass_perim) (elem-get m +mass_floors)) wall_cells (elem-get m +mass_wcells) slab_cells (elem-get m +mass_bcells) ps (list))
				(each (lambda (p)
						(defq cells (if (< p walls) wall_cells slab_cells) c (if (< p walls) p (- p walls)))
						(when (= (elem-get cells c) thing) (elem-set cells c -1) (push ps p)))
					(elem-get (elem-get rec +rec_slot) +whole_parts))
				(push lost (list m ps)))
			(:t (elem-set (elem-get m (if (= (first rec) +rung_wall) +mass_wcells +mass_bcells)) (elem-get rec +rec_cell) -1)
				(push lost (list m (list (+ (elem-get rec +rec_cell) (if (= (first rec) +rung_wall) 0 (* (elem-get m +mass_perim) (elem-get m +mass_floors)))))))))
		(def this :losses (inc (get :losses this)))
		(wreck-unmirror this thing)
		(elem-set rec +rec_mass :nil)))

(defun wreck-bbox (this thing rec)
	; (wreck-bbox this thing rec) -> (lo hi)
	;a part's box square to the world: as it was built, its node's, while
	;it stands in its cell; once it has moved, its body's, +shrink of it,
	;made as big as the part again about its middle
	(cond
		((elem-get rec +rec_mass) (slice (elem-get rec +rec_slot) +slot_lo +slot_size))
		(:t (bind '(lo hi) (. (get :world this) :aabb thing))
			(defq mid (nums-scale (nums-add lo hi) +double_1/2) half (nums-scale (nums-sub hi lo) (const (/ +double_1/2 +shrink))))
			(list (nums-sub mid half) (nums-add mid half)))))


(defun wreck-unlink (this thing &optional by)
	; (wreck-unlink this thing [by])
	;rubble no longer on what held it, each of those told so, but for any
	;of by, what holds it now: a list of what lies on a thing is of what
	;does, not of all that ever did
	(defq holds (get :holds this))
	(each (lambda (o)
			(unless (and by (find o by))
				(when (defq got (. holds :find o))
					(if (defq i (find thing got)) (setq got (erase got i (inc i))))
					(if (empty? got) (. holds :erase o) (. holds :insert o got)))))
		(ifn (. (get :on this) :find thing) '())))

(defun wreck-link (this thing by)
	; (wreck-link this thing by)
	;rubble at rest held by the parts by, (wreck-on?), each told it lies on
	;it, so as one goes all that lies on it, and on that, is known and
	;never looked for, (wreck-islands); none by, what is fixed holds it
	(defq on (get :on this) holds (get :holds this) old (. on :find thing))
	(if old (wreck-unlink this thing by))
	(each (lambda (o)
			(unless (and old (find o old))
				(if (defq got (. holds :find o)) (push got thing) (. holds :insert o (list thing)))))
		by)
	(if (nempty? by) (. on :insert thing by) (. on :erase thing)))

(defun wreck-went (this thing)
	; (wreck-went this thing)
	;a still thing that holds nothing now, what lay on it kept to fall or
	;be asked again, (wreck-islands)
	(defq holds (get :holds this))
	(wreck-unlink this thing)
	(. (get :on this) :erase thing)
	(when (defq got (. holds :find thing))
		(. holds :erase thing)
		(push (get :went this) (list thing got))))

(defun wreck-hand (this thing)
	; (wreck-hand this thing)
	;a whole about to be opened, its parts standing where it stood: what
	;lies on it asked again which of them holds it, not let fall
	(defq on (get :on this) holds (get :holds this))
	(when (defq got (. holds :find thing))
		(. holds :erase thing)
		(each (lambda (o)
				(when (and (defq by (. on :find o)) (find thing by))
					(wreck-unlink this o)
					(. on :erase o)
					(push (get :fresh this) o)))
			got)))

(defun wreck-track (rec)
	; (wreck-track rec) -> doubles
	;a thing's track, made the first time it is wanted: never moved, the
	;ground under it not asked for, as if asked a world away
	(unless (defq track (elem-get rec +rec_track))
		(elem-set rec +rec_track (setq track (cat (const (doubles +double_0 +double_0 +double_0 +double_0 +double_0
			+double_0 (n2d 1000000000) +double_0))))))
	track)

(defun wreck-tipped (rec was)
	; (wreck-tipped rec was)
	;a thing tipped off what held it, or fallen since, so it may be again
	(elem-set (wreck-track rec) +track_tipped (if was +double_1 +double_0)))

(defun wreck-tipped? (rec)
	; (wreck-tipped? rec) -> :t | :nil
	;was it tipped, and has it not fallen since
	(and (defq track (elem-get rec +rec_track)) (= (elem-get track +track_tipped) +double_1)))

(defun wreck-weightless? (this)
	; (wreck-weightless? this) -> :t | :nil
	;is nothing pulling on it and is there no floor, as in space: what is
	;loose is not slowed, never comes to rest, and drifts on
	(nor (get :floor this) (get :pull this) (some (# (/= %0 +double_0)) (get :gravity this))))

(defun wreck-legs (this rec)
	; (wreck-legs this rec) -> (box ...)
	;the boxes, (lo hi), as it was built, a patch of a storey is of, one of
	;its walls along each face and one of its floor, if it is not filled
	;well by the one round it all, +leg_waste; else none
	(defq slot (elem-get rec +rec_slot) d (elem-get slot +whole_det) mass (elem-get (get :masses this) d) lohi (elem-get (elem-get (get :details this) d) +det_lohi))
	(enum-bind +mass mass ni nj perim)
	(defq walls (* perim (elem-get mass +mass_floors))
		;the walls along z1, x1, z0 and x0, as (wreck-wall-bay) has them, and
		;the floor
		faces (list (list) (list) (list) (list) (list)) ends (list ni (+ ni nj) (+ ni ni nj) perim))
	(each (lambda (p)
			(push (elem-get faces (if (< p walls) (progn (defq k (% p perim)) (some (# (if (< k %0) (!))) ends)) 4)) p))
		(elem-get slot +whole_parts))
	(defq boxes (map (# (wreck-box lohi %0)) (filter (const nempty?) faces)) size (lambda ((lo hi)) (reduce (const *) (nums-sub hi lo))))
	(if (and (> (length boxes) 1) (< (reduce (# (+ %0 (size %1))) boxes +double_0) (* (reduce (const *) (elem-get rec +rec_dims)) +leg_waste))) boxes '()))

(defun wreck-legged (this thing rec)
	; (wreck-legged this thing rec)
	;a patch come loose, one box till now, of the few that fit it,
	;(wreck-legs), if those are less: what flies through where there is
	;none of it goes by, and what hits an end of it turns it
	(defq world (get :world this))
	(when (. world :body thing)
		(when (nempty? (defq boxes (wreck-legs this rec)))
			(defq mid (elem-get rec +rec_origin))
			(. world :shape thing :nil)
			(each (lambda ((lo hi))
					(bind '(hx hy hz) (nums-scale (nums-sub hi lo) (* +double_1/2 +shrink)))
					(. world :part thing (list :box hx hy hz) :nil (nums-sub (nums-scale (nums-add lo hi) +double_1/2) mid)))
				boxes))))

(defun wreck-loosen (this thing rec)
	; (wreck-loosen this thing rec)
	;a thing one of those that move, as fast as it goes: what the wreck
	;pulls it by, and what it meets to turn it; a patch by boxes that fit
	;it, (wreck-legged)
	(defq world (get :world this) mover (. world :mover) dims (elem-get rec +rec_dims))
	(if (= (first rec) +rung_patch) (wreck-legged this thing rec))
	(. mover :set thing :accel (get :gravity this) :bounce +bounce :grind +grind
		;one of boxes off its middle is as hard to turn as the one round it
		:gyre (if (. world :body thing) (* +gyre (get :unit this)) (sqrt (* (nums-dot dims dims) +leg_gyre))) :drag (if (get :floor this) +drag +double_0)
		;what is small, on a floor, comes to rest where it fell to
		:settle (if (and (get :floor this) (or (within (first rec) +rung_small) (= (first rec) +rung_size))) (elem-get (get :tuned this) (const (- +mk_settle_speed +mk_tuned_first))) +double_0))
	(elem-set rec +rec_state :moving)
	(defq track (wreck-track rec) v (. mover :vel thing))
	(elem-set track +track_vx (first v)) (elem-set track +track_vy (second v)) (elem-set track +track_vz (third v))
	(elem-set track +track_rest +double_0))

(defun wreck-wake (this thing rec vel &optional turn)
	; (wreck-wake this thing rec vel [turn])
	;a thing awake and falling, a velocity added to what it has, at rest
	;none, and a spin if said, else none, the wreck's gravity, (:gravity),
	;and what it meets to turn it. A section that is no one solid thing,
	;(:apart?), goes as its leaves, each with that velocity
	(defq world (get :world this) mover (. world :mover) was (elem-get rec +rec_state))
	(if (eql was :still) (wreck-dirty this rec))
	(wreck-unrubble this rec)
	(wreck-unhold this thing rec)
	(. world :wake thing)
	(. mover :push thing vel)
	(. mover :spin thing (ifn turn (const (doubles +double_0 +double_0 +double_0))))
	(wreck-loosen this thing rec)
	(elem-set rec +rec_moved (get :now this))
	;what lay on it falls with it, if it stood, (wreck-islands), never
	;for a piece new made, nothing yet on it
	(unless (find was '(:moving :new :falling)) (wreck-went this thing))
	;once among those that move, though it is pushed again
	(unless (eql was :moving)
		(push (get :moving this) thing)
		(and (within (first rec) +rung_section) (. this :apart? rec) (. this :break thing))))

(defun wreck-whole-key (b n)
	; (wreck-whole-key b n) -> num
	;building n of block b as what rubble lies on, (wreck-fixed-key)
	(- -1 (* b 256) n))

(defun wreck-fixed-key (this o)
	; (wreck-fixed-key this o) -> :nil | num
	;a building whole, or what else of the app's is fixed, by its body, as
	;what rubble lies on is kept, (wreck-link): under 0, no thing's number,
	;(:fixed_key)
	(. this :fixed_key o))

(defun wreck-on? (this thing)
	; (wreck-on? this thing) -> :t | :nil | way
	;is a thing held by what is under its box, (wreck-bbox): in a slab of
	;it, a little in from its sides, from +stand_up over its foot to
	;+stand_down under, the ground, a plinth, a building whole or what else
	;is fixed, (:fixed_types), holding it, or other parts still reaching lower than its foot,
	;not those beside it nor those falling past, holding it only if its
	;middle is over the span of them under it, as its weight is: :nil if
	;nothing is under it, else the way, x z, its middle is off that span,
	;the way it tips; :on_by the parts under it, or the buildings whole
	;and what else is fixed, (wreck-fixed-key), none if the ground or a
	;plinth holds it
	(defq world (get :world this) recs (get :recs this) rec (elem-get recs thing) by (list))
	(def this :on_by by)
	(bind '(lo hi) (wreck-bbox this thing rec))
	(bind '(up down in lower grow) (nums-scale (const (doubles +stand_up +stand_down +stand_in +stand_lower +stand_grow)) (get :unit this)))
	(defq region (list :box (max in (- (* (- (first hi) (first lo)) +double_1/2) in))
			(* (+ up down) +double_1/2)
			(max in (- (* (- (third hi) (third lo)) +double_1/2) in)))
		at (doubles (* (+ (first lo) (first hi)) +double_1/2) (+ (second lo) (* (- up down) +double_1/2))
			(* (+ (third lo) (third hi)) +double_1/2))
		foot (- (second lo) lower))
	(cond
		;the ground, a plinth or what else is fixed under it holds it, a
		;building whole only if it is on its top, not against its side
		((nempty? (defq fixed (filter (lambda ((o &ignore))
					(or (not (defq top (. (get :whole_tops this) :find o))) (< top (+ (second lo) up))))
				(. world :within region at (get :fixed_types this)))))
			(defq keys (map (lambda ((o &ignore)) (wreck-fixed-key this o)) fixed))
			(if (every (# %0) keys) (each (# (push by %0)) keys))
			:t)
		;parts looked for +stand_grow wider, as a body is +shrink of its part,
		;those whose part's own box reaches into the slab under it kept
		(:t (defq xa (+ (first lo) in) xb (- (first hi) in) za (+ (third lo) in) zb (- (third hi) in)
				ya (- (second lo) down) top_most (+ (second lo) down) mid_twice (+ (second lo) (second hi)))
			;the span of those under it, each clipped to its footprint
			(defq sx0 :nil sx1 :nil sz0 :nil sz1 :nil)
			(each (lambda ((o &ignore))
					(and (/= o thing) (< o (length recs)) (defq r (elem-get recs o)) (find (elem-get r +rec_state) '(:still :shake))
						(bind '(olo ohi) (wreck-bbox this o r))
						(< (second olo) foot) (> (second ohi) ya)
						;under it, not beside it: what stands as built by its top,
						;what lies by its middle lower than the thing's
						(if (elem-get r +rec_mass) (< (second ohi) top_most) (< (+ (second olo) (second ohi)) mid_twice))
						(< (first olo) xb) (> (first ohi) xa) (< (third olo) zb) (> (third ohi) za)
						(push by o)
						(setq sx0 (min (ifn sx0 (first ohi)) (max (first olo) xa)) sx1 (max (ifn sx1 (first olo)) (min (first ohi) xb))
							sz0 (min (ifn sz0 (third ohi)) (max (third olo) za)) sz1 (max (ifn sz1 (third olo)) (min (third ohi) zb)))))
				(. world :within (list :box (+ (second region) grow) (+ (third region) grow) (+ (elem-get region 3) grow))
					at (get :loose_types this)))
			(cond
				((not sx0) :nil)
				(:t (defq mx (* (+ (first lo) (first hi)) +double_1/2) mz (* (+ (third lo) (third hi)) +double_1/2)
						dx (cond ((< mx sx0) (- mx sx0)) ((> mx sx1) (- mx sx1)) (+double_0))
						dz (cond ((< mz sz0) (- mz sz0)) ((> mz sz1) (- mz sz1)) (+double_0)))
					(if (and (= dx +double_0) (= dz +double_0)) :t (doubles dx dz)))))))

(defun wreck-gone (this thing rec)
	; (wreck-gone this thing rec)
	;a thing no more, the still looked at again, (wreck-stands)
	(defq state (elem-get rec +rec_state))
	(when (or (eql state :still) (eql state :shake))
		(wreck-went this thing)
		(elem-set rec +rec_state :gone))
	(if (eql state :still) (wreck-dirty this rec))
	(wreck-unhold this thing rec)
	(wreck-unrubble this rec)
	;no more among those that move, if it was, so not left where it went
	;and come to rest there, out of the world, its number another's
	(if (eql state :moving) (def this :moving (filter (# (/= %0 thing)) (get :moving this))))
	(elem-set rec +rec_state :gone)
	(. (get :world this) :remove thing))

(defun wreck-puff (this thing rec &optional glass)
	; (wreck-puff this thing rec [glass])
	;a piece gone, for the app to show as it likes, (:dusted), its
	;particles: where it was, its size, how fast it went, if leaves, a
	;whole's box as it lay, (dims turn), and if glass, a window's pane
	;burst
	(defq mover (. (get :world this) :mover) p (cat (. mover :place thing)) v (cat (. mover :vel thing))
		dims (elem-get rec +rec_dims) leafy (. this :leafy? (elem-get rec +rec_kind))
		box (if (within (first rec) +rung_whole) (list dims (. mover :turned thing))))
	(wreck-gone this thing rec)
	(push (get :dusted this) (list p (reduce max dims) v leafy box glass)))

(defun wreck-pulverise? (this blast)
	; (wreck-pulverise? this blast) -> :t | :nil
	;is this a blast bigger than a shot's, a missile's, which makes dust of
	;what it breaks, and not parts that would break again as they land: one
	;that reaches further than the app says its shots do, (:shots)
	(and blast (> (get :blast_reach this) (get :shot_reach this))))

(defun wreck-adrift? (this rec)
	; (wreck-adrift? this rec) -> :t | :nil
	;is this a mass whole and loose with no floor to land on, which a
	;shot's blast opens into its parts and a missile's makes dust of, all
	;of it
	(and (= (first rec) +rung_mass) (not (elem-get rec +rec_mass)) (not (get :floor this))))

(defun wreck-strayed (this)
	; (wreck-strayed this)
	;what drifts, (wreck-weightless?), gone once it is as far any way from
	;where it stood as (:floor) says a thing falls before it is lost, a puff
	;of dust if the app sees it go, (:seen?)
	(defq recs (get :recs this) mover (. (get :world this) :mover) far (get :lost_under this))
	(each (lambda (thing)
			(defq rec (elem-get recs thing) p (. mover :place thing))
			(enum-bind +rec rec origin lay)
			(if (> (vec-dist p (if lay (first lay) origin)) far)
				(if (. this :seen? p) (wreck-puff this thing rec) (wreck-gone this thing rec))))
		(cat (get :moving this))))

(defun wreck-spares? (this rec)
	; (wreck-spares? this rec) -> :t | :nil
	;has a section or a leaf a leaf of a shape the app has spared, (:spare)
	(defq spared (get :spared this))
	(and (nempty? spared) (within (first rec) +rung_small)
		(some (lambda ((key &ignore)) (if (find key spared) :t)) (wreck-groups this rec))))

(defun wreck-part-spares? (this det part)
	; (wreck-part-spares? this det part) -> :t | :nil
	;as (wreck-spares?), of a part not made yet, a section's node or a leaf
	;of one, (wreck-leaves)
	(defq spared (get :spared this) keys (elem-get det +det_keys))
	(and (nempty? spared)
		(some (# (if (find (elem-get keys (last %0)) spared) :t)) (if (num? (second part)) (list part) (wreck-leaves det part)))))

(defun wreck-thin (this &optional room)
	; (wreck-thin this [room])
	;more moving than +moving_most, less the room for more if asked: so many
	;over of the sections and leaves moving puffed to dust, (wreck-puff),
	;those out of the app's view first, (:seen?), then the lowest,
	;then the longest moving, never a whole, a storey, a patch or a mass, the
	;top of a fall, nor what is spared, (wreck-spares?); no more than +thin_most a step, the rest the next, so a
	;fall broken into thousands at once halts nothing
	(defq moving (get :moving this) over (min +thin_most (- (+ (length moving) (ifn room 0)) +moving_most)))
	(when (> over 0)
		(defq recs (get :recs this) mover (. (get :world this) :mover) now (get :now this) keyed (list) gone (Fset 101))
		(each (lambda (thing)
				(defq rec (elem-get recs thing))
				(when (and (within (first rec) +rung_small) (not (wreck-spares? this rec)))
					(defq p (. mover :place thing))
					(push keyed (list (+ (if (. this :seen? p) +thin_seen +double_0) (second p)
						(* (- (elem-get rec +rec_moved) now) +thin_age)) thing)))
				(task-slice))
			moving)
		(each! (lambda ((& thing))
				(wreck-puff this thing (elem-get recs thing))
				(. gone :insert thing)
				(task-slice))
			(list (sort keyed (lambda ((a &) (b &)) (cond ((< a b) -1) ((> a b) 1) (0))))) 0 (min over (length keyed)))
		(def this :moving (filter (# (not (. gone :find %0))) moving))))

(defun wreck-room (this)
	; (wreck-room this)
	;room made among what moves for what a blast of :blast_reach throws,
	;what is out of the app's view the first to go, (wreck-thin), of the
	;wreck that takes what comes loose of this, if one does
	(wreck-thin (ifn (get :beside this) this) (if (wreck-pulverise? this :t) +room_missile +room_shot)))

(defun wreck-boxed (this rec)
	; (wreck-boxed this rec) -> :nil | (mid turn dims)
	;a thing about to be made given the box of its own leaves if one turned
	;is less, (wreck-fit), its size that box's and its leaves in it, about 0
	(when (defq lay (wreck-fit this (defq groups (wreck-groups this rec)) (elem-get rec +rec_dims)))
		(wreck-laid groups lay)
		(elem-set rec +rec_dims (third lay))
		(elem-set rec +rec_origin (const (doubles +double_0 +double_0 +double_0)))
		(elem-set rec +rec_lay lay)
		lay))

(defun wreck-stand (this mid dims rung slot mass cell id)
	; (wreck-stand this mid dims rung slot mass cell id) -> thing
	;a part of a building standing where it is, asleep, among the still of
	;its storeys' meshes, its box its own
	(defq lay :nil rec (list rung slot mass cell id dims (get :kind_plain this)
			:still :nil :nil :nil +double_0 :nil :nil :nil))
	;a section with a leaf that does not fill its box in one of its own,
	;(wreck-boxed), the rest's leaves not asked for till they move
	(when (within rung +rung_section)
		(defq keys (elem-get (elem-get (get :details this) (elem-get mass +mass_det)) +det_keys))
		(if (some (lambda ((k & &)) (. this :leaf_verts (elem-get keys k))) (partition (second slot) 3)) (setq lay (wreck-boxed this rec))))
	(if lay (bind '(mid & dims) lay))
	(defq world (get :world this) half (nums-scale dims (* +double_1/2 +shrink))
		thing (. world :add :part mid (list :box (first half) (second half) (third half)) :type +type_part
			:spin (cat +still_spin (if lay (second lay) (quat-unity))) :mass (* (first dims) (second dims) (third dims) (get :density this)) :spin_top +tumble_most))
	;its origin its own, the world holding mid as its place, moved
	(unless lay (elem-set rec +rec_origin (cat mid)))
	(. world :sleep thing)
	(wreck-rec this thing rec)
	(wreck-still this thing rec :storey)
	(wreck-mirror this thing rec)
	thing)

(defun wreck-section-stand (this det mass p id)
	; (wreck-section-stand this det mass p id)
	;section p of a mass standing in its cell
	(defq node (wreck-node det mass p))
	(bind '(lo hi) (slice node +slot_lo +slot_size))
	(defq walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)) wall (< p walls)
		thing (wreck-stand this (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) (if wall +rung_wall +rung_floor)
			node mass (if wall p (- p walls)) id))
	(elem-set (elem-get mass (if wall +mass_wcells +mass_bcells)) (if wall p (- p walls)) thing))

(defun wreck-whole-stand (this det mass j id ps rung &optional box)
	; (wreck-whole-stand this det mass j id ps rung [box])
	;sections ps of a mass standing whole, one thing in all their cells:
	;rung +rung_mass the mass, j -1, +rung_storey storey j, +rung_patch a
	;patch of it; its box round them, (wreck-box), if not given; none if ps
	;is empty
	(defq walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)))
	(when (nempty? ps)
		(bind '(lo hi) (ifn box (wreck-box (elem-get det +det_lohi) ps)))
		(defq thing (wreck-stand this (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) rung
				(list (case rung (+rung_mass :mass) (+rung_storey :storey) (:t :patch)) :nil 0 lo hi (elem-get mass +mass_det) j ps) mass j id))
		(each (# (elem-set (elem-get mass (if (< %0 walls) +mass_wcells +mass_bcells)) (if (< %0 walls) %0 (- %0 walls)) thing)) ps)))

(defun wreck-parts-in (rec)
	; (wreck-parts-in rec) -> num
	;how many sections or leaves a part is of, a whole its own
	(if (within (first rec) +rung_whole) (length (elem-get (elem-get rec +rec_slot) +whole_parts)) 1))

(defun wreck-levels ()
	; (wreck-levels) -> (num ...)
	;a count of none for each rung, and for all of an app's own
	(map! (const (lambda () 0)) '() 0 (inc +rung_size)))

(defun wreck-loose-dust? (cell)
	; (wreck-loose-dust? cell) -> :t | :nil
	;is a section of a cell, knocked loose by a missile's blast, dust, not
	;thrown whole, one in +pulverise_loose of them: the same each time it
	;is asked, as it is opened and as it is blasted
	(/= (% (>>> (* (+ cell 11) 40503) 5) +pulverise_loose) 0))

(defun wreck-section-dust? (this det mass p blast)
	; (wreck-section-dust? this det mass p blast) -> :nil | (lo hi mid)
	;would a missile's blast, at blast, knock section p of a mass loose and
	;make dust of it, not near enough to break it nor out of its reach: its
	;box and its middle if so; never one with a leaf spared
	(defq lohi (elem-get det +det_lohi) o (* p +lohi_size) walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)))
	(and (wreck-pulverise? this blast) (wreck-loose-dust? (if (< p walls) p (- p walls)))
		(defq lo (slice lohi o (+ o +lohi_hi_first)) hi (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size)) mid (nums-scale (nums-add lo hi) +double_1/2))
		(<= +blast_break (/ (vec-dist blast mid) (get :blast_reach this)) +double_1)
		(not (wreck-part-spares? this det (wreck-node det mass p)))
		(list lo hi mid)))

(defun wreck-dusty? (this rec blast)
	; (wreck-dusty? this rec blast) -> :t | :nil
	;a whole that would open into its sections, half of them or more dust
	;by a blast to come, (wreck-section-dust?)
	(defq mass (elem-get rec +rec_mass) det (elem-get (get :details this) (elem-get mass +mass_det)) ps (elem-get (elem-get rec +rec_slot) +whole_parts))
	(and (wreck-pulverise? this blast) (<= (length ps) +patch_least)
		(>= (* 2 (length (filter (# (wreck-section-dust? this det mass %0 blast)) ps))) (length ps))))

(defun wreck-section-open (this det mass p id blast)
	; (wreck-section-open this det mass p id blast)
	;section p of a whole just opened standing in its cell, but one a
	;missile's blast, at blast, would knock loose and make dust of a puff
	;of it at once, its cell left empty, never made a body to be gone the
	;same step
	(cond
		((defq gone (wreck-section-dust? this det mass p blast))
			(bind '(lo hi mid) gone)
			(push (get :dusted this) (list mid (reduce max (nums-sub hi lo)) (doubles +double_0 +double_0 +double_0) :nil :nil :nil)))
		(:t (wreck-section-stand this det mass p id))))

(defun wreck-parts (this det ps at)
	; (wreck-parts this det ps at) -> ((p ...) ...)
	;what sections ps of a storey, or of a patch of it, open into: big
	;patches, +patch_big a side, and only those of them a blast at a place
	;reaches, if one does, or if there is but one, small ones, +patch_side:
	;so the far side of a storey hit is a few things, not hundreds
	(defq big (wreck-patches det ps +patch_big))
	(if (= (length big) 1)
		(wreck-patches det ps +patch_side)
		(reduce (lambda (out part)
				(if (and at (progn (bind '(lo hi) (wreck-box (elem-get det +det_lohi) part))
						(< (vec-length (nums-max (nums-max (nums-sub lo at) (nums-sub at hi)) (const (doubles +double_0 +double_0 +double_0))))
							(get :blast_reach this))))
					(cat out (wreck-patches det part +patch_side))
					(push out part)))
			big (list))))

(defun wreck-open (this thing rec &optional blast ready)
	; (wreck-open this thing rec [blast ready])
	;a whole standing broken open where it stands, each part whole and
	;asleep: a mass into its storeys, a storey into its patches, or its
	;sections if it has few, a big patch into small ones, a small one into
	;its sections, (wreck-parts); by a blast, at blast, the finer near it,
	;and a missile's, some of those sections dust, (wreck-section-open),
	;none yet if it is to come, ready, (:ready)
	(enum-bind +rec rec mass id)
	(defq j (elem-get rec +rec_cell)
		det (elem-get (get :details this) (elem-get mass +mass_det)) ps (elem-get (elem-get rec +rec_slot) +whole_parts)
		parts (if (and (/= (first rec) +rung_mass) (> (length ps) +patch_least)) (wreck-parts this det ps blast) '()) dusted (if ready :nil blast))
	(wreck-hand this thing)
	(wreck-gone this thing rec)
	(cond
		((= (first rec) +rung_mass)
			(enum-bind +det det srows sboxes)
			(times (elem-get mass +mass_floors) (wreck-whole-stand this det mass (!) id (elem-get srows (!)) +rung_storey (elem-get sboxes (!)))))
		((> (length parts) 1)
			(each (# (if (> (length %0) 1)
					(wreck-whole-stand this det mass j id %0 +rung_patch)
					(wreck-section-open this det mass (first %0) id dusted)))
				parts))
		((each (# (wreck-section-open this det mass %0 id dusted)) ps))))

(defun wreck-wall-bay (ni nj k)
	; (wreck-wall-bay ni nj k) -> c
	;the bay square of a storey's floor at the foot of wall cell k, the
	;walls round a mass's faces as (wreck-tree) is given them: along z1 from
	;x0, down x1 from z1, back along z0 from x1, up x0 from z0
	(cond
		((< k ni) (+ k (* (dec nj) ni)))
		((< k (+ ni nj)) (+ (dec ni) (* (- (+ ni nj -1) k) ni)))
		((< k (+ ni ni nj)) (- (+ ni ni nj -1) k))
		((* (- k ni ni nj) ni))))

(defun wreck-bay-walls (ni nj c)
	; (wreck-bay-walls ni nj c) -> (k ...)
	;the wall cells along the side of bay square c of a floor, none if it
	;is not at an edge, two at a corner, (wreck-wall-bay)
	(defq i (% c ni) jz (/ c ni) out (list))
	(if (= jz (dec nj)) (push out i))
	(if (= i (dec ni)) (push out (+ ni (- nj 1 jz))))
	(if (= jz 0) (push out (+ ni nj (- ni 1 i))))
	(if (= i 0) (push out (+ ni ni nj jz)))
	out)

(defun wreck-cell-holder (mass p)
	; (wreck-cell-holder mass p) -> thing | -1
	;what holds cell p of a mass, -1 if nothing stands there
	(defq walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)))
	(if (< p walls) (elem-get (elem-get mass +mass_wcells) p) (elem-get (elem-get mass +mass_bcells) (- p walls))))

(defun wreck-joins (perim floors ni nj)
	; (wreck-joins perim floors ni nj) -> (from to)
	;what each cell of a mass is joined to, its walls then its floors' bays,
	;those of cell k numbers from k of from up to k + 1 of to: a wall cell
	;to those beside it in its ring and over and under it, a bay square to
	;those beside it in its floor, and one at an edge to the walls along it
	;of its storey and the storey over it, (wreck-bay-walls): made once for
	;all masses of as many each way
	(defq key (+ (<< floors 32) (<< ni 16) nj))
	(unless (defq got (. *wreck_joins* :find key))
		(defq n (* ni nj) walls (* perim floors) from (nums 0) to (nums))
		(each! (lambda ()
				(defq p (!) j (/ p perim) k (% p perim) row (* j perim) c (+ walls (wreck-wall-bay ni nj k)))
				(push to (+ row (% (inc k) perim)) (+ row (% (+ k perim -1) perim)) (+ c (* j n)))
				(if (> j 0) (push to (- p perim) (+ c (* (dec j) n))))
				(if (< (inc j) floors) (push to (+ p perim)))
				(push from (length to)))
			'() 0 walls)
		(each! (lambda ()
				(defq q (!) p (+ walls q) j (/ q n) c (% q n) i (% c ni) l (/ c ni))
				(if (> i 0) (push to (dec p)))
				(if (< (inc i) ni) (push to (inc p)))
				(if (> l 0) (push to (- p ni)))
				(if (< (inc l) nj) (push to (+ p ni)))
				(each (lambda (k)
						(push to (+ (* j perim) k))
						(if (< (inc j) floors) (push to (+ (* (inc j) perim) k))))
					(wreck-bay-walls ni nj c))
				(push from (length to)))
			'() 0 (* n floors))
		(. *wreck_joins* :insert key (setq got (list from to))))
	got)

(defun wreck-joined-cells (perim floors wcells bcells ni nj anchors)
	; (wreck-joined-cells perim floors wcells bcells ni nj anchors) -> nums
	;of each cell of a mass, its walls then its floors' bays, 1 if it is
	;held, 0 if not, by the joined rule, as in space, where nothing is
	;held up by what is under it: a cell standing is held if it is joined
	;to one of the anchors, cells numbered so, through those standing, by
	;two ways at least, so one hung by a single join tears off,
	;(wreck-joins), done in VP, (wreck-walk)
	(bind '(from to) (wreck-joins perim floors ni nj))
	(wreck-walk from to (cat wcells bcells) (apply (const nums) anchors)))

(defun wreck-ring (this mass j)
	; (wreck-ring this mass j) -> (count u v)
	;how many wall cells of storey j's ring stand, and the middle of them,
	;in bays from the ring's corner, (wreck-wall-bay), summed, if not all
	;do: kept till one is lost, (wreck-stale)
	(defq rings (get :rings this) key (+ (* (elem-get mass +mass_det) 256) j))
	(unless (defq got (. rings :find key))
		(bind '(perim floors wcells & ni nj &ignore) mass)
		(defq row (slice wcells (* j perim) (* (inc j) perim)) c 0 u +double_0 v +double_0)
		(each (# (if (/= %0 -1) (++ c))) row)
		(if (< 0 c perim)
			(each (lambda (h)
					(when (/= h -1)
						(defq k (!))
						(cond
							((< k ni) (setq u (+ u (n2d k) +double_1/2) v (+ v (n2d nj))))
							((< k (+ ni nj)) (setq u (+ u (n2d ni)) v (+ v (n2d (- (+ ni nj) k)) (neg +double_1/2))))
							((< k (+ ni ni nj)) (setq u (+ u (n2d (- (+ ni ni nj) k)) (neg +double_1/2))))
							((setq v (+ v (n2d (- k ni ni nj)) +double_1/2))))))
				row))
		(. rings :insert key (setq got (list c u v))))
	got)

(defun wreck-weak (this mass)
	; (wreck-weak this mass) -> (j [(dx dz)])
	;the lowest storey of a mass whose wall ring cannot carry what stands
	;over it, of its own storeys and those of a mass on it, the mass's
	;floors if none: too little of it stands, +carry_share and
	;+load_storey more for each storey over it, or what stands is off to
	;one side, its middle further than +load_off of half the ring's width
	;from the ring's; and the way the ring's middle is off it, to tip what
	;falls: kept till what stands changes, (wreck-stands)
	(defq d (elem-get mass +mass_det) key (- -1 d) cache (get :reach this))
	(unless (defq got (. cache :find key))
		(bind '(perim floors wcells & ni nj & & (& & dx dz)) mass)
		(defq counts (nums) top -1 extra 0 on 0 hu (* (n2d ni) +double_1/2) hv (* (n2d nj) +double_1/2)
			got (list floors))
		(times floors
			(defq c (first (wreck-ring this mass (!))))
			(push counts c)
			(if (> c 0) (setq top (!))))
		;a mass standing on this one, top then one past its last storey, not
		;the topmost that stands
		(each (lambda (up)
				(when (eql (elem-get up +mass_low) d)
					(bind '(up_perim up_floors up_wcells &ignore) up)
					(if (some! (# (/= %0 -1)) (list up_wcells) :nil 0 up_perim)
						(setq extra (+ extra up_floors) top floors on 1))))
			(get :masses this))
		(defq j -1)
		(while (< (setq j (inc j)) top)
			(defq c (elem-get counts j) above (+ (- top j on) extra)
				need (* (min +load_most (+ +carry_share (* +load_storey (n2d above)))) (n2d perim))
				tip :nil)
			(when (< c perim)
				(when (> c 0)
					(bind '(& u v) (wreck-ring this mass j))
					(setq u (- hu (/ u (n2d c))) v (- hv (/ v (n2d c))))
					(if (or (/= u +double_0) (/= v +double_0)) (setq tip (list (* u dx) (* v dz)))))
				(when (or (< (n2d c) need) (and tip (> (max (/ (abs u) hu) (/ (abs v) hv)) +load_off)))
					(setq got (list j tip) top j))))
		(. cache :insert key got))
	got)

(defun wreck-foot? (this mass k)
	; (wreck-foot? this mass k) -> :t | :nil
	;does the foot of first storey wall cell k of a mass stand: the ground,
	;or the roof of the mass under it, its bay square under the cell's
	;middle, so long as +carry_share of the wall ring of that mass's top
	;storey stands, for a roof carried across from a few walls carries
	;itself, never a mass on it
	(cond
		((not (defq low (elem-get mass +mass_low))) :t)
		((>= (first (wreck-weak this (defq under (elem-get (get :masses this) low)))) (elem-get under +mass_floors))
			(bind '(& lf & lb lni lnj & & (ax az dx dz)) under)
			(defq o (* k +lohi_size) lohi (elem-get (elem-get (get :details this) (elem-get mass +mass_det)) +det_lohi)
				x (* (+ (elem-get lohi o) (elem-get lohi (+ o +lohi_x1))) +double_1/2)
				z (* (+ (elem-get lohi (+ o +lohi_z0)) (elem-get lohi (+ o +lohi_z1))) +double_1/2)
				i (max 0 (min (dec lni) (n2i (floor (/ (- x ax) dx)))))
				jz (max 0 (min (dec lnj) (n2i (floor (/ (- z az) dz))))))
			(/= (elem-get lb (+ (* (dec lf) lni lnj) (* jz lni) i)) -1))))

(defun wreck-walled (this ni nj)
	; (wreck-walled this ni nj) -> nums
	;the bay square at the foot of each wall cell of a ring, (wreck-wall-bay),
	;made once for masses so many bays each way
	(defq key (+ (* ni 65536) nj) walled (get :walled this))
	(unless (defq got (. walled :find key))
		(. walled :insert key (setq got (nums)))
		(times (* 2 (+ ni nj)) (push got (wreck-wall-bay ni nj (!)))))
	got)

(defun wreck-ring-reach (this mass row)
	; (wreck-ring-reach this mass row) -> nums
	;of each cell of a storey's wall ring how many cells it is through
	;those standing from one that stands on the one under it, the first
	;storey's on its foot, (wreck-foot?), -1 if none or further than any
	;may be and be held, +carry_wall and one more, (wreck-spread-ring):
	;kept till a cell it goes by is lost, (wreck-stale)
	(defq key (+ (* (elem-get mass +mass_det) 256) (* row 2)) reach (get :reach this))
	(unless (defq got (. reach :find key))
		(bind '(perim & wcells &ignore) mass)
		(defq under wcells)
		(when (= row 0)
			(setq under (nums))
			(times perim (push under (if (and (/= (elem-get wcells (!)) -1) (wreck-foot? this mass (!))) 0 -1))))
		(. reach :insert key (setq got (wreck-spread-ring wcells (* row perim) under (* (max 0 (dec row)) perim) perim +carry_wall))))
	got)

(defun wreck-reach (this mass row bays)
	; (wreck-reach this mass row bays) -> nums
	;a storey's wall ring's, (wreck-ring-reach), or its floor's if bays, of
	;each bay square how many it is from one carried, +carry_bays and one
	;more at most: by a wall cell along its side that is itself carried
	;from under, never by walls hung over a hole, so the parts of a storey
	;do not hold each other up by their floors; or of a run unbroken
	;across the floor the short way, both its ends carried so, a span, not
	;an overhang, (wreck-spread-floor): kept as a ring's is
	(cond
		(bays
			(defq key (+ (* (elem-get mass +mass_det) 256) (* row 2) 1) reach (get :reach this))
			(unless (defq got (. reach :find key))
				(bind '(& & & bcells ni nj &ignore) mass)
				(. reach :insert key (setq got (wreck-spread-floor bcells (* row ni nj) (wreck-ring-reach this mass row)
					(wreck-walled this ni nj) ni nj +carry_bays))))
			got)
		((wreck-ring-reach this mass row))))

(defun wreck-lost-rows (lost)
	; (wreck-lost-rows lost) -> ((mass rows all) ...)
	;of the cells lost, each (mass ps), or (mass :all) of a mass whole gone,
	;the storeys they were in, each mass the once: rows a number of each
	;storey's wall ring and of its floor, the one after the other, 0 if none
	;of it was lost, 1 if some was but is held again, 2 if some is gone; all
	;:t if it went whole, its storeys lost since it was opened told too. A
	;blast loses hundreds of cells of a few storeys, so what is done for a
	;storey is done the once, not for each
	(defq seen (Fmap 31) out (list))
	(each (lambda ((mass ps))
			(bind '(perim floors wcells bcells ni nj d &ignore) mass)
			(unless (defq got (. seen :find d))
				(. seen :insert d (setq got (list mass (fill (nums) (* floors 2) 0) :nil)))
				(push out got))
			(cond
				((eql ps :all) (elem-set got +loss_all :t))
				(:t (defq rows (elem-get got +loss_rows) walls (* perim floors) n (* ni nj))
					(each (lambda (p)
							(defq on (if (< p walls) (* (/ p perim) 2) (inc (* (/ (- p walls) n) 2))))
							(when (< (elem-get rows on) 2)
								(elem-set rows on (if (= (if (< p walls) (elem-get wcells p) (elem-get bcells (- p walls))) -1) 2 1))))
						ps))))
		lost)
	out)

(defun wreck-stale (this lost)
	; (wreck-stale this lost)
	;what was worked out of the storeys cells lost were in or carried,
	;(wreck-reach), and how weak their masses are, (wreck-weak), let go of,
	;each mass and its storeys, (wreck-lost-rows): a wall ring's it and its
	;floor and those over it, a floor's itself; those of masses on a mass,
	;and the mass it is on
	(defq reach (get :reach this) rings (get :rings this) masses (get :masses this) drop (lambda (d row bays)
		(. reach :erase (+ (* d 256) (* row 2) bays))))
	(each (lambda ((mass rows all))
			(bind '(& floors & & & & d low &ignore) mass)
			(. reach :erase (- -1 d))
			(and low (>= low 0) (. reach :erase (- -1 low)))
			(each (lambda (up) (when (eql (elem-get up +mass_low) d) (drop (elem-get up +mass_det) 0 0) (drop (elem-get up +mass_det) 0 1) (. reach :erase (- -1 (elem-get up +mass_det))))) masses)
			(if all
				(times floors (drop d (!) 0) (drop d (!) 1) (. rings :erase (+ (* d 256) (!))))
				(each (lambda (how)
						(defq j (/ (!) 2))
						(cond
							((= how 0))
							((= (% (!) 2) 0)
								(. rings :erase (+ (* d 256) j))
								(drop d j 0) (drop d j 1) (drop d (inc j) 0) (drop d (inc j) 1))
							((drop d j 1))))
					rows)))
		lost))

(defun wreck-held? (mass row bays k reach)
	; (wreck-held? mass row bays k reach) -> :t | :nil
	;is cell k of a storey's wall ring, or of its floor if bays, carried, by
	;the ring's or floor's reach, (wreck-reach): a bay square by a wall at
	;its side or near enough one carried; a wall cell of the first storey on
	;its foot; another by the one under it or near enough one carried, over
	;a hole more than a storey deep only right beside it
	(defq r (elem-get reach k))
	(cond
		(bays (or (<= 0 r (const (inc +carry_bays)))
			(some (# (/= (elem-get (elem-get mass +mass_wcells) (+ (* row (elem-get mass +mass_perim)) %0)) -1)) (wreck-bay-walls (elem-get mass +mass_ni) (elem-get mass +mass_nj) k))))
		((= row 0) (= r 0))
		((<= 0 r (if (and (>= row 2) (= (elem-get (elem-get mass +mass_wcells) (+ (* (- row 2) (elem-get mass +mass_perim)) k)) -1)) 1 (const (inc +carry_wall)))))))

(defun wreck-row-loose (this mass row bays got)
	; (wreck-row-loose this mass row bays got)
	;the parts standing in a storey's wall ring, or its floor if bays, any
	;of whose cells there is not carried, (wreck-held?), put in the set got
	;to be asked, (wreck-carried?), all if it or one under it is too weak,
	;(wreck-weak)
	(bind '(perim floors wcells bcells ni nj &ignore) mass)
	(defq cells (if bays bcells wcells) n (if bays (* ni nj) perim) at (* row n) weak (first (wreck-weak this mass))
		weak (and (< weak floors) (<= weak row)))
	(cond
		(weak (each! (# (if (/= %0 -1) (. got :insert %0))) (list cells) at (+ at n)))
		;but few are not held at once, (wreck-unheld)
		(:t (defq reach (wreck-reach this mass row bays))
			(each (# (unless (wreck-held? mass row bays %0 reach) (. got :insert (elem-get cells (+ at %0)))))
				(wreck-unheld cells at reach (if bays (const (inc +carry_bays)) 0))))))

(defun wreck-joined (this mass &optional again)
	; (wreck-joined this mass [again]) -> :nil | nums
	;of each cell of a mass held by the joined rule, (wreck-joined-cells),
	;if the app anchors it, (:anchors), else :nil, it is rigged; worked out
	;again if asked, as cells are lost, else as it was last
	(defq d (elem-get mass +mass_det) joined (get :joined this) held (. joined :find d))
	(when (and (or again (not held)) (defq anchors (. this :anchors mass)))
		(bind '(perim floors wcells bcells ni nj &ignore) mass)
		(. joined :insert d (setq held (wreck-joined-cells perim floors wcells bcells ni nj anchors))))
	held)

(defun wreck-joined-carried (mass thing held)
	; (wreck-joined-carried mass thing held) -> :t | :nil | :open
	;is a part standing as built held by the joined rule, (wreck-joined):
	;all its cells, :t, none, :nil, or a whole only some of them, :open
	(bind '(perim floors wcells bcells &ignore) mass)
	(defq walls (* perim floors) all 0 on 0)
	(each (lambda (cells at)
			(each (lambda (c)
					(when (= c thing)
						(++ all)
						(if (= (elem-get held (+ at (!))) 1) (++ on))))
				cells))
		(list wcells bcells) (list 0 walls))
	(cond
		((= on 0) :nil)
		((= on all) :t)
		(:open)))

(defun wreck-rigged? (this thing rec)
	; (wreck-rigged? this thing rec) -> :t | :nil | :open | (dx dz)
	;is a part standing as built carried, by the rigging of its mass, not
	;by what boxes are under it: a wall cell stands on the wall cell under
	;it, a storey's floor on that storey's walls at its edges and carries
	;nothing, each joined to those beside it, a mass's first storey on its
	;foot, the ground, or the roof of the mass under it, (wreck-foot?).
	;+carry_share of its cells must be, (wreck-held?): so a storey on two
	;corners falls and one a shot took a few walls from stands, a wall cell
	;over a hole hangs between its neighbours, and a floor carried on one
	;side reaches a little out from it, never across. Over a storey too
	;weak to carry what stands over it, (wreck-weak), nothing is carried,
	;and tips the way the middle is off what stands of it. A storey or patch
	;whole only some of it carried, :open, to be opened into its parts, each
	;then asked
	(defq mass (elem-get rec +rec_mass) held 0)
	(bind '(perim floors wcells & ni nj &ignore) mass)
	(defq walls (* perim floors) n (* ni nj) cell (elem-get rec +rec_cell)
		ps (if (within (first rec) +rung_opened) (elem-get (elem-get rec +rec_slot) +whole_parts))
		row (case (first rec)
			(+rung_mass floors)
			((+rung_storey +rung_patch) (if (< (defq p (first ps)) walls) (/ p perim) (/ (- p walls) n)))
			(+rung_wall (/ cell perim))
			(:t (/ cell n)))
		weak (wreck-weak this mass))
	(cond
		((and (< (first weak) floors) (<= (first weak) row)) (second weak))
		((= (first rec) +rung_wall) (wreck-held? mass row :nil (% cell perim) (wreck-reach this mass row :nil)))
		((= (first rec) +rung_floor) (wreck-held? mass row :t (% cell n) (wreck-reach this mass row :t)))
		(:t (defq ring (wreck-reach this mass (if ps row 0) :nil) bays (if ps (wreck-reach this mass row :t)) all 0)
			(if ps
				(each (lambda (p)
						(++ all)
						(if (if (< p walls) (wreck-held? mass row :nil (% p perim) ring) (wreck-held? mass row :t (% (- p walls) n) bays)) (++ held)))
					ps)
				(times perim (when (= (elem-get wcells (!)) thing) (++ all) (if (= (elem-get ring (!)) 0) (++ held)))))
			(cond
				((< (n2d held) (max +double_1 (* +carry_share (n2d all)))) :nil)
				((and ps (< held all)) :open)
				(:t)))))

(defun wreck-carried? (this thing rec)
	; (wreck-carried? this thing rec) -> :t | :nil | :open | (dx dz)
	;is a part standing as built carried: by the joined rule if the app
	;anchors its mass, (wreck-joined-carried), else by its rigging,
	;(wreck-rigged?)
	(if (defq joined (wreck-joined this (elem-get rec +rec_mass)))
		(wreck-joined-carried (elem-get rec +rec_mass) thing joined)
		(wreck-rigged? this thing rec)))

(defun wreck-carrying (this lost got)
	; (wreck-carrying this lost got)
	;the parts standing as built that may have been carried by cells lost,
	;each mass and its storeys, (wreck-lost-rows), put in the set got: those not carried, (wreck-row-loose), of the wall ring and floor of each storey the
	;cells were in or stood under, (wreck-reach), as a floor is carried
	;across from its edges; and of a mass's top storey or the whole of
	;it, the first storey's walls of any mass on it; and of a mass with a
	;storey newly too weak to carry what stands over it, (wreck-weak), all
	;that stand from it up, and any mass on it; of a mass the app anchors,
	;all of its parts held no longer by the joined rule, (wreck-joined). A
	;cell held again, as a whole is opened into its parts, (wreck-open),
	;lost no longer
	(defq masses (get :masses this) rows (Fset 31) weaks (get :weaks this)
		row (lambda (mass j bays)
			(when (< j (elem-get mass +mass_floors))
				(defq key (+ (* (elem-get mass +mass_det) 256) (* j 2) (if bays 1 0)))
				(unless (. rows :find key)
					(. rows :insert key)
					(wreck-row-loose this mass j bays got))))
		on (lambda (mass)
			(each (lambda (up)
					(and (defq low (elem-get up +mass_low)) (= low (elem-get mass +mass_det))
						(row up 0 :nil)))
				masses)))
	(each (lambda ((mass lost_rows all))
			(cond
				;one the app anchors: all its parts any of whose cells are
				;no longer held, by the joined rule worked out again,
				;(wreck-joined)
				((defq held (wreck-joined this mass :t))
					(bind '(perim floors wcells bcells &ignore) mass)
					(each (lambda (cells at)
							(each (lambda (c) (and (/= c -1) (= (elem-get held (+ at (!))) 0) (. got :insert c))) cells))
						(list wcells bcells) (list 0 (* perim floors))))
				(:t (defq floors (elem-get mass +mass_floors))
					(if all (on mass))
					(each (lambda (how)
							(when (= how 2)
								;a wall cell carries its ring, its storey's floor and
								;the ring over it, a bay square its floor and the ring
								;over it
								(defq j (/ (!) 2) bays (= (% (!) 2) 1))
								(row mass j bays)
								(unless bays (row mass j :t))
								(row mass (inc j) :nil)
								(if (= j (dec floors)) (on mass))))
						lost_rows))))
		lost)
	(each (lambda ((mass &ignore))
			(bind '(& floors & & & & d &ignore) mass)
			(when (and (not (. this :anchors mass)) (< (defq j (first (wreck-weak this mass))) (ifn (. weaks :find d) floors)))
				(. weaks :insert d j)
				(push (get :weak_now this) (list mass j))))
		lost))

(defun wreck-box-near (this thing rec at)
	; (wreck-box-near this thing rec at) -> double
	;how far a place is from a part's box, turned as it lies
	(defq p (. (get :world this) :mover) c (. p :place thing) half (nums-scale (elem-get rec +rec_dims) +double_1/2)
		d (nums-max (nums-sub (nums-abs (quat-vec3-rot (quat-conj (. p :turned thing)) (nums-sub at c))) half)
			(const (doubles +double_0 +double_0 +double_0))))
	(vec-length d))

(defun wreck-sheltered? (this rec)
	; (wreck-sheltered? this rec) -> :nil | index
	;is a part of a mass that no blast breaks, (:shelter)
	(and (nempty? (defq sheltered (get :sheltered this))) (defq mass (elem-get rec +rec_mass)) (find (elem-get mass +mass_det) sheltered)))

(defun wreck-near-open (this at far &optional time)
	; (wreck-near-open this at far [time]) -> :t | :nil
	;the wholes a blast at a place reaches standing in their cells opened, a
	;mass into its storeys, a storey into its patches and they into
	;sections, till none it reaches is whole; a whole fallen or at rest is
	;as any other part. Of a blast yet to come, (:ready), till time us are
	;gone but always one, or a slow machine would never be done, :t if
	;there may be more, but those most of which it will make dust of, its
	;own to open, (wreck-section-open)
	(defq world (get :world this) recs (get :recs this) opened :t began (pii-time) more :nil one :nil)
	(while opened
		(setq opened :nil)
		(each (lambda ((thing &ignore))
				(and (< thing (length recs)) (defq rec (elem-get recs thing)) (within (first rec) +rung_whole)
					(eql (elem-get rec +rec_state) :still) (elem-get rec +rec_mass) (< (wreck-box-near this thing rec at) far)
					(not (wreck-sheltered? this rec))
					(cond
						((not time))
						((and one (>= (- (pii-time) began) time)) (setq more :t) :nil)
						((not (wreck-dusty? this rec at))))
					(setq opened :t one :t)
					(wreck-open this thing rec at (if time :ready))))
			(. world :near at (* far +blast_shake) +type_part))
		(if more (setq opened :nil)))
	more)

(defun wreck-tree-break (this thing rec blast &optional few)
	; (wreck-tree-break this thing rec blast [few])
	;a part a rung down as it falls or where it lies: a whole into its
	;sections, a section into its leaves, each placed where it was in it,
	;and with no floor, where what is loose drifts, a section of one leaf
	;is that leaf at once, nothing of it left to open,
	;thrown; no more than there is room for among those moving,
	;+moving_most, the rest one puff of dust as big as it, (:dusted), never
	;made only to be thinned, (wreck-thin); or no more than few, spread
	;through it, the rest gone, its dust the caller's, (wreck-crushed)
	(defq world (get :world this) mover (. world :mover) p (cat (. mover :place thing))
		q (. mover :turned thing) v (cat (. mover :vel thing))
		o (elem-get rec +rec_origin))
	(enum-bind +rec rec lay id)
	(defq storey (within (first rec) +rung_whole) slot (elem-get rec +rec_slot)
		d (if storey (elem-get slot +whole_det) (elem-get slot +slot_det)) det (elem-get (get :details this) d)
		parts (cond
			((not storey) (wreck-leaves det slot))
			((get :floor this) (wreck-row-nodes this slot))
			((map (# (if (= (second (elem-get %0 +wreck_node_leaves)) 1) (first (wreck-leaves det %0)) %0)) (wreck-row-nodes this slot)))))
	(wreck-gone this thing rec)
	;how it is turned from as it stood, about where its middle was, its box
	;not square to the building, (wreck-boxed)
	(if lay (setq q (quat-mul q (quat-conj (second lay))) o (first lay)))
	(defq room (- +moving_most (wreck-many this)) n (length parts))
	;few are the caller's to have made room for; what is spared is of them,
	;the first, room or no
	(if few (setq room few))
	(when (< room n)
		(defq kept (filter (# (wreck-part-spares? this det %0)) parts))
		(if few (setq parts (filter (lambda (&) (/= (/ (* (!) room) n) (/ (* (inc (!)) room) n))) parts)))
		(when (nempty? kept)
			(setq parts (cat kept (filter (# (not (wreck-part-spares? this det %0))) parts)) room (if few (length parts) (max room (length kept))))))
	(if (< room (length parts))
		(push (get :dusted this) (list p (reduce max (elem-get rec +rec_dims)) v :nil (if storey (list (elem-get rec +rec_dims) q)) :nil)))
	(each! (lambda (leaf)
			(bind '(& & & lo hi &ignore) leaf)
			;a leaf's second is which it is, a section's its slots
			(defq mid (nums-scale (nums-add lo hi) +double_1/2) dims (nums-sub hi lo) turn q single (num? (second leaf))
				piece_rec (list (cond (single +rung_leaf) ((eql (first leaf) :wall) +rung_wall) (+rung_floor)) leaf :nil -1 id dims (get :kind_plain this)
					:new :nil :nil :nil +double_0 :nil mid :nil))
			;its box as it is turned, if that is less, (wreck-boxed)
			(when (defq lay (wreck-boxed this piece_rec))
				(bind '(mid turn dims) lay)
				(setq turn (quat-mul q turn)))
			(defq at (nums-add p (quat-vec3-rot q (nums-sub mid o))) half (nums-scale dims (* +double_1/2 +shrink))
				piece (. world :add :part at (list :box (first half) (second half) (third half)) :type +type_part
					:spin (cat +still_spin turn) :mass (* (first dims) (second dims) (third dims) (get :density this)) :spin_top +tumble_most))
			(wreck-rec this piece piece_rec)
			;a leaf's kind its instance's
			(if single (elem-set piece_rec +rec_kind
				(first (nums-convert (slice (second (first (wreck-groups this piece_rec))) +inst_kind (inc +inst_kind)) (doubles)))))
			(wreck-wake this piece piece_rec (wreck-kick this v at blast) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
		(list parts) 0 (max 0 (min room (length parts)))))

(defun wreck-spin-pull (spin centre axis)
	; (wreck-spin-pull spin centre axis) -> (pull place velocity) -> acceleration
	;the pull of a frame that turns, spin radians a second about the axis,
	;a unit way, through centre, for (:gravity) of a wreck that lives in
	;it, as a station's ring does: out from the axis, as fast as it turns
	;squared and as far out, and across the way it moves, Coriolis, twice
	;as fast as it turns. In its frame what is let go falls out from the
	;axis and curves as it falls, as in the world it flies on straight. Its
	;numbers put in it as it is made, the scope being dynamic, and by exec
	;expanded and bound
	(exec `(lambda (p v)
		(defq r (nums-sub p ,centre) r (nums-sub r (nums-scale ,axis (nums-dot ,axis r))))
		(nums-sub (nums-scale r ,(* spin spin))
			(nums-scale (nums-cross ,axis v) ,(* +double_2 spin))))))

(defun wreck-blown (this thing rec at)
	; (wreck-blown this thing rec at) -> doubles
	;what a blast at a place adds to the velocity of a thing loose, its
	;throw, (wreck-kick), only that: one flying keeps what it had, never
	;given it twice; as the app throws a thing of its own, (:blown)
	(. this :blown rec (wreck-kick this (const (doubles +double_0 +double_0 +double_0)) (. (. (get :world this) :mover) :place thing) at)))

(defun wreck-pulverise (this thing rec blast)
	; (wreck-pulverise this thing rec blast)
	;a part fallen, or a section, gone in a puff of dust as big as it, but
	;one in +pulverise of the parts it is made of, thrown, as there is room
	;for them among those moving
	(defq mover (. (get :world this) :mover) slot (elem-get rec +rec_slot) whole (within (first rec) +rung_whole) dims (elem-get rec +rec_dims)
		n (if whole (length (elem-get slot +whole_parts)) (length (wreck-leaves (elem-get (get :details this) (elem-get slot +slot_det)) slot)))
		few (max 0 (min (/ (+ n (dec +pulverise)) +pulverise) (- +moving_most (wreck-many this)))))
	(cond
		((and (<= few 0) (not (wreck-spares? this rec))) (wreck-puff this thing rec))
		(:t (push (get :dusted this) (list (cat (. mover :place thing)) (reduce max dims) (cat (. mover :vel thing)) :nil
				(if whole (list dims (. mover :turned thing))) :nil))
			(wreck-tree-break this thing rec blast few))))

(defun wreck-puffs-join (this from)
	; (wreck-puffs-join this from)
	;the puffs of dust made since there were from of them, those near each
	;other, by the cells of +puff_cell they are in, made one as big as all
	;of them, going as they did: a blast that makes dust of hundreds shows
	;a cloud for each few metres of what went, not one for each thing, of
	;glass if any of it was
	(defq dusted (get :dusted this) out (slice dusted 0 from) cells (Fmap 101))
	(each! (lambda (puff)
			(bind '(at size v leafy box glass) puff)
			(cond
				((or leafy box) (push out puff))
				(:t (defq key (+ (n2i (floor (/ (first at) +puff_cell))) (* 65536 (n2i (floor (/ (second at) +puff_cell))))
						(* 4294967296 (n2i (floor (/ (third at) +puff_cell)))))
						half (nums-scale (const (doubles +double_1/2 +double_1/2 +double_1/2)) size) lo (nums-sub at half) hi (nums-add at half))
					(if (defq cell (. cells :find key))
						(progn (elem-set cell +joined_lo (nums-min (elem-get cell +joined_lo) lo)) (elem-set cell +joined_hi (nums-max (elem-get cell +joined_hi) hi))
							(elem-set cell +joined_vel (nums-add (elem-get cell +joined_vel) v)) (elem-set cell +joined_n (inc (elem-get cell +joined_n)))
							(if glass (elem-set cell +joined_glass :t)))
						(. cells :insert key (list lo hi v 1 glass))))))
		(list dusted) from)
	(. cells :each (lambda (& (lo hi v n glass))
		(push out (list (nums-scale (nums-add lo hi) +double_1/2) (reduce (const max) (nums-sub hi lo)) (nums-scale v (/ +double_1 (n2d n))) :nil :nil glass))))
	(def this :dusted out))

(defun wreck-break (this thing blast)
	; (wreck-break this thing blast) -> :t | :nil
	;a part a rung down: a whole standing in its cells opened, (wreck-open),
	;one fallen or at rest broken into its sections where it is, if there
	;is room for them among those moving, else to dust, a section
	;into its leaves, a leaf to dust if blasted, its glass shattered if a
	;window's; :nil if a leaf not blasted, or of a shape spared; one of the app's own rung its
	;own to break, (:break_own); a missile's blast making dust of
	;a section or a whole fallen at once, (wreck-pulverise), and of one
	;adrift, (wreck-adrift?), with nothing of it left
	(defq rec (elem-get (get :recs this) thing))
	(cond
		((>= (first rec) +rung_size) (. this :break_own thing rec blast) :t)
		((and (within (first rec) +rung_whole) (elem-get rec +rec_mass)) (wreck-open this thing rec) :t)
		((and (wreck-adrift? this rec) (wreck-pulverise? this blast)) (wreck-puff this thing rec) :t)
		((and (/= (first rec) +rung_leaf) (wreck-pulverise? this blast)) (wreck-pulverise this thing rec blast) :t)
		;a whole fallen with no room among those moving for all its
		;sections a puff of dust as big as it, (wreck-puff), never kept
		;whole to break on a pile later
		((and (within (first rec) +rung_whole)
				(> (+ (wreck-many this) (length (elem-get (elem-get rec +rec_slot) +whole_parts))) +moving_most))
			(wreck-puff this thing rec) :t)
		((within (first rec) +rung_section_first +rung_whole_last) (wreck-tree-break this thing rec blast) :t)
		((= (first rec) +rung_leaf)
			(when (and blast (not (wreck-spares? this rec)))
				(wreck-puff this thing rec (eql (first (elem-get rec +rec_slot)) :window))
				:t))))

(defun wreck-fall (this thing rec)
	; (wreck-fall this thing rec)
	;a still thing nothing holds let fall: rubble let fall so before and
	;come to rest, not fallen since, (:step), pinched by the sides of what
	;is round it, broken a rung down, a piece a puff of dust; else no more
	;of what stands or lies, what lay on it let go of too, (wreck-went),
	;and kept with its box for the end of the step, to fall with all that
	;falls near it, (wreck-clumps)
	(cond
		((and (not (elem-get rec +rec_mass)) (wreck-tipped? rec))
			(unless (wreck-break this thing :nil) (wreck-puff this thing rec)))
		(:t (wreck-tipped rec :t)
			(defq box (wreck-bbox this thing rec))
			(if (eql (elem-get rec +rec_state) :still) (wreck-dirty this rec))
			(wreck-unhold this thing rec)
			(elem-set rec +rec_state :falling)
			(wreck-went this thing)
			(push (get :fallers this) (list thing (cat (first box)) (cat (second box)))))))

(defun wreck-gap (this lows dy)
	; (wreck-gap this lows dy) -> double
	;how far boxes, each (thing lo hi), dy below where they are kept, may
	;fall before the first of them comes down on the ground, the top of a
	;building whole, or a part still
	(defq world (get :world this) recs (get :recs this) tops (get :whole_tops this) gap (const (n2d 1000)))
	(each (lambda ((& lo hi))
			(defq foot (- (second lo) dy) up (+ foot +stand_up) cx (* (+ (first lo) (first hi)) +double_1/2) cz (* (+ (third lo) (third hi)) +double_1/2)
				top (if (get :floor this) (. this :height cx cz) (const (n2d -1000000000))))
			(when (< top foot)
				(defq half (* (- up top) +double_1/2) at (doubles cx (- up half) cz)
					hx (max +stand_in (- (* (- (first hi) (first lo)) +double_1/2) +stand_in)) hz (max +stand_in (- (* (- (third hi) (third lo)) +double_1/2) +stand_in)))
				(each (lambda ((o &ignore)) (and (defq y (. tops :find o)) (< y up) (setq top (max top y))))
					(. world :within (list :box hx half hz) at +type_whole))
				(each (lambda ((o &ignore))
						(when (and (< o (length recs)) (defq r (elem-get recs o)) (find (elem-get r +rec_state) '(:still :shake)))
							(bind '(olo ohi) (wreck-bbox this o r))
							(and (< (defq y (second ohi)) up) (> y top) (< (first olo) (+ cx hx)) (> (first ohi) (- cx hx))
								(< (third olo) (+ cz hz)) (> (third ohi) (- cz hz)) (setq top y))))
					(. world :within (list :box (+ hx +double_1) half (+ hz +double_1)) at (get :loose_types this))))
			(setq gap (min gap (max +double_0 (- foot top)))))
		lows)
	gap)

(defun wreck-burst (this)
	; (wreck-burst this) -> num
	;how many parts of a storey of an island, or of a clump, a blast in the
	;air throws out of it: +isle_burst, or one in +pulverise of that if a
	;missile's
	(if (wreck-pulverise? this :t) (/ +isle_burst +pulverise) +isle_burst))

(defun wreck-clump (this got)
	; (wreck-clump this got)
	;things, each (thing lo hi), let fall as one, a clump: (dy vel far got
	;lows parts box isle), how far it has fallen and how fast, how far
	;it has to, (wreck-gap), its things, those of them lowest each so far
	;apart, that come down on what is under them first, its leaves by
	;their shapes, (key insts mesh), as they lay, the box round it, and
	;the island it lies on, if one let go of this step is under it,
	;falling with it, (wreck-drop), till the storey it lay in is crushed.
	;None of its things a body of the world as it falls, so a thousand are
	;as cheap as one
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) collide (. world :collide) bodies (get :bodies world)
		lo (second (first got)) hi (third (first got)) insts (Fmap 31) parts (list) cols (Fmap 101) lows (list)
		give (lambda (key f) (if (defq l (. insts :find key)) (push l f) (. insts :insert key (list f)))))
	(each (lambda (entry)
			(bind '(thing a b) entry)
			(defq rec (elem-get recs thing) slots (elem-get rec +rec_rubble))
			(setq lo (nums-min lo a) hi (nums-max hi b))
			(defq col (+ (n2i (floor (/ (+ (first a) (first b)) +clump_column))) (* 65536 (n2i (floor (/ (+ (third a) (third b)) +clump_column))))))
			(if (or (not (defq was (. cols :find col))) (< (second a) (second (second was)))) (. cols :insert col entry))
			(cond
				;rubble, its leaves as they lie in the rubble's buffers
				(slots
					(each (lambda ((key & &) (c at n)) (give key (slice (elem-get c +pile_insts) (* at +inst_size) (* (+ at n) +inst_size))))
						(wreck-groups this rec) slots)
					(wreck-unrubble this rec))
				(:t (bind '(p q) (wreck-pose mover thing rec))
					(each (lambda ((key src &)) (give key (wreck-place src p q))) (wreck-groups this rec))))
			(def world :bodied (- (get :bodied world) (length (. collide :bodies thing))))
			(. collide :detach thing)
			(elem-set bodies thing :nil)
			(task-slice))
		got)
	(. insts :each (lambda (key l) (push parts (list key (apply (const cat) l) :nil))))
	(. cols :each (lambda (& entry) (push lows entry)))
	(setq lows (sort lows (lambda ((& a &) (& b &)) (cond ((< (second a) (second b)) -1) ((> (second a) (second b)) 1) (0))))
		lows (slice lows 0 (min +clump_lows (length lows))))
	;an island let go of this step it lies on
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) isle (some (lambda (isle)
			(and (= (elem-get isle +isle_dy) +double_0) (nempty? (elem-get isle +isle_bands))
				(> (second lo) (- (first (last (elem-get isle +isle_bands))) +double_1/2))
				(some (lambda ((& & m j))
						(bind '(a b) (elem-get (elem-get (elem-get (get :details this) (elem-get m +mass_det)) +det_sboxes) j))
						(and (<= (first a) (first mid) (first b)) (<= (third a) (third mid) (third b))))
					(elem-get isle +isle_bands))
				isle))
		(get :isles this)))
	(push (get :clumps this) (list +double_0 +double_0 (if isle +double_0 (wreck-gap this lows +double_0)) got lows parts (list lo hi) isle)))

(defun wreck-parted (this got)
	; (wreck-parted this got)
	;things nothing holds, each (thing lo hi), of a wreck with no weight,
	;let go together: all of them off from the last blast, +parted_speed,
	;turning about their middle, so slowly they go as one, each a body yet;
	;dust, the smallest first, if there is no room among those moving
	(defq recs (get :recs this) mover (. (get :world this) :mover) from (get :blast_at this) lo (second (first got)) hi (third (first got)))
	(each (lambda ((& a b)) (setq lo (nums-min lo a) hi (nums-max hi b))) got)
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) away (if from (nums-sub mid from) (rnd-way)) far (vec-length away)
		vel (nums-scale (if (> far +double_1) (nums-scale away (/ +double_1 far)) (rnd-way)) +parted_speed)
		spin (nums-scale (rnd-way) (/ +parted_speed (max +double_10 (vec-dist lo hi)))))
	(each (lambda ((thing & &))
			(defq rec (elem-get recs thing))
			(if (and (within (first rec) +rung_small) (>= (wreck-many this) +moving_most))
				(wreck-puff this thing rec)
				(wreck-wake this thing rec (nums-add vel (vec-cross-3d spin (nums-sub (. mover :place thing) mid))) spin)))
		(sort (cat got) (lambda ((& a b) (& c d)) (if (< (vec-dist a b) (vec-dist c d)) 1 -1)))))

(defun wreck-clumps (this)
	; (wreck-clumps this)
	;all let fall this step, (wreck-fall), those near each other together,
	;by the cells of +clump_cell they are in, those beside each other
	;joined: so many or more a clump, (wreck-clump), unless +clump_most
	;are falling, fewer woken each to fall for itself, or dust if there
	;is no room for it among those moving. With no weight none is a clump,
	;which only falls, and nothing meets: all are woken, and go as one,
	;slowly off from the last blast, turning, (wreck-parted)
	(when (nempty? (defq all (get :fallers this)))
		(def this :fallers (list))
		(defq cells (Fmap 101) recs (get :recs this))
		(each (lambda (entry)
				(bind '(& a b) entry)
				(defq mid (nums-add a b) key (+ (n2i (floor (/ (first mid) +clump_cell))) (* 65536 (n2i (floor (/ (third mid) +clump_cell))))
						(* 4294967296 (n2i (floor (/ (second mid) +clump_cell))))))
				(if (defq l (. cells :find key)) (push l entry) (. cells :insert key (list entry))))
			all)
		(defq keys (list))
		(. cells :each (lambda (key &) (push keys key)))
		(each (lambda (key)
				(when (defq l (. cells :find key))
					(. cells :erase key)
					(defq got l todo (list key))
					(while (defq at (pop todo))
						(each (lambda (off)
								(when (defq l (. cells :find (+ at off)))
									(. cells :erase (+ at off))
									(setq got (cat got l)) (push todo (+ at off))))
							+clump_round))
					(cond
						((wreck-weightless? this) (wreck-parted this got))
						((and (nql (get :floor this) :things) (>= (length got) +clump_least) (< (length (get :clumps this)) +clump_most))
							(wreck-clump this got))
						((each (lambda ((thing & &))
								(defq rec (elem-get recs thing))
								(if (and (within (first rec) +rung_small) (>= (wreck-many this) +moving_most))
									(wreck-puff this thing rec)
									(wreck-wake this thing rec (const (doubles +double_0 +double_0 +double_0)))))
							got)))))
			keys)))

(defun wreck-lay (this thing rec)
	; (wreck-lay this thing rec)
	;a thing of a clump come down laid at rest where it is, a body again,
	;among the rubble, asked what holds it, (wreck-stands), let go of
	;instead if it is far off, (:far?) (:let_go)
	(defq world (get :world this) small (within (first rec) +rung_small))
	(cond
		((and small (. this :far? thing rec)) (. this :let_go thing rec))
		(:t (. world :shape thing (first (elem-get (get :forms world) thing)))
			(. world :wake thing)
			(. world :sleep thing)
			(wreck-still this thing rec :tree)
			(push (get :fresh this) thing)
			(. this :rested thing rec small))))

(defun wreck-landed (this clump &optional blast)
	; (wreck-landed this clump [blast])
	;a clump come down, or burst in the air by a blast: one come down
	;slower than +clump_soft laid as it is, (wreck-lay), its wholes broken;
	;a faster one some of it falling on, +clump_rubble spread through it,
	;as there is room, or +isle_burst thrown out by a blast, the lowest
	;+clump_laid of the rest laid, all else one puff of dust as big as it;
	;heard
	(bind '(dy vel & got & parts (lo hi) &ignore) clump)
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) soft (and (not blast) (< vel +clump_soft)) n (length got)
		room (if blast (wreck-burst this) (max 0 (min (if soft 12 +clump_rubble) (- +moving_most (wreck-many this)))))
		share (if soft +double_0 (/ (n2d (min n room)) (n2d n))) due +double_0 laid (cond (blast 0) (soft n) (+clump_laid)) dust :nil
		fell (doubles +double_0 (neg vel) +double_0))
	(each (# (if (third %0) (push (get :unmeshed this) (third %0)))) parts)
	(unless soft (setq got (sort got (lambda ((& a &) (& b &)) (cond ((< (second a) (second b)) -1) ((> (second a) (second b)) 1) (0))))))
	(each (lambda ((thing & &))
			(defq rec (elem-get recs thing) p (. mover :place thing))
			(elem-set p 1 (- (second p) dy))
			(if (> vel +settle_speed) (wreck-tipped rec :nil))
			(setq due (+ due share))
			(cond
				;a whole broken, never laid as one
				((within (first rec) +rung_whole)
					(elem-set (. mover :vel thing) 1 (neg vel))
					(defq all (wreck-parts-in rec) few (min room (max 1 (/ all 3))))
					(if (< few all) (setq dust :t))
					(wreck-tree-break this thing rec blast few)
					(setq room (max 0 (- room (/ all 3)))))
				((> due (const (n2d 0.999)))
					(setq due (- due +double_1))
					(. world :shape thing (first (elem-get (get :forms world) thing)))
					(wreck-wake this thing rec (if blast (wreck-kick this fell p blast) fell) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
				((> laid 0) (-- laid) (wreck-lay this thing rec))
				(:t (setq dust :t) (wreck-gone this thing rec)))
			(task-slice))
		got)
	(defq mid (nums-scale (nums-add lo hi) +double_1/2) dims (nums-sub hi lo))
	(elem-set mid 1 (- (second mid) dy))
	(if dust (push (get :dusted this) (list mid (reduce max dims) (doubles +double_0 (* vel +double_-1/2) +double_0) :nil (list dims (quat-unity)) :nil)))
	(when (or blast (> vel +crash_jolt))
		(defq heard (min n +isle_heard))
		(def this :crashes (+ (get :crashes this) heard) :crash_at (nums-add (get :crash_at this) (nums-scale mid (n2d heard))))))

(defun wreck-clump-lost (this clump)
	; (wreck-clump-lost this clump)
	;a clump of a wreck with no floor fallen as far as a thing goes before
	;it is let go of, (:floor): all of it gone at once, as each thing of it
	;would have been
	(bind '(& & & got & parts &ignore) clump)
	(defq recs (get :recs this))
	(each (# (if (third %0) (push (get :unmeshed this) (third %0)))) parts)
	(each (lambda ((thing & &)) (wreck-gone this thing (elem-get recs thing))) got))

(defun wreck-clumps-drop (this dt)
	; (wreck-clumps-drop this dt)
	;the clumps falling, (wreck-clump), moved on as one each: with the
	;island it lies on till the storey it lay in is crushed, then for
	;itself; as it has fallen as far as it had to, if what it would have
	;come down on is gone further yet, else landed, (wreck-landed); of a
	;wreck with no floor, let go of as far down as a thing is,
	;(wreck-clump-lost)
	(when (nempty? (defq clumps (get :clumps this)))
		(def this :clumps (list))
		(each (lambda (clump)
				(bind '(dy vel far & lows & (lo &ignore) isle) clump)
				(cond
					((and isle (nempty? (defq bands (elem-get isle +isle_bands))) (> (second lo) (- (first (last bands)) +double_1/2)))
						(elem-set clump +clump_dy (elem-get isle +isle_dy)) (elem-set clump +clump_vel (elem-get isle +isle_vel))
						(push (get :clumps this) clump))
					(:t (when isle
							(elem-set clump +clump_isle :nil)
							(setq far (+ dy (wreck-gap this lows dy))))
						(setq vel (+ vel (* (neg (second (get :gravity this))) dt)) dy (+ dy (* vel dt)))
						(and (>= dy far) (> (defq more (wreck-gap this lows far)) (const (n2d 0.3))) (setq far (+ far more)))
						(elem-set clump +clump_dy (min dy far)) (elem-set clump +clump_vel vel) (elem-set clump +clump_gap far)
						(cond
							((and (not (get :floor this)) (> dy (get :lost_under this))) (wreck-clump-lost this clump))
							((>= dy far) (wreck-landed this clump))
							((push (get :clumps this) clump))))))
			clumps)))

(defun wreck-clumps-blast (this at)
	; (wreck-clumps-blast this at) -> count
	;the clumps falling a blast reaches burst, (wreck-landed); how many
	;things of them it broke
	(defq broke 0)
	(def this :clumps (filter (lambda (clump)
			(bind '(dy & & got & & (lo hi) &ignore) clump)
			(defq fell (doubles +double_0 dy +double_0))
			(cond
				((> (vec-length (nums-max (nums-max (nums-sub (nums-sub lo fell) at) (nums-sub at (nums-sub hi fell)))
						(const (doubles +double_0 +double_0 +double_0)))) (* (get :blast_reach this) +blast_break)))
				(:t (wreck-landed this clump at)
					(setq broke (+ broke (length got)))
					:nil)))
		(cat (get :clumps this))))
	broke)

(defun wreck-islands (this)
	; (wreck-islands this)
	;all that lay on what moved or went, (wreck-went), let go of at once:
	;a thing whose last hold went falls, (wreck-fall), and so what lay on
	;it, on and on up, never looked for, so a clump whose foot went falls
	;whole the step it went, and costs as much as falls; one still held by
	;another asked again, if it is balanced on that
	(defq on (get :on this) recs (get :recs this))
	(while (defq went (pop (get :went this)))
		(bind '(gone got) went)
		(each (lambda (o)
				(when (and (defq by (. on :find o)) (find gone by))
					(defq by (filter (# (/= %0 gone)) by) rec (elem-get recs o))
					(cond
						((nempty? by) (. on :insert o by) (push (get :fresh this) o))
						(:t (wreck-unlink this o)
							(. on :erase o)
							(and rec (find (elem-get rec +rec_state) '(:still :shake)) (wreck-fall this o rec))))))
			got)
		(task-slice)))

(defun wreck-cut (this mass low isle)
	; (wreck-cut this mass low isle) -> mass
	;a mass's storeys from low up made a mass of its own, of an island
	;falling, isle, its things no bodies of the world, what lay on them let
	;fall, (wreck-went); its details the old one's but its own meshes, the
	;storeys shown its and no longer the old one's
	(defq recs (get :recs this) world (get :world this) collide (. world :collide) bodies (get :bodies world)
		masses (get :masses this) details (get :details this) things (Fset 1021) d1 (length masses))
	(bind '(perim floors wcells bcells ni nj d & at) mass)
	(defq n (* ni nj) wa (* low perim) ba (* low n) walls (* perim floors) wn (- walls wa) bn (- (* floors n) ba)
		det (elem-get details d) shown (elem-get det +det_shown) total (length shown) rows (elem-get det +det_rows) fls (elem-get det +det_floors)
		m1 (list perim floors (cat (fill (nums) wa -1) (slice wcells wa walls)) (cat (fill (nums) ba -1) (slice bcells ba (* floors n))) ni nj d1 -1 at)
		det1 (cat (slice det 0 +det_isle) (list isle)))
	(elem-set mass +mass_wcells (cat (slice wcells 0 wa) (fill (nums) wn -1))) (elem-set mass +mass_bcells (cat (slice bcells 0 ba) (fill (nums) bn -1)))
	(each! (lambda (h) (if (/= h -1) (. things :insert h))) (list (elem-get m1 +mass_wcells)) wa walls)
	(each! (lambda (h) (if (/= h -1) (. things :insert h))) (list (elem-get m1 +mass_bcells)) ba (* floors n))
	(. things :each (lambda (h)
		(defq rec (elem-get recs h))
		(elem-set rec +rec_mass m1)
		(unless (eql (elem-get rec +rec_state) :falling)
			(wreck-went this h)
			(elem-set rec +rec_state :falling)
			(def world :bodied (- (get :bodied world) (length (. collide :bodies h))))
			(. collide :detach h)
			(elem-set bodies h :nil))))
	(elem-set det1 +det_rows (map (# (if (< (!) low) :t %0)) rows))
	(elem-set det1 +det_meshes (map (lambda (&) :nil) (elem-get det +det_meshes)))
	(elem-set det1 +det_made (map (# (> (length %0) 0)) (elem-get det +det_bufs)))
	(elem-set det1 +det_shown (cat (fill (nums) wa 0) (slice shown wa walls) (fill (nums) ba 0) (slice shown (+ walls ba) total)))
	(elem-set det1 +det_floors (map (# (if (< (!) low) (floats) %0)) fls))
	;it is near as it falls, and never seen as far off
	(elem-set det1 +det_flat (cat (list :nil :t) (slice (elem-get det +det_flat) +flat_key +flat_was) (list (floats) (floats) :nil :nil 0 :nil)))
	(wreck-look-lost this det)
	(each! (lambda () (wreck-far-show det (!) :nil)) '() wa walls)
	(each! (lambda () (wreck-far-show det (!) :nil)) '() (+ walls ba) total)
	(elem-set det +det_made (map (# (> (length %0) 0)) (elem-get det +det_bufs)))
	(elem-set det +det_shown (cat (slice shown 0 wa) (fill (nums) wn 0) (slice shown walls (+ walls ba)) (fill (nums) (- total walls ba) 0)))
	(each! (lambda () (elem-set rows (!) :t) (elem-set fls (!) (floats))) '() low floors)
	(elem-set (elem-get det +det_flat) +flat_dirty :t)
	(push masses m1) (push details det1)
	m1)

(defun wreck-drop (this mass j)
	; (wreck-drop this mass j)
	;storey j of a mass too weak to carry what stands over it, (wreck-weak):
	;it and all over it, and any mass on it, let fall as one, an island:
	;(dy vel front bands under), how far it has fallen and how fast, how
	;high what it falls on is, its storeys, (lo hi mass j), the lowest
	;last, and the island under it, one cut from, (wreck-split), or :nil.
	;Each mass of it one of its own, (wreck-cut), drawn so far down as it
	;has fallen, so however many its things it costs a step next to
	;nothing, (wreck-drops)
	(defq recs (get :recs this) masses (get :masses this) todo (list (list mass j)) bands (list)
		isle (list +double_0 +double_0 +double_0 bands :nil))
	(while (defq next (pop todo))
		(bind '(m low) next)
		(bind '(perim floors wcells & & & d &ignore) m)
		(defq h (if (< low floors) (elem-get wcells (* low perim)) -1))
		;one whole opened first into its storeys
		(and (/= h -1) (= (first (defq rec (elem-get recs h))) +rung_mass) (wreck-open this h rec))
		(defq m1 (wreck-cut this m low isle))
		(each! (lambda (box) (if box (push bands (list (second (first box)) (second (second box)) m1 (!)))))
			(list (elem-get (elem-get (get :details this) d) +det_sboxes)) low floors)
		(each (# (if (eql (elem-get %0 +mass_low) d) (push todo (list %0 0)))) masses))
	(when (nempty? bands)
		;the lowest last, the first crushed, where it stands
		(elem-set isle +isle_bands (setq bands (sort bands (lambda ((a &ignore) (b &ignore)) (cond ((> a b) -1) ((< a b) 1) (0))))))
		(elem-set isle +isle_front (first (last bands)))
		(push (get :isles this) isle))
	(def this :reach (Fmap 101) :rings (Fmap 101)))

(defun wreck-crushed (this isle band &optional blast)
	; (wreck-crushed this isle band [blast])
	;the lowest storey of an island come down to what it fell on: some of
	;it rubble, falling on, spread through it, as many as there is room
	;for among those moving, no more than +isle_rubble, the rest one puff
	;of its dust, and heard; or one burst in the air by a blast, +isle_burst
	;of it thrown out, room or not, (wreck-thin) making it of the lowest
	(bind '(& & m j) band)
	(bind '(perim floors wcells bcells ni nj d1 &ignore) m)
	(bind '(dy vel &ignore) isle)
	(defq recs (get :recs this) world (get :world this) mover (. world :mover) n (* ni nj) things (list) seen (Fset 101) all 0
		det (elem-get (get :details this) d1) add (lambda (h)
			(unless (or (= h -1) (. seen :find h))
				(. seen :insert h) (push things h)
				(setq all (+ all (wreck-parts-in (elem-get recs h)))))))
	(each! add (list wcells) (* j perim) (* (inc j) perim))
	(each! add (list bcells) (* j n) (* (inc j) n))
	(defq share (/ (n2d (if blast (wreck-burst this) (max 0 (min +isle_rubble (- +moving_most (wreck-many this)))))) (n2d (max 1 all))) due +double_0)
	(each (lambda (h)
			(defq rec (elem-get recs h) c (wreck-parts-in rec) p (. mover :place h))
			(setq due (+ due (* (n2d c) share)))
			(defq give (min c (n2i (+ due (const (n2d 0.001))))))
			(elem-set p 1 (- (second p) dy))
			(cond
				((> give 0)
					(setq due (- due (n2d give)))
					(wreck-unhold this h rec)
					(elem-set (. mover :vel h) 1 (neg vel))
					(cond
						((within (first rec) +rung_whole) (wreck-tree-break this h rec blast give))
						(:t (. world :shape h (first (elem-get (get :forms world) h)))
							(wreck-wake this h rec (if blast (wreck-kick this (doubles +double_0 (neg vel) +double_0) p blast) (doubles +double_0 (neg vel) +double_0))
								(nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))))
				(:t (wreck-gone this h rec)))
			(task-slice))
		things)
	(elem-set (elem-get det +det_rows) j :nil)
	(when (nempty? things)
		(bind '(a b) (elem-get (elem-get det +det_sboxes) j))
		(defq mid (nums-scale (nums-add a b) +double_1/2) dims (nums-sub b a))
		(elem-set mid 1 (- (second mid) dy))
		(push (get :dusted this) (list mid (reduce max dims) (doubles +double_0 (* vel +double_-1/2) +double_0) :nil (list dims (quat-unity)) :nil))
		(def this :crashes (+ (get :crashes this) +isle_heard) :crash_at (nums-add (get :crash_at this) (nums-scale mid (n2d +isle_heard))))))

(defun wreck-split (this isle k blast)
	; (wreck-split this isle k blast)
	;storey k of an island's, of its bands, burst by a blast as it falls,
	;(wreck-crushed), and the island cut in two there: what is over it an
	;island of its own, slowed, falling on what is under it
	(bind '(dy vel front bands under) isle)
	(defq band (elem-get bands k) over (slice bands 0 k) below (slice bands (inc k) -1) details (get :details this))
	(wreck-crushed this isle band blast)
	(elem-set isle +isle_bands below)
	(when (nempty? over)
		(defq isle1 (list dy (* vel +isle_held) front over isle) done (pmap))
		;each mass of it, cut if some of it is under the cut, else all of it
		(each (lambda ((& & m &ignore))
				(unless (pfind done m)
					(defq low (reduce (lambda (a (& & o j)) (if (eql o m) (min a j) a)) over 1000000))
					(pinsert done m (cond
						((some (lambda ((& & o &ignore)) (eql o m)) (cat below (list band))) (wreck-cut this m low isle1))
						(:t (elem-set (elem-get details (elem-get m +mass_det)) +det_isle isle1) m)))))
			over)
		(elem-set isle1 +isle_bands (map (lambda ((lo hi m j)) (list lo hi (pfind done m) j)) over))
		;what fell on this falls on that now
		(each (# (if (eql (elem-get %0 +isle_under) isle) (elem-set %0 +isle_under isle1))) (get :isles this))
		;and what lies on it rides it, (wreck-clump)
		(defq low (- (first (last over)) +double_1/2))
		(each (# (and (eql (elem-get %0 +clump_isle) isle) (> (second (first (elem-get %0 +clump_box))) low) (elem-set %0 +clump_isle isle1))) (get :clumps this))
		(push (get :isles this) isle1)))

(defun wreck-isle-box (this isle band)
	; (wreck-isle-box this isle band) -> (lo hi)
	;where a storey of an island is now
	(bind '(& & m j) band)
	(defq fallen (doubles +double_0 (elem-get isle +isle_dy) +double_0))
	(map (# (nums-sub %0 fallen)) (elem-get (elem-get (elem-get (get :details this) (elem-get m +mass_det)) +det_sboxes) j)))

(defun wreck-isles-blast (this at)
	; (wreck-isles-blast this at) -> count
	;the islands a blast reaches as they fall, each cut at its storey the
	;nearest, (wreck-split), and what is left of it either side again if
	;the blast is more than a shot's, till it reaches none of them; about
	;how many parts it broke
	(defq broke 0 stack (cat (get :isles this)) most (* (get :blast_reach this) +blast_break))
	(while (defq isle (pop stack))
		(defq best :nil near most)
		(each (lambda (band)
				(bind '(lo hi) (wreck-isle-box this isle band))
				(defq far (vec-length (nums-max (nums-max (nums-sub lo at) (nums-sub at hi)) (const (doubles +double_0 +double_0 +double_0))))
					;of two it is in or as near, the one its middle is nearer
					far (+ far (* (abs (- (second at) (* (+ (second lo) (second hi)) +double_1/2))) (const (n2d 0.01)))))
				(when (< far near) (setq near far best (!))))
			(elem-get isle +isle_bands))
		(when best
			(defq n (length (get :isles this)))
			(wreck-split this isle best at)
			(setq broke (+ broke +isle_burst))
			(when (wreck-pulverise? this :t)
				(push stack isle)
				(if (> (length (get :isles this)) n) (push stack (last (get :isles this)))))))
	broke)

(defun wreck-isles-aim (this from way far)
	; (wreck-isles-aim this from way far) -> :nil | along
	;how far along a way the first storey of an island falling is
	(defq best :nil)
	(each (lambda (isle)
			(each (lambda (band)
					(bind '(lo hi) (wreck-isle-box this isle band))
					(if (defq near (ray-box from way lo hi (ifn best far))) (setq best near)))
				(elem-get isle +isle_bands)))
		(get :isles this))
	best)

(defun wreck-drops (this dt)
	; (wreck-drops this dt)
	;the islands falling, (wreck-drop), moved on as one each, and each
	;storey of one that has come down to what it fell on crushed there,
	;(wreck-crushed), the lowest first, slowing it a little and the pile
	;it makes meeting the next the higher
	(when (nempty? (get :isles this))
		(def this :isles (filter (lambda (isle)
				(bind '(dy vel front bands under) isle)
				;one cut from another falls on its top, or on its pile
				(if under (setq front (max front (elem-get under +isle_front)
					(if (nempty? (elem-get under +isle_bands)) (- (second (first (elem-get under +isle_bands))) (elem-get under +isle_dy)) front))))
				(setq vel (+ vel (* (neg (second (get :gravity this))) dt)) dy (+ dy (* vel dt)))
				(elem-set isle +isle_dy dy) (elem-set isle +isle_vel vel)
				(while (and (nempty? bands) (<= (- (first (last bands)) dy) front))
					(defq band (pop bands))
					(wreck-crushed this isle band)
					(setq vel (* vel +isle_slow) front (+ front (* (- (second band) (first band)) +isle_pile)))
					(elem-set isle +isle_vel vel)
					;one still falling on another's top, its pile goes down with it
					(if (or (not under) (empty? (elem-get under +isle_bands))) (elem-set isle +isle_front front)))
				(nempty? bands))
			(get :isles this)))))

(defun wreck-stands-round (this dt began time)
	; (wreck-stands-round this dt began time)
	;a round of (wreck-stands), till time us from began:
	;each still thing that may be held no longer asked, and woken to fall
	;if it is not: a part standing as built not carried by the rigging,
	;(wreck-carried?), asked only if it stood on or beside cells lost,
	;(wreck-carrying); rubble come to rest, or that lost one of those it
	;lay on or lay on a whole opened, on nothing, (wreck-on?), what holds
	;it kept, (wreck-link), so as that goes it falls unasked,
	;(wreck-islands); each the lowest first, the two by turns, so long a
	;step and no more, the rest the next
	(defq lap (get :lap this) laid (get :laid this) recs (get :recs this) world (get :world this) mover (. world :mover))
	(when (or (nempty? (get :fresh this)) (nempty? (get :lost this)))
		(defq got (Fset 101) old (Fset 101))
		(each (# (. got :insert %0) (. old :insert %0)) lap)
		(each (# (. got :insert %0) (. old :insert %0)) laid)
		(each (# (. got :insert %0)) (get :fresh this))
		(def this :fresh (list))
		;parts standing as built by the rigging, what stood on or beside
		;cells lost, never looked for, (wreck-carrying)
		(defq lost (wreck-lost-rows (get :lost this)))
		(wreck-stale this lost)
		(wreck-carrying this lost got)
		(each (lambda ((mass j)) (wreck-drop this mass j)) (get :weak_now this))
		(def this :weak_now (list))
		(def this :lost (list))
		(defq built (list) loose (list) lowest (lambda (keyed)
			(map (const second) (sort keyed (lambda ((a &) (b &)) (cond ((< a b) -1) ((> a b) 1) (0)))))))
		;those waiting first, so none waits on and on as more come lower
		;down; then of those come, each the lowest first
		(. got :each (lambda (o)
			(unless (. old :find o)
				(push (if (elem-get (elem-get recs o) +rec_mass) built loose) (list (neg (second (. mover :place o))) o)))))
		(def this :lap (setq lap (cat (lowest built) lap)) :laid (setq laid (cat (lowest loose) laid))))
	(defq asked 0)
	(while (and (or (nempty? lap) (nempty? laid)) (or (< asked +stand_least) (< (- (pii-time) began) time)))
		(defq thing (pop (if (or (empty? laid) (and (nempty? lap) (= (% asked 2) 0))) lap laid)) rec (elem-get recs thing))
		(++ asked)
		(when (and rec (find (elem-get rec +rec_state) '(:still :shake)))
			(defq loose (not (elem-get rec +rec_mass)) on (if loose (wreck-on? this thing) (wreck-carried? this thing rec)))
			(cond
				;held, by what kept
				((eql on :t) (if loose (wreck-link this thing (get :on_by this))))
				;a whole hanging in part opened, its parts asked in turn
				((eql on :open)
					(defq mass (elem-get rec +rec_mass) ps (elem-get (elem-get rec +rec_slot) +whole_parts))
					(wreck-open this thing rec)
					;those of them not carried, asked the next round
					(cond
						((defq joined (wreck-joined this mass))
							(each (# (if (= (elem-get joined %0) 0) (push (get :fresh this) (wreck-cell-holder mass %0)))) ps))
						(:t (defq row (elem-get rec +rec_cell) walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)) n (* (elem-get mass +mass_ni) (elem-get mass +mass_nj))
								ring (wreck-reach this mass row :nil) bays (wreck-reach this mass row :t))
							(each (lambda (p)
									(unless (if (< p walls) (wreck-held? mass row :nil (% p (elem-get mass +mass_perim)) ring) (wreck-held? mass row :t (% (- p walls) n) bays))
										(push (get :fresh this) (wreck-cell-holder mass p))))
								ps))))
				;on nothing it falls, and all on it
				((not on) (wreck-fall this thing rec))
				;caught by an edge, tipped so before and come to rest again,
				;not fallen since, (:step): all but balanced it is held, else
				;broken a rung down, a piece a puff of dust, never left to
				;hang nor woken on and on
				((and loose (wreck-tipped? rec))
					(if (< (+ (* (first on) (first on)) (* (second on) (second on))) (* +stand_edge +stand_edge (get :unit this) (get :unit this)))
						(wreck-link this thing (get :on_by this))
						(unless (wreck-break this thing :nil) (wreck-puff this thing rec))))
				;off balance it tips over the edge of what holds it, the way
				;its middle is off it, once
				(:t (wreck-tipped rec :t)
					(wreck-wake this thing rec (const (doubles +double_0 +double_0 +double_0))
						(nums-scale (doubles (second on) +double_0 (neg (first on))) (/ +stand_tip (sqrt (+ (* (first on) (first on)) (* (second on) (second on))))))))))
		(task-slice)))

(defun wreck-stands (this dt)
	; (wreck-stands this dt)
	;what nothing holds falls, and all on it with it, the same step: what
	;one round, (wreck-stands-round), lets go of the next asks what was on
	;it, round after round till nothing more falls, so a clump whose floor
	;went falls as one, not a layer a step from its foot up, or till the
	;time a step may take is gone, the rest the next. Not in the step of a
	;blast, a frame's work of its own, but the one after, or if others
	;come on its heels after +wave_steps
	(defq began (pii-time) time (max +stand_time (n2i (* dt +stand_rate)))
		left (or (not (get :blasted this)) (>= (get :put_off this) +wave_steps)))
	(def this :blasted :nil :put_off (if left 0 (inc (get :put_off this))))
	(while left
		(wreck-islands this)
		(wreck-stands-round this dt began time)
		(setq left (and (< (- (pii-time) began) time)
			(or (nempty? (get :lap this)) (nempty? (get :laid this)) (nempty? (get :went this))
				(nempty? (get :fresh this)) (nempty? (get :lost this))))))
	(if (= (get :put_off this) 0) (wreck-clumps this)))

(defun wreck-shake (this thing rec)
	; (wreck-shake this thing rec)
	;a still part shaken a while where it is
	(wreck-dirty this rec)
	(elem-set rec +rec_state :shake)
	(push (get :shakes this) (list thing (+ (get :now this) +shake_for))))

(defun wreck-blast-ring (this at reach from to since)
	; (wreck-blast-ring this at reach from to since) -> broke
	;what a blast at a place, reaching so far, does to what is from so far
	;to so far from it, the last of it what is further still: the wholes
	;near it opened, the sections near it broken, further off knocked
	;loose, further again shaken; what has nothing to stand on falls
	;after, (wreck-stands); none of what it moved itself since a time, if
	;it has been going out since then. How many it broke
	(defq world (get :world this) mover (. world :mover) recs (get :recs this) broke 0 ends (>= to reach) on (* +blast_on (get :unit this))
		was (length (get :dusted this)))
	(def this :blast_reach reach :blasted :t)
	(unless since (wreck-room this) (setq was (length (get :dusted this))))
	(wreck-near-open this at (min to reach))
	(setq broke (- (length (get :dusted this)) was))
	(each (lambda ((thing &ignore))
			(when (and (< thing (length recs)) (defq rec (elem-get recs thing)) (nql (elem-get rec +rec_state) :gone)
					(nand (within (first rec) +rung_whole) (eql (elem-get rec +rec_state) :still) (elem-get rec +rec_mass))
					(nand since (eql (elem-get rec +rec_state) :moving) (>= (elem-get rec +rec_moved) since))
					(not (wreck-sheltered? this rec)))
				;how far it is, a whole, a storey or a patch from its box, so
				;one fallen whole is reached where it is hit, not only near
				;its middle, the smaller from its middle, but one the blast is
				;on, what was hit, however far from its middle, a shed's roof 4 m
				;over its, is broken, never only pushed
				(defq far (if (within (first rec) +rung_whole) (wreck-box-near this thing rec at) (vec-dist at (. mover :place thing))) d (/ far reach))
				(and (>= d +blast_break) (= from +double_0) (within (first rec) +rung_small)
					(< far (+ (* (vec-length (elem-get rec +rec_dims)) +double_1/2) on))
					(< (wreck-box-near this thing rec at) on)
					(setq far +double_0 d +double_0))
				(cond
					;gone over already, or not yet come to
					((< far from))
					((and (not ends) (>= far to)))
					;one of the app's own rung anywhere the blast reaches,
					;(:break_own)
					((or (< d +blast_break) (>= (first rec) +rung_size))
						(++ broke)
						(unless (wreck-break this thing at)
							(defq kick (wreck-blown this thing rec at))
							(wreck-wake this thing rec kick (wreck-turn (elem-get rec +rec_dims) kick))))
					;rubble at rest, of no building's standing any more, moved
					;only near
					((and (eql (elem-get rec +rec_state) :still) (not (elem-get rec +rec_mass))))
					;a missile's throws one in +pulverise_loose of those it
					;knocks loose, as there is room, the rest dust
					((and (< d +double_1) (wreck-pulverise? this at) (not (wreck-spares? this rec))
							(or (wreck-loose-dust? (if (>= (elem-get rec +rec_cell) 0) (elem-get rec +rec_cell) thing)) (>= (wreck-many this) +moving_most)))
						(++ broke)
						(wreck-puff this thing rec))
					((< d +double_1)
						(defq kick (wreck-blown this thing rec at))
						(wreck-wake this thing rec kick (wreck-turn (elem-get rec +rec_dims) kick)))
					((eql (elem-get rec +rec_state) :still)
						(wreck-shake this thing rec)))))
		(. world :near at to (get :loose_types this)))
	(when ends
		;what of the app's own it reaches, after, (:blast_own)
		(. this :blast_own at reach)
		;what is falling as one, cut where it is hit
		(setq broke (+ broke (wreck-isles-blast this at) (wreck-clumps-blast this at))))
	(if (wreck-pulverise? this at) (wreck-puffs-join this was))
	;what is broken after it is a shot's again
	(def this :blast_reach +blast_reach)
	broke)

(defun wreck-wave (this wave)
	; (wreck-wave this wave) -> :t | :nil
	;a blast going out, (at reach step broke since new), a step further, as far
	;as the square root of its share of them, so it covers as much each, the
	;last as far as it shakes; :nil once it is done, and told, (:waved)
	(bind '(at reach step broke since &ignore) wave)
	(defq out (lambda (n) (if (>= n +wave_steps) (* reach +blast_shake) (* reach (sqrt (/ (n2d n) (const (n2d +wave_steps))))))))
	(setq broke (+ broke (wreck-blast-ring this at reach (out step) (out (++ step)) (if (> step 1) since))))
	(elem-set wave +wave_step step) (elem-set wave +wave_broke broke)
	(cond
		((< step +wave_steps))
		(:t (push (get :waved this) (list at reach broke)) :nil)))

(defun wreck-show (this d j)
	; (wreck-show this d j)
	;storey j of mass d drawn as it stands: each section shown if it stands
	;there still, else not, its keys' instances to be made again,
	;(wreck-drawn), and if a bay square of its floor, the storey's floor,
	;(wreck-floor)
	(defq det (elem-get (get :details this) d) mass (elem-get (get :masses this) d) recs (get :recs this)
		shown (elem-get det +det_shown) dirty (elem-get det +det_made))
	(bind '(& & perim &ignore) det)
	(bind '(& floors cells slabs &ignore) mass)
	(defq walls (* perim floors) secs (elem-get det +det_secs) sl (elem-get det +det_slots))
	(each (lambda (p)
			(defq thing (if (< p walls) (elem-get cells p) (elem-get slabs (- p walls)))
				on (if (and (>= thing 0) (find (elem-get (elem-get recs thing) +rec_state) '(:still :falling))) 1 0))
			(when (/= on (elem-get shown p))
				(elem-set shown p on)
				(if (elem-get (elem-get det +det_flat) +flat_whole) (wreck-look-lost this det))
				(wreck-far-show det p (= on 1))
				(defq b (* p +sec_size) i (elem-get secs (+ b +sec_at)) end (+ i (elem-get secs (+ b +sec_slots))))
				(while (< i end)
					(elem-set dirty (elem-get sl i) :t)
					(setq i (+ i +sec_run_size)))
				(when (>= p walls)
					(elem-set (elem-get det +det_floors) j :nil)
					(elem-set (elem-get det +det_flat) +flat_dirty :t))))
		(elem-get (elem-get det +det_srows) j)))

(defun wreck-slab (det p)
	; (wreck-slab det p) -> (key at) | :nil
	;the first piece of the slab of a mass's section of a bay square, its
	;key and where its instance is
	(enum-bind +det det secs lkeys names lplaces)
	(defq b (* p +sec_size) i (elem-get secs (+ b +sec_first)) e (+ i (elem-get secs (+ b +sec_leaves))) out :nil)
	(while (< i e)
		(defq place (elem-get lplaces i))
		(if (and (>= place +parts_at) (eql (elem-get names (% (elem-get lkeys i) +parts_names)) :slab))
			(setq out (list (dec (/ place +parts_at)) (% place +parts_at)) i e)
			(setq i (inc i))))
	out)

(defun wreck-floor (det mass j)
	; (wreck-floor det mass j) -> floats
	;storey j's floor of a mass as it stands: its bay squares shown, as
	;few boxes as cover their slabs, each as wide along the
	;bays as it may then as deep, the first square's first piece's
	;instance made the size of its box, so one whole is a box where its
	;pieces were each four
	(bind '(& & perim n &ignore) det)
	(bind '(& floors & & ni nj &ignore) mass)
	(defq walls (* perim floors) base (+ walls (* j n)) shown (elem-get det +det_shown)
		slabs (elem-get (elem-get det +det_flat) +flat_slabs) bufs (elem-get det +det_bufs) used (fill (nums) n 0) out (list)
		whole (not (find 0 (slice shown base (+ base n))))
		on? (lambda (c) (and (= (elem-get used c) 0) (= (elem-get shown (+ base c)) 1))))
	(each! (lambda ()
			(when (on? (defq c (!)))
				;whole, it is the one box, nothing to ask of each
				(defq i (% c ni) w 1 h 1 more :t)
				(if whole (setq w ni h nj more :nil))
				(while (and (< (+ i w) ni) (on? (+ c w))) (setq w (inc w)))
				(while more
					(defq r (+ c (* h ni)) x 0)
					(setq more (< (+ (/ c ni) h) nj))
					(while (and more (< x w)) (setq more (on? (+ r x)) x (inc x)))
					(if more (setq h (inc h))))
				(unless whole (each! (lambda () (defq r (+ c (* (!) ni))) (each! (# (elem-set used (+ r (!)) 1)) '() 0 w)) '() 0 h))
				;a bay square with no slab, its leaves drawn as any others,
				;(wreck-tree), none
				(defq p0 (+ base c) p1 (+ p0 (dec w) (* (dec h) ni)))
				(when (defq got (wreck-slab det p0))
					(bind '(s at) got)
					(defq inst (nums-convert (slice (elem-get bufs s) (* at +inst_size) (* (inc at) +inst_size)) (doubles))
						b0 (* (- p0 walls) +lohi_size) b1 (* (- p1 walls) +lohi_size)
						lo (slice slabs b0 (+ b0 +lohi_hi_first)) size (nums-sub (slice slabs (+ b1 +lohi_hi_first) (+ b1 +lohi_size)) lo))
					(push out (nums-convert (cat lo (slice inst +inst_id +inst_dims_first) size (slice inst +inst_kind (const (inc +inst_kind))) lo (doubles +double_0) (slice inst +inst_u0 +inst_size)) (floats))))))
		'() 0 (if whole 1 n))
	(if (nempty? out) (apply (const cat) out) (floats)))

(defun wreck-nest (lohi ids)
	; (wreck-nest lohi ids) -> (ids rows)
	;boxes ids of a run of them, lo then hi, six numbers each, as a nest for
	;a line to be tried on, (wreck-nest-ray)
	(list ids (nest-of (apply (const cat) (push (map (# (slice lohi (* %0 +lohi_size) (* (inc %0) +lohi_size))) ids) (doubles))))))

(defun wreck-nest-ray (from way (ids rows) most)
	; (wreck-nest-ray from way (ids rows) most) -> ((along id) ...)
	;the boxes a line meets before most, (wreck-nest), the nearest first,
	;how far along each is gone into, 0 if it starts in it
	(map (lambda ((along i)) (list along (elem-get ids i))) (nest-ray rows from way most)))

(defun wreck-aim-nest (this key f)
	; (wreck-aim-nest this key f) -> (ids rows)
	;the nest of what key says, made the first time a line is tried on it,
	;kept as a mass's boxes never change
	(defq kept (get :aim_nests this) nest (. kept :find key))
	(unless nest (. kept :insert key (setq nest (f))))
	nest)

(defun wreck-turned-aim (from way mid turn half most)
	; (wreck-turned-aim from way mid turn half most) -> :nil | along
	;how far along a way a box is met, its middle, turn and half its size,
	;:nil a turn if it is square to the world
	(bind '(p w) (if turn (frame-ray from way (list mid turn)) (list (nums-sub from mid) way)))
	(ray-box p w (nums-scale half +double_-1) half most))

(defun wreck-leaf-aim (this det i from way most)
	; (wreck-leaf-aim this det i from way most) -> :nil | along
	;how far along a way leaf i of a mass's details is, as it is drawn, one
	;whose box is not square to the building, (wreck-fit)
	(defq o (* i +lohi_size) lohi (nums-convert (slice (elem-get det +det_boxes) o (+ o +lohi_size)) (doubles)))
	(bind '(lo hi) (partition lohi 3))
	(cond
		((defq fit (wreck-fit this (list (wreck-leaf-inst det i)) (nums-sub hi lo)))
			(bind '(mid turn dims) fit)
			(wreck-turned-aim from way mid turn (nums-scale dims +double_1/2) most))
		((ray-box from way lo hi most))))

(defun wreck-section-aim (this det d p from way most)
	; (wreck-section-aim this det d p from way most) -> :nil | along
	;how far along a way the first leaf of section p of mass d is
	(defq best :nil nest (wreck-aim-nest this (+ (* d +aim_masses) p) (lambda ()
		(defq b (* p +sec_size) secs (elem-get det +det_secs) i (elem-get secs (+ b +sec_first)) n (elem-get secs (+ b +sec_leaves)))
		(wreck-nest (nums-convert (slice (elem-get det +det_boxes) (* i +lohi_size) (* (+ i n) +lohi_size)) (doubles))
			(map! (const !) '() 0 n)))) i0 (elem-get (elem-get det +det_secs) (+ (* p +sec_size) +sec_first)))
	(each (lambda ((along i))
			(and (< along (ifn best most)) (defq at (wreck-leaf-aim this det (+ i0 i) from way (ifn best most))) (setq best at)))
		(wreck-nest-ray from way nest most))
	best)

(defun wreck-stood? (rec)
	; (wreck-stood? rec) -> :t | :nil
	;is it a part standing as built, still in its cells, met by its leaves,
	;(wreck-stood-aim)
	(and (elem-get rec +rec_mass) (find (elem-get rec +rec_state) '(:still :falling)) :t))

(defun wreck-stood-aim (this from way far)
	; (wreck-stood-aim this from way far) -> :nil | along
	;how far along a way what stands as built is first met, its leaves as
	;they are drawn, not the boxes round them, which a balcony or a roof's
	;slope makes metres more: each mass the way goes into, its sections
	;that stand, and their leaves, the nearest first
	(defq recs (get :recs this) masses (get :masses this) best :nil)
	(each (lambda (det mass)
			(defq box (elem-get det +det_box) d (!))
			(when (and box (ray-box from way (first box) (second box) (ifn best far)))
				(defq cells (third mass) slabs (elem-get mass +mass_bcells) walls (* (elem-get mass +mass_perim) (elem-get mass +mass_floors)))
				(some (lambda ((in p))
						(defq thing (if (< p walls) (elem-get cells p) (elem-get slabs (- p walls))))
						(and (>= thing 0) (wreck-stood? (elem-get recs thing)) (< in (ifn best far))
							(defq at (wreck-section-aim this det d p from way (ifn best far))) (setq best at))
						;none further on is nearer
						(and best (>= in best)))
					(wreck-nest-ray from way (wreck-aim-nest this (+ (* d +aim_masses) +aim_sections) (lambda ()
						(wreck-nest (elem-get det +det_lohi) (apply (const cat) (push (cat (elem-get det +det_srows)) (nums))))))
						(ifn best far)))))
		(get :details this) masses)
	best)

(defun wreck-aim-parts (this from way far mask small)
	; (wreck-aim-parts this from way far mask small) -> :nil | along
	;how far along a way the first part of the types of mask is: what stands
	;as built by its leaves, (wreck-stood-aim), looked for the once, as the
	;way first goes into a box of it; what has fallen, moving or at rest, by
	;its box, but if small is given a leaf, however long, a shed's panel
	;7 m, a piece no longer than that, or of a tree's leaves. Each not met looked past from its far side, at most
	;+aim_past of them; one of no record yet, or none now, met
	(defq world (get :world this) recs (get :recs this) along +double_0 out :nil n 0 stood :nil)
	(while (and (< n +aim_past) (< along far)
			(defq hit (. world :cast (nums-add from (nums-scale way along)) way (- far along) +double_0 mask)))
		(bind '(thing at) hit)
		(defq rec (if (< thing (length recs)) (elem-get recs thing)) at (+ along at))
		(cond
			((not rec) (setq out at n +aim_past))
			((wreck-stood? rec)
				(unless stood
					(setq stood :t)
					(if (defq got (wreck-stood-aim this from way far)) (setq out got far got)))
				(bind '(lo hi) (. world :aabb thing))
				(defq span (ray-span from way lo hi))
				(setq along (+ (if span (max at (second span)) at) +aim_skip) n (inc n)))
			((and small (or (= (first rec) +rung_leaf) (. this :leafy? (elem-get rec +rec_kind)) (< (reduce max (elem-get rec +rec_dims)) small)))
				(setq along (+ at (vec-length (elem-get rec +rec_dims))) n (inc n)))
			(:t (setq out at n +aim_past))))
	out)

(defun wreck-mass-of (this (keys names & & snames) (bufs hidden secs sl lohi boxes lkeys lplaces (floors perim ni nj square slabs) runs shown srows sboxes far &optional look))
	; (wreck-mass-of this tree flat) -> (mass box)
	;a mass of a tree, (wreck-tree), nothing of it standing yet, and the box
	;round what it is of, (lo hi), :nil if nothing, its details with the rest
	;of the wreck's
	;the mass it stands on, if not the ground, and its floors' bay
	;squares, where the first starts and how big each is, (wreck-carried?)
	(defq n (* ni nj) walls (* perim floors) total (/ (length secs) +sec_size) d (length (get :masses this))
		mass (list perim floors (fill (nums) walls -1) (fill (nums) (* n floors) -1) ni nj d :nil square)
		rows (list) nodes (list))
	(push (get :masses this) mass)
	(while (< (length bufs) (length keys)) (push bufs (floats)) (push runs (nums)))
	(times floors (push rows :t))
	(times total (push nodes :nil))
	(push (get :details this) (defq det (list nodes keys perim n rows bufs runs
		(map (lambda (&) :nil) bufs) (map (# (> (length %0) 0)) bufs) hidden shown
		boxes lkeys names lplaces secs sl lohi snames)))
	;each storey's sections and their box, and the mass's of theirs
	(defq lo :nil hi :nil cell :nil)
	(push det srows sboxes)
	(each (lambda (box)
			(when box
				(bind '(a b) box)
				(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b))))
		sboxes)
	;the mass's box, its leaves' as they stand, out as far as a
	;balcony or an awning, (:draws)
	(push det (if lo (list (nums-sub lo +box_pad) (nums-add hi +box_pad))))
	;each storey's floor, :nil to be made, (wreck-floor), and the
	;floors' mesh, made again if dirty, their key, a slab's, and
	;the box of each bay square's slab; itself as it is seen far
	;off, as it was and as it stands, and the square of them it is
	;in, (wreck-cell)
	(push det (map (lambda (&) :nil) srows)
		(list :nil :t (first (wreck-slab det walls)) slabs far (defq now_far (cat far))
			(and lo (nempty? far) (setq cell (wreck-cell this d (elem-get det +det_box) now_far)))
			;and its look while whole, (wreck-look-lost)
			(if look (map (lambda ((key insts)) (list key insts :nil)) look))
			;which of its square's it is, and that it has lost nothing yet
			(if cell (dec (length (elem-get cell +square_fars))) 0) :t))
	(list mass (if lo (list lo hi))))

(defclass Wreck (render ids &optional vertex shape within) :nil
	; (Wreck render ids [vertex shape within]) -> wreck
	;the buildings made live, none yet, their parts drawn by the render, if
	;any: their leaves as the library's, of each shape's mesh, (shape key),
	;their instances' meshes with the vertex shader, vertex; their meshes
	;numbered from ids, the first +wreck_batch of them the app's own,
	;never one a wreck before had. In a world of its own, or within one of the
	;app's, a Physics, that has more in it, how what it is of meets, (. physics
	;:boxes), the app's to say
	(def this :render render :vertex vertex :shape (ifn shape (# %0))
		:world (defq world (ifn within (Physics (doubles +double_0 +double_0 +double_0) +wreck_cell)))
		;how many of the world's units a metre is, how heavy one of them each
		;way is, and how fast, slow, or hard what is loose does what, (:scale)
		:unit +double_1 :density +density :tuned (cat +tuned)
		;each thing's record, by its number
		:recs (list)
		;the next mesh's number, and those there are, (:unmesh)
		:next (+ ids +wreck_batch) :meshes (Fset 101)
		;the buildings whole, and each body of them, (:whole)
	:wholes (Fmap 101) :whole_bodies (Fmap 101) :whole_tops (Fmap 101)
		;the masses made live, each (perim floors cells slabs ni nj n), n its
		;number, the thing standing in each cell of its walls and floors, and
		;of each its details, (nodes keys perim n rows bufs runs meshes dirty
		;hidden shown boxes lkeys names lplaces secs slots lohi snames srows
		;sboxes box floors (mesh dirty key slabs far far cell)), (:make-tree), nodes made as
		;they are wanted, (wreck-node), srows each storey's sections that
		;have leaves, sboxes the box round them, (wreck-box); the
		;buildings' hashes, the parts blasted to dust, the things that move
		;and shake
		:masses (list) :details (list) :aim_nests (Fmap 1021) :cells (Fmap 31) :dusted (list) :ids (list) :moving (list) :shakes (list)
		;the still things of a lap left to look at for something under them,
		;those standing as built, :lap, and rubble, :laid, the lowest last, how many a step, and whether any has moved or gone
		;since the lap began; how many crashed since asked, and where, (:crashed)
		:looks :nil :sheltered '() :drawn 0 :clear_at 0 :tally :nil :levels (wreck-levels) :could_be 0 :stood_parts (list) :stood_at 0 :lap (list) :laid (list) :went (list) :on (Fmap 1021) :holds (Fmap 1021) :on_by (list) :fresh (list) :lost (list) :reach (Fmap 101) :rings (Fmap 101) :walled (Fmap 31) :blast_reach +blast_reach :shot_reach +blast_reach :spared '() :weaks (Fmap 31) :joined (Fmap 31) :turn 0 :weak_now (list) :isles (list) :blast_at :nil :blasted :nil :put_off 0 :waves (list) :waved (list) :fallers (list) :clumps (list) :unmeshed (list) :crashes 0 :crash_at (doubles +double_0 +double_0 +double_0)
		;the types fixed that hold what lies on them, and of what is loose,
		;the app's own among them, (:fixed_types) (:loose_types)
		:fixed_types (const (bit-mask +type_ground +type_whole)) :loose_types +type_part
		;the kind a plinth, a section and what has none of its own is
		:kind_plain +double_0
		;has it a floor, and how far under its ground a thing is lost,
		;(:floor); its gravity, a vector, and what pulls what moves, :nil
		;none more, (:gravity); the clock, the ground's height of the last made live, this frame's
		;batches, (mesh floats part), part :t for a part's mesh, else a box's
		:floor :t :lost_under +lost :gravity +gravity :pull :nil :now +double_0 :ground +double_0 :batches (list)
		;the leaves of what has come to rest, by their shapes' keys, each a
		;list of buffers, (insts mesh dirty), (wreck-tree-rest)
		:rubble (Fmap 31)
		;where the leaves of what moves are placed, by their shapes' keys,
		;each (key floats), (wreck-celled)
		:carried (Fmap 31)
		;the wreck that takes what comes loose of this, (:beside), :nil it
		;keeps its own; how many parts that stood do no more; and of one
		;that takes, (:take_loose), the masses it has of others, each by its
		;wreck's key and its number there, where each came from, and what
		;moves of each and this frame's batches of it apart
		:beside :nil :losses 0 :kin (Fmap 101) :froms (list) :carried_from (Fmap 11) :batches_from (Fmap 11)
		;the world of another it stands in too, (:stand_in), a +stands, and
		;the walls it is there by the things of it they are
		:stands_in :nil :mirrored (Fmap 101))
	;what meets kicked apart at where it meets, not at its middle, one
	;that lands on another held up by it
	(unless within
		(each (# (. world :boxes :part %0 +bounce +grind +up_way +up_bias +up_most)) '(:part :ground :whole)))

	;what an app's own class, made over this one, gives. A mass is (x0 z0
	;x1 z1 y0 y1 kind id ...), id its building's number

	(defmethod :gravity (gravity &optional pull)
		; (. wreck :gravity gravity [pull]) -> wreck
		;its gravity, a vector, +gravity, down, as built; none in space, or
		;a pull of its own, (pull place velocity) -> acceleration, the
		;wreck's gravity and more, each step for each thing that moves, as a
		;turning frame or a black hole has. Each thing moving given it now
		(def this :gravity gravity :pull pull)
		(defq mover (. (get :world this) :mover))
		(each (# (. mover :set %0 :accel (if pull (pull (. mover :place %0) (. mover :vel %0)) gravity)))
			(get :moving this))
		this)

	(defmethod :floor (floor lost)
		; (. wreck :floor floor lost) -> wreck
		;has it a floor, :t as built: :nil, in space, nothing it falls on or
		;is laid flat on, nor any air to slow it, or :things, only what is fixed
		;in its world, that has no one height, so what falls together falls each
		;for itself, not as a clump, and is laid as rubble is,
		;said before a building is made live; and how far under its ground,
		;what (:foot) says, a thing goes before it is lost, +lost as built,
		;or with no gravity either, any way from where it stood
		(def this :floor floor :lost_under lost)
		this)

	(defmethod :scale (unit density section piece)
		; (. wreck :scale unit density section piece) -> wreck
		;of a world whose metre is so many units: how heavy a unit each way of
		;a thing is, and how fast, in units, a land breaks a section and a
		;leaf. What is loose goes by it, how it is thrown, slows, lies and is
		;held. How a building stands, how far a blast reaches, and what falls as
		;one, a clump, do not: a floor in such a world is :things, (:floor),
		;which has none. (:shots) is said after it
		(defq tuned (nums-scale +tuned unit))
		;those that are no length: shares, times, angles
		(each (# (elem-set tuned %0 (elem-get +tuned %0))) *tuned_bare*)
		(elem-set tuned (const (- +mk_break_section +mk_tuned_first)) section)
		(elem-set tuned (const (- +mk_break_piece +mk_tuned_first)) piece)
		(def this :unit unit :density density :tuned tuned :shot_reach (* +blast_reach unit))
		this)

	(defmethod :shots (reach)
		; (. wreck :shots reach) -> wreck
		;how far the blast of the app's shots reaches at most, +blast_reach
		;as built: one that reaches further is a missile's, and makes dust
		;of most of what it breaks, (wreck-pulverise?)
		(def this :shot_reach reach)
		this)

	(defmethod :spare (keys)
		; (. wreck :spare keys) -> wreck
		;the shapes of leaf, by their keys, no blast makes dust of, only
		;throws, nor are gone to make room: what an app has more to do
		;with, (:take)
		(def this :spared keys)
		this)

	(defmethod :take (at reach keys)
		; (. wreck :take at reach keys) -> num
		;the leaves loose, of the shapes of keys, within reach of a place,
		;taken, gone with no dust: how many
		(defq recs (get :recs this) mover (. (get :world this) :mover) got (filter (lambda (thing)
				(defq rec (elem-get recs thing))
				(and (= (first rec) +rung_leaf) (< (vec-dist (. mover :place thing) at) reach) (find (first (first (wreck-groups this rec))) keys)))
			(get :moving this)))
		(each (# (wreck-gone this %0 (elem-get recs %0))) got)
		(length got))

	(defmethod :crush (d at fast few room)
		; (. wreck :crush d at fast few room) -> :nil | parts
		;what still stands of mass d falling in to a place, a few things of
		;it a step, till none is left, :nil: each torn loose and off toward
		;it so fast, while no more than room of the wreck are moving, the
		;rest gone, no dust, how many parts of it
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(defq recs (get :recs this) mover (. (get :world this) :mover) seen (Fset 101) things (list) eaten 0)
		(each (lambda (cells)
				(some (# (cond
						((= %0 -1) :nil)
						((>= (length things) few))
						((. seen :find %0) :nil)
						(:t (. seen :insert %0) (push things %0) :nil)))
					cells))
			(list wcells bcells))
		(each (lambda (thing)
				(defq rec (elem-get recs thing) way (nums-sub at (. mover :place thing)))
				(cond
					;all of it, or a storey, opened, its parts the next
					((or (= (first rec) +rung_mass) (= (first rec) +rung_storey)) (wreck-open this thing rec))
					((< (wreck-many this) room)
						(wreck-wake this thing rec (nums-scale way (/ fast (max +double_1 (vec-length way)))) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
					(:t (setq eaten (+ eaten (wreck-parts-in rec)))
						(wreck-gone this thing rec))))
			things)
		(if (nempty? things) eaten))

	(defmethod :draw_in (at size far k dt &optional keep torn)
		; (. wreck :draw_in at size far k dt [keep torn]) -> num
		;what is loose within far of a place drawn to it for dt seconds, k
		;metres a second squared at most, as hard as that half as far off as
		;far or nearer, less further out, and round it as it comes, what it
		;goes wide of it slowed, so it spirals in: what it reaches into, size about it, gone, with no dust,
		;however big, but one with what is kept in it broken; what is held from it by what
		;stands, still for +draw_held, crushed where it is, broken or a puff
		;of dust, +draw_crush a step; and leaves of the shapes of keep left.
		;With torn a section that comes that near is broken into its leaves,
		;and a whole twice as far off into its sections, +draw_crush a step.
		;How many parts went; and :drawn, how many are left within half of
		;far, a whole as many as it is of, but none of those of keep
		(defq recs (get :recs this) mover (. (get :world this) :mover) gone (list) broke (list) dust (list) half (* far +double_1/2) drawn 0
			near (* size +draw_near) slow (min +double_1 (* dt +draw_slow)) since (- (get :now this) +draw_held)
			kept (lambda (rec) (and keep (some (lambda ((key &ignore)) (if (find key keep) :t)) (wreck-groups this rec)))))
		(each (lambda (thing)
				(defq way (nums-sub at (. mover :place thing)) off (vec-length way) rec (elem-get recs thing) leaf (= (first rec) +rung_leaf) vel (. mover :vel thing)
					;where it reaches into it, by its half size, the mean of its sides'
					size (+ size (* (reduce + (elem-get rec +rec_dims)) +double_1/6)))
				(when (< off far)
					(and (< size off half) (nand leaf (kept rec)) (setq drawn (+ drawn (wreck-parts-in rec))))
					(cond
						;a whole near enough broken into its sections, and one of those
						;nearer into its leaves, so it is torn finer as it comes
						((and torn (not leaf) (< (+ (length dust) (length broke)) +draw_crush)
								(< (- off size) (if (within (first rec) +rung_whole) (* torn +double_2) torn)))
							(push broke thing))
						((and (> off size) (< (elem-get rec +rec_moved) since) (< (+ (length dust) (length broke)) +draw_crush)
								(< (vec-length vel) +draw_still) (not (kept rec)))
							(push (cond ((< off near) gone) (leaf dust) (broke)) thing))
						((> off size)
							(defq in (nums-scale way (/ +double_1 off)) pull (* k dt (min +double_1 (/ (- far off) half))))
							(. mover :push thing (nums-sub (nums-add (nums-scale in pull)
									(nums-scale (vec-cross-3d in (const (doubles +double_0 +double_1 +double_0))) (* pull +draw_round)))
								(nums-scale (nums-sub vel (nums-scale in (nums-dot vel in))) slow))))
						((not (kept rec)) (push gone thing))
						((not leaf) (push broke thing)))))
			(get :moving this))
		(def this :drawn drawn)
		(defq parts (reduce (# (+ %0 (wreck-parts-in (elem-get recs %1)))) gone (length dust)))
		(each (# (wreck-gone this %0 (elem-get recs %0))) gone)
		(each (# (wreck-puff this %0 (elem-get recs %0))) dust)
		(each (# (wreck-tree-break this %0 (elem-get recs %0) :nil)) broke)
		parts)

	(defmethod :height (x z)
		; (. wreck :height x z) -> y
		;how high the ground is at a place
		+double_0)

	(defmethod :steep ()
		; (. wreck :steep) -> slope
		;the steepest it is anywhere, or more, its height is asked again
		;only as a thing has gone so far it may not be near what it was,
		;45 degrees if not given
		+double_1)

	(defmethod :made (ms)
		; (. wreck :made ms) -> wreck
		;a building made live, ms its masses, (:make-tree), before they are,
		;for the app to make what it stands on and round it, and say how
		;high its ground is, :ground
		this)

	(defmethod :stepping ()
		; (. wreck :stepping) -> wreck
		;what the app does each step, (:step), before what moves is moved
		this)

	(defmethod :top (m)
		; (. wreck :top m) -> y
		;how high a mass whole is
		(elem-get m +mass_nj))

	(defmethod :leafy? (kind)
		; (. wreck :leafy? kind) -> :t | :nil
		;is a piece of this kind leaves, green dust when blasted, nothing a
		;fire burns on
		:nil)

	(defmethod :fixed_key (o)
		; (. wreck :fixed_key o) -> :nil | num
		;what a fixed body that holds rubble is kept as, (wreck-link): a
		;building whole by its block and place, (wreck-whole-key), so the
		;same when it comes near again; :nil the ground or a plinth, which
		;never go
		(if (defq got (. (get :whole_bodies this) :find o)) (wreck-whole-key (first got) (second got))))

	(defmethod :apart? (rec)
		; (. wreck :apart? rec) -> :t | :nil
		;does a section come loose as its leaves, not as one thing: one of
		;leaves with nothing between them, a slope metres over its ceiling,
		;is no solid, and would turn and lie as if there were: never, as
		;built
		:nil)

	(defmethod :break (thing)
		; (. wreck :break thing) -> :t | :nil
		;a thing a rung down, by no blast, (wreck-break)
		(wreck-break this thing :nil))

	(defmethod :break_own (thing rec blast)
		; (. wreck :break_own thing rec blast) -> wreck
		;a thing of a rung of the app's own, from +rung_size, broken, as a
		;blast at blast, if one, does it, (wreck-break)
		this)

	(defmethod :blast_own (at reach)
		; (. wreck :blast_own at reach) -> wreck
		;what a blast at a place, reaching so far, does to what is the
		;app's own, after it has done the rest, (wreck-blast-ring)
		this)

	(defmethod :blown (rec kick)
		; (. wreck :blown rec kick) -> doubles
		;what a blast's throw, kick, (wreck-kick), is to a thing, as heavy
		;as the app says it is
		kick)

	(defmethod :look ()
		; (. wreck :look) -> (x z far section)
		;where the app looks from, x z, how far off a thing moving is asked
		;about, (:look_at?), a section as far as section times a leaf,
		;every +far_every steps, (wreck-move): never, as built
		(list +double_0 +double_0 +look_never +double_1))

	(defmethod :look_at? (thing rec p air)
		; (. wreck :look_at? thing rec p air) -> :t | :nil
		;a thing moving at p, far from where the app looks, (:look), let go
		;of, (:let_go): air how much more of falling it gains a step than it
		;has landed: never, as built
		:nil)

	(defmethod :anchors (mass)
		; (. wreck :anchors mass) -> :nil | (p ...)
		;the cells of a mass held from outside it, walls then bays numbered
		;as (wreck-cell-holder) has them, so held by the joined rule, as in
		;space, (wreck-joined-cells), each part held only by being joined
		;to them; :nil if it is rigged, standing on what is under it, the
		;first storey on its foot: :nil, as built
		:nil)

	(defmethod :far? (thing rec)
		; (. wreck :far? thing rec) -> :t | :nil
		;a leaf or a section come to rest let go of, (:let_go), never asleep
		;among the rubble: never, as built
		:nil)

	(defmethod :let_go (thing rec)
		; (. wreck :let_go thing rec) -> wreck
		;a thing let go of, as the app says, (:far?) (:look_at?): gone
		(wreck-gone this thing rec)
		this)

	(defmethod :rested (thing rec small)
		; (. wreck :rested thing rec small) -> wreck
		;a thing come to rest, asleep among the rubble, small if a leaf or a
		;section, for the app to know
		this)

	(defmethod :seen? (p)
		; (. wreck :seen? p) -> :t | :nil
		;is a place in the app's view, for what goes first when more move
		;than +moving_most, (wreck-thin), and if one gone is to leave dust:
		;as (:looked) says, none if it has not been
		(if (defq look (get :looks this)) (second (look p +double_0))))

	(defmethod :looked (look)
		; (. wreck :looked look) -> wreck
		;how the app sees what is loose of it, for one adrift with no ground
		;to look across: (look p size) -> (far seen), how far a place is from
		;its eye, and is a thing so big there in its view, or was of late
		(def this :looks look)
		this)

	(defmethod :clear_far (near far over)
		; (. wreck :clear_far near far over) -> count
		;the sections and leaves moving that are too far off to matter let
		;go of, as the app sees them, (:looked): one in its view further than
		;far times its size, a puff of dust, (wreck-puff), one out of it
		;than near times, nothing left; +clear_look of them looked at a
		;call, the next the next, and +clear_most let go of at most. And
		;over of them more, whatever their distance, those out of view
		;first, then those in it, of each the furthest first. A whole only out
		;of view and that far off, as if no bigger than +clear_whole, all of
		;a mass as big as +clear_mass or bigger that, as it is looked for
		;where it went. What
		;is spared, (:spare), goes as the rest does out of view; in it, never
		;for how far off it is, and the last of all. How many went. As it looks it
		;counts what moves, as of the last time it had been through it all:
		;:levels, how many of each rung, an app's own the last, (wreck-levels),
		;and :could_be, how many bodies they may yet come to, a whole as many
		;as the parts it is of, (wreck-parts-in)
		(defq look (get :looks this) recs (get :recs this) mover (. (get :world this) :mover) moving (cat (get :moving this)) n (length moving)
			at (if (< (defq at (get :clear_at this)) n) at 0) end (min n (+ at +clear_look)) gone 0
			sight (lambda (thing)
				(defq rec (elem-get recs thing))
				(and (or (within (first rec) +rung_small) (within (first rec) +rung_whole))
					(defq size (reduce max (elem-get rec +rec_dims)) saw (look (. mover :place thing) size))
					(or (not (defq kept (and (second saw) (wreck-spares? this rec)))) (> over 0))
					(or (within (first rec) +rung_small)
						(and (not (second saw)) (> (first saw) (* (setq size (min size (if (and (= (first rec) +rung_mass) (>= size +clear_mass)) +clear_mass +clear_whole))) near))))
					(cat saw (list size thing rec kept))))
			go (lambda ((& seen & thing rec &ignore))
				(++ gone)
				(if seen (wreck-puff this thing rec) (wreck-gone this thing rec)))
			;all of them at once if all are to be looked at, or none are
			all (or (not look) (> over 0)) from (if all 0 at) to (if all n end) tally (if (= from 0) (cat (wreck-levels) '(0)) (get :tally this)))
		(each! (lambda (thing)
				(defq rec (elem-get recs thing) rung (min (first rec) +rung_size))
				(elem-set tally rung (inc (elem-get tally rung)))
				(elem-set tally -2 (+ (last tally) (wreck-parts-in rec))))
			(list moving) from to)
		(def this :tally tally)
		(if (= to n) (def this :levels (most tally) :could_be (last tally)))
		(if all (def this :clear_at 0))
		(cond
			((not look))
			((> over 0)
				(defq seen (sort (filter (# %0) (map sight moving)) (lambda (a b)
						(cond
							((and (last a) (not (last b))) 1)
							((and (last b) (not (last a))) -1)
							((and (second a) (not (second b))) 1)
							((and (second b) (not (second a))) -1)
							((> (first a) (first b)) -1)
							((< (first a) (first b)) 1)
							(0)))))
				(each! go (list seen) 0 (min over (length seen))))
			(:t (each! (lambda (thing)
						(and (< gone +clear_most) (defq saw (sight thing))
							(> (first saw) (* (third saw) (if (second saw) far near)))
							(go saw)))
					(list moving) at end)
				(def this :clear_at (if (< end n) (- end gone) 0))))
		gone)

	(defmethod :morph (box)
		; (. wreck :morph box) -> double
		;how far the leaves in a box, (lo hi), are brought to what they are
		;far off, 0 to 1, live.shader's (leaf-morphed): never, as built
		+double_0)

	(defmethod :leaf_verts (key)
		; (. wreck :leaf_verts key) -> :nil | doubles
		;the corners of a shape at unit size, 3 numbers each, if it does not
		;fill its box, a slope's panel, so what is of it has a box baked of
		;them, (wreck-fit): none, each a box
		:nil)

	(defmethod :aim_small ()
		; (. wreck :aim_small) -> double
		;how long a piece fallen may be and a missile fly past it,
		;(wreck-aim-parts), +aim_small, Armour's leaves but not its sections
		+aim_small)

	(defmethod :live? (id)
		; (. wreck :live? id) -> :t | :nil
		(if (find id (get :ids this)) :t))

	(defmethod :make-tree (ms tree)
		; (. wreck :make-tree ms tree) -> wreck
		;a building broken into its sub-objects, of its tree of parts,
		;(wreck-tree): each mass whole, a thing asleep where it stands, in
		;all its cells, which a blast opens into storeys and they into
		;sections, (wreck-open). Of each mass its details: its sections, the
		;keys of its leaves' shapes, its perimeter and bays a storey, which
		;storeys to be drawn again, (wreck-show), of each key its instances
		;as they stand and as they are drawn, their mesh and whether to be
		;made again, the instances of leaves none of whose faces are seen,
		;which sections are shown, of each leaf its box, key whole and name,
		;the names, and where its instance is, (wreck-leaves), (wreck-tree)
		(bind '(& & & masses &ignore) tree)
		(defq id (elem-get (first ms) 7))
		;its hash among the live, and what the app does as it is made live,
		;(:made)
		(push (get :ids this) id)
		(. this :made ms)
		(each (lambda (m flat)
				(bind '(mass box) (wreck-mass-of this tree flat))
				(defq det (last (get :details this)))
				(wreck-whole-stand this det mass -1 id (apply (const cat) (elem-get det +det_srows)) +rung_mass box)
				;all of it drawn as it was sent, none to be looked at, (wreck-show)
				(each (lambda (&) (elem-set (elem-get det +det_rows) (!) :t)) (elem-get det +det_rows)))
			ms masses)
		;each mass not on the ground on the roof of the one under it most
		(defq all (get :masses this) d0 (- (length all) (length ms)) ground (get :ground this))
		(each (lambda ((x0 z0 x1 z1 y0 &ignore))
				(defq me (+ d0 (!)))
				(unless (< (- y0 ground) +plinth_near)
					(defq best :nil most +double_0)
					(each (lambda ((a0 b0 a1 b1 & y1 &ignore))
							(when (< (abs (- y1 y0)) +carry_near)
								(defq w (* (max +double_0 (- (min x1 a1) (max x0 a0))) (max +double_0 (- (min z1 b1) (max z0 b0)))))
								(if (> w most) (setq most w best (+ d0 (!))))))
						ms)
					(elem-set (elem-get all me) +mass_low best)))
			ms)
		this)

	(defmethod :mass (tree)
		; (. wreck :mass tree) -> d
		;what the first mass of a tree is made of, (wreck-tree), known, none of
		;it standing, and none drawn by (:batches): a kind of thing there are
		;many of, (:loose), whose wholes the app draws
		(defq d (elem-get (first (wreck-mass-of this tree (first (elem-get tree 3)))) +mass_det))
		(push (elem-get (get :details this) d) :done)
		d)

	(defmethod :loose (d at turn id)
		; (. wreck :loose d at turn id) -> thing
		;one more of mass d, (:mass), whole, of no building, asleep at a place,
		;held, and turned so, its building's number id: as it is broken,
		;(:break), its sections come loose, that break in their turn
		(defq det (elem-get (get :details this) d) lohi (elem-get det +det_lohi) ps (apply (const cat) (elem-get det +det_srows)))
		(bind '(lo hi) (wreck-box lohi ps))
		(defq dims (nums-sub hi lo) half (nums-scale dims (* +double_1/2 +shrink)) world (get :world this)
			thing (. world :add :part at (list :box (first half) (second half) (third half)) :type +type_part :spin (cat +still_spin turn)
				:mass (* (first dims) (second dims) (third dims) (get :density this)) :spin_top +tumble_most))
		(. world :sleep thing)
		(wreck-rec this thing (list +rung_mass (list :mass :nil 0 lo hi d -1 ps) :nil -1 id dims (get :kind_plain this)
			:still :nil :nil :nil +double_0 :nil (nums-scale (nums-add lo hi) +double_1/2) :nil))
		thing)

	(defmethod :standing (d)
		; (. wreck :standing d) -> num
		;how many parts of mass d stand
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(reduce (# (if (= %1 -1) %0 (inc %0))) bcells (reduce (# (if (= %1 -1) %0 (inc %0))) wcells 0)))

	(defmethod :stood (&optional ds)
		; (. wreck :stood [ds]) -> num
		;how many parts of the masses of those numbers stand, all if none are
		;given, as they were last counted: each the first time it is asked
		;of, and one of them again a call, in turn
		(defq parts (get :stood_parts this) ds (ifn ds (map (const !) (get :masses this))) at (get :stood_at this))
		(while (< (length parts) (length (get :masses this))) (push parts -1))
		(when (nempty? ds)
			(if (>= at (length ds)) (setq at 0))
			(elem-set parts (elem-get ds at) -1)
			(def this :stood_at (inc at)))
		(reduce (lambda (n d)
				(if (= (elem-get parts d) -1) (elem-set parts d (. this :standing d)))
				(+ n (elem-get parts d)))
			ds 0))

	(defmethod :parts (d)
		; (. wreck :parts d) -> num
		;how many parts mass d has as it is built
		(defq secs (elem-get (elem-get (get :details this) d) +det_secs) n 0)
		(times (/ (length secs) +sec_size) (if (/= (elem-get secs (+ (* (!) +sec_size) +sec_leaves)) 0) (++ n)))
		n)

	(defmethod :give (ds other)
		; (. wreck :give ds other) -> other
		;its masses of those numbers made another wreck's, as they stand,
		;all that is gone of them gone, their meshes and all, drawn and met
		;there just as they were here: a part of it that goes its own way,
		;the app moving all of that wreck as one. The other is new, given
		;none before, or was given of this one; each mass has the number it
		;had, and there is none of it here from then on. What is loose
		;stays
		(defq masses (get :masses this) details (get :details this) recs (get :recs this) world (get :world this) mover (. world :mover)
			to_world (get :world other) in_use (get :meshes this) to_use (get :meshes other) carried (get :carried other) moved (Fmap 1021)
			none_of (lambda (mass)
				(defq mass (cat mass))
				(each (# (elem-set mass %0 (fill (nums) (length (elem-get mass %0)) -1))) (list +mass_wcells +mass_bcells))
				mass)
			no_det (lambda (det) (elem-set (defq det (cat (slice det 0 +det_isle) (list :done))) +det_box :nil) det)
			move (lambda (h)
				(unless (defq to (. moved :find h))
					(defq rec (elem-get recs h) dims (elem-get rec +rec_dims) half (nums-scale dims (* +double_1/2 +shrink)) gone (cat rec))
					(setq to (. to_world :add :part (cat (. mover :place h)) (list :box (first half) (second half) (third half)) :type +type_part
						:spin (cat +still_spin (. mover :turned h)) :mass (* (first dims) (second dims) (third dims) (get :density this)) :spin_top +tumble_most))
					(. to_world :sleep to)
					(elem-set gone +rec_state :gone) (elem-set gone +rec_mass :nil)
					(elem-set recs h gone)
					(. world :remove h)
					;its leaves carried by the other's cells from now on
					(each (lambda (group)
							(defq key (elem-get group +group_key))
							(unless (defq cell (. carried :find key)) (. carried :insert key (setq cell (list key (floats)))))
							(elem-set group +group_cell cell))
						(ifn (elem-get rec +rec_groups) '()))
					(wreck-rec other to rec)
					(wreck-unmirror this h)
					(wreck-mirror other to rec)
					(. moved :insert h to))
				to))
		(when (empty? (get :masses other))
			(each (# (push (get :masses other) (none_of %0)) (push (get :details other) (no_det %1))) masses details)
			(def other :ids (cat (get :ids this))))
		(each (lambda (d)
				(defq mass (elem-get masses d) det (elem-get details d) flat (elem-get det +det_flat))
				(elem-set masses d (none_of mass)) (elem-set details d (no_det det))
				(elem-set (get :masses other) d mass) (elem-set (get :details other) d det)
				(each (lambda (cells) (each (# (if (/= %0 -1) (elem-set cells (!) (move %0)))) cells))
					(list (elem-get mass +mass_wcells) (elem-get mass +mass_bcells)))
				(each (# (when (num? %0) (. in_use :erase %0) (. to_use :insert %0)))
					(cat (elem-get det +det_meshes) (list (elem-get flat +flat_mesh)) (map (# (elem-get %0 +look_mesh)) (ifn (elem-get flat +flat_look) '())))))
			ds)
		;what shook is still there
		(def this :shakes (filter (lambda ((h &ignore))
				(cond
					((defq to (. moved :find h)) (wreck-still other to (elem-get (get :recs other) to)) :nil)
					(:t)))
			(get :shakes this)))
		(def this :joined (Fmap 31) :weaks (Fmap 31) :walled (Fmap 31))
		other)

	(defmethod :beside (other)
		; (. wreck :beside other) -> wreck
		;what comes loose of it is another's from now on, that takes it,
		;(:take_loose), so there is room for no more than are loose of both,
		;and what has to go to make some goes of that
		(def this :beside other)
		this)

	(defmethod :take_loose (other key from (at turn) &optional vel round mid only)
		; (. wreck :take_loose other key from frame [vel round mid only]) -> wreck
		;all that is loose of another wreck, that is made in a frame, (at
		;turn), of this one's, taken from it, where it is and going as it
		;goes: so what comes loose of many is met, moved and counted as one.
		;If that frame goes, how fast, and turns, round, a way as long as
		;how fast, radians a second, about mid; or only those things of it.
		;The other is by its key, a
		;number no other has, and what is of it drawn apart by from,
		;(:draws)
		(defq theirs (get :recs other) masses (get :masses other) details (get :details other) their_mover (. (get :world other) :mover)
			to_world (get :world this) mover (. to_world :mover) kin (get :kin this) froms (get :froms this)
			;a mass of the other's by its number among this one's: what its parts
			;are made of, none of it standing, nor drawn
			kin_of (lambda (d)
				(defq named (+ (* key +kin_most) d))
				(unless (defq to (. kin :find named))
					(enum-bind +mass (elem-get masses d) perim floors ni nj square)
					(defq det (cat (slice (elem-get details d) 0 +det_isle) (list :done)))
					(elem-set det +det_box :nil)
					(elem-set det +det_nodes (map (const (lambda (&ignore) :nil)) (elem-get det +det_nodes)))
					(setq to (length (get :masses this)))
					(push (get :masses this) (list perim floors (nums) (nums) ni nj to :nil square))
					(push (get :details this) det)
					(while (< (length froms) to) (push froms :nil))
					(push froms from)
					(. kin :insert named to))
				to))
		(each (lambda (h)
				(defq rec (elem-get theirs h) dims (elem-get rec +rec_dims) half (nums-scale dims (* +double_1/2 +shrink)) slot (cat (elem-get rec +rec_slot))
					place (nums-add at (quat-vec3-rot turn (. their_mover :place h))) v (quat-vec3-rot turn (. their_mover :vel h))
					spin (quat-vec3-rot turn (slice (elem-get (get :spins their_mover) h) +whirl_rate_first +whirl_turn_first)) new_rec (cat rec) d (if (within (first rec) +rung_whole) +whole_det +slot_det))
				(if vel (setq v (nums-add v (nums-add vel (vec-cross-3d round (nums-sub place mid)))) spin (nums-add spin round)))
				(defq thing (. to_world :add :part place (list :box (first half) (second half) (third half)) :type +type_part :vel v
					:spin (cat spin (quat-mul turn (. their_mover :turned h))) :mass (* (first dims) (second dims) (third dims) (get :density this)) :spin_top +tumble_most))
				(elem-set slot d (kin_of (elem-get slot d)))
				(elem-set new_rec +rec_slot slot)
				(elem-set new_rec +rec_track :nil)
				(if (defq groups (elem-get rec +rec_groups))
					(elem-set new_rec +rec_groups (wreck-celled this (map (const most) groups) from)))
				(elem-set rec +rec_state :gone)
				(. (get :world other) :remove h)
				(wreck-rec this thing new_rec)
				(wreck-loosen this thing new_rec)
				(push (get :moving this) thing))
			(ifn only (get :moving other)))
		(def other :moving (if only (filter (# (not (find %0 only))) (get :moving other)) (list)))
		this)

	(defmethod :stand_in (world key (at turn) type &optional whole moves of)
		; (. wreck :stand_in world key frame type [whole moves of]) -> wreck
		;what stands of it stands in another world too, a wall there of a
		;type to what is loose in it, each of its parts by its box, where
		;the frame it is made in is there; and what comes to stand of it
		;from now on, and none of what no longer does. By a key, a number
		;as far from any other's as there may be things in it. A mass whole
		;only if whole, else as it is opened, (:stand_open); and moves is
		;whether it is moved there, (:stand_moved), and of the thing of that
		;world it is, (. world :fix) :of, knocked by what meets it, if any
		(def this :stands_in (list world key (cat at) (cat +still_spin turn) type whole moves of))
		(each (# (and %0 (elem-get %0 +rec_mass) (wreck-mirror this (!) %0))) (get :recs this))
		this)

	(defmethod :stand_open (d)
		; (. wreck :stand_open d) -> wreck
		;mass d a wall there too, though it is whole, (:stand_in)
		(enum-bind +mass (elem-get (get :masses this) d) wcells)
		(when (and (defq in (get :stands_in this)) (nempty? wcells) (/= (defq thing (first wcells)) -1))
			(defq rec (elem-get (get :recs this) thing))
			(when (and (= (first rec) +rung_mass) (not (. (get :mirrored this) :find thing)))
				(defq whole (elem-get in +stands_whole))
				(elem-set in +stands_whole :t)
				(wreck-mirror this thing rec)
				(elem-set in +stands_whole whole)))
		this)

	(defmethod :stand_moved ((at turn) moves)
		; (. wreck :stand_moved frame moves) -> wreck
		;where its frame is in the world it stands in now, (:stand_in), and
		;is it still to move, before that world's next step
		(defq in (get :stands_in this) was (elem-get in +stands_moves) spin (elem-get in +stands_spin))
		(when (or moves was)
			(nums-add at (const (doubles +double_0 +double_0 +double_0)) (elem-get in +stands_at))
			(each (# (elem-set spin (+ +whirl_turn_first (!)) %0)) turn))
		(when (nql moves was)
			(elem-set in +stands_moves moves)
			(defq collide (. (elem-get in +stands_world) :collide))
			(. (get :mirrored this) :each (lambda (& id) (. collide :still id (not moves)))))
		this)

	(defmethod :stand_out ()
		; (. wreck :stand_out) -> wreck
		;it stands in no other world any more, (:stand_in)
		(when (get :stands_in this)
			(defq things (list))
			(. (get :mirrored this) :each (lambda (thing &) (push things thing)))
			(each (# (wreck-unmirror this %0)) things)
			(def this :stands_in :nil))
		this)

	(defmethod :whole_boxes (m)
		; (. wreck :whole_boxes m) -> ((mid half turn top) ...)
		;the boxes a mass whole is met by, each its middle, half its size,
		;its turn, :nil if square to the world, and how high its top is, what
		;lies on it is held at, :nil if it slopes: one, from a metre under
		;its foot to its top, (:top)
		(bind '(x0 z0 x1 z1 y0 &ignore) m)
		(defq y0 (- y0 +double_1) y1 (. this :top m))
		(list (list (doubles (* (+ x0 x1) +double_1/2) (* (+ y0 y1) +double_1/2) (* (+ z0 z1) +double_1/2))
			(doubles (* (- x1 x0) +double_1/2) (* (- y1 y0) +double_1/2) (* (- z1 z0) +double_1/2)) :nil y1)))

	(defmethod :whole (id b n ms)
		; (. wreck :whole id b n ms) -> wreck
		;a building whole, one object of the world: its masses' boxes fixed,
		;(:whole_boxes), which another meets and a shot hits,
		;(:aim), its block and place in it, (b n id)
		(defq world (get :world this) bodies (list) group (cat "whole " (str id)))
		(each (lambda (m)
				(each (lambda ((mid (hx hy hz) &optional turn top))
						(defq body (. world :fix group :whole mid (list :box hx hy hz) :turn turn :type +type_whole))
						(push bodies body)
						(. (get :whole_bodies this) :insert body (list b n id))
						(if top (. (get :whole_tops this) :insert body top)))
					(. this :whole_boxes m)))
			ms)
		(. (get :wholes this) :insert id bodies)
		this)

	(defmethod :unwhole (id &optional b n)
		; (. wreck :unwhole id [b n]) -> wreck
		;a building whole let go of, far off; or broken into its sub-objects,
		;its block and place in it b and n, what lay on its roof asked again
		;what holds it, (wreck-hand)
		(if b (wreck-hand this (wreck-whole-key b n)))
		(when (defq bodies (. (get :wholes this) :find id))
			(. (get :world this) :unfix (cat "whole " (str id)))
			(each (# (. (get :whole_bodies this) :erase %0) (. (get :whole_tops this) :erase %0)) bodies)
			(. (get :wholes this) :erase id))
		this)

	(defmethod :aim (from way far &optional past without)
		; (. wreck :aim from way far [past without]) -> :nil | (along whole)
		;how far along a way the first of the buildings is, a building whole,
		;(b n id), or :nil for the parts of those broken, their ground or
		;what else is fixed: what stands met by its leaves as they are drawn,
		;what has fallen by its box; past the small
		;pieces, flying or at rest, if asked, a missile's, (wreck-aim-parts);
		;through what is of the types of without, a mask, if given. Each
		;asked no further than the nearest yet
		(defq world (get :world this) keep (lognot (ifn without 0)) along :nil whole :nil
			nearer (lambda (at) (when at (setq along at far at whole :nil) :t)))
		(if (defq hit (. world :cast from way far +double_0 (logand (get :fixed_types this) keep (const (lognot +type_whole)))))
			(nearer (second hit)))
		(when (defq hit (. world :cast from way far +double_0 (const (bit-mask +type_whole))))
			(nearer (second hit))
			(setq whole (. (get :whole_bodies this) :find (first hit))))
		;one falling as one nearer than either
		(nearer (wreck-isles-aim this from way far))
		(nearer (wreck-aim-parts this from way far (logand (get :loose_types this) keep) (if past (. this :aim_small))))
		(if along (list along whole)))

	(defmethod :ready (at far time)
		; (. wreck :ready at far time) -> :t | :nil
		;a shot on its way to a place, its blast to reach +blast_reach or as
		;far as asked, :nil not: the wholes there opened as it will have
		;them, nothing seen of it, till time us are gone, so there is the
		;less to do as it lands; :t if there is more of it to do yet
		(def this :blast_reach (ifn far +blast_reach))
		(wreck-room this)
		(defq more (wreck-near-open this at (get :blast_reach this) time))
		(def this :blast_reach +blast_reach)
		more)

	(defmethod :blast (at &optional far)
		; (. wreck :blast at [far]) -> broke
		;a blast at a place, reaching +blast_reach or as far as asked, all of
		;it at once, (wreck-blast-ring). How many it broke
		(defq reach (ifn far +blast_reach))
		(def this :blast_at at)
		(wreck-blast-ring this at reach +double_0 (* reach +blast_shake) :nil))

	(defmethod :shelter (ds)
		; (. wreck :shelter ds) -> wreck
		;the masses of these numbers broken by no blast, (:blast) (:tear),
		;till said again: what a shield is round
		(def this :sheltered ds)
		this)

	(defmethod :tear (at near mid far few)
		; (. wreck :tear at near mid far few) -> num
		;what stands round a place, past what a blast there has broken,
		;(:blast), torn off whole, the nearest first and the further off the
		;bigger: from near to mid patches of a storey, few of them at most, and
		;from mid to far a storey, one. How many came away
		(defq world (get :world this) recs (get :recs this) torn 0
			;those standing whole of a rung nearer than so far, the nearest first
			wholes (lambda (rung to)
				(defq out (list))
				(each (lambda ((thing &ignore))
						(and (< thing (length recs)) (defq rec (elem-get recs thing)) (= (first rec) rung)
							(eql (elem-get rec +rec_state) :still) (elem-get rec +rec_mass) (not (wreck-sheltered? this rec))
							(< (defq off (wreck-box-near this thing rec at)) to)
							(push out (list off thing rec))))
					(. world :near at to +type_part))
				(sort out (lambda (a b) (cond ((< (first a) (first b)) -1) ((> (first a) (first b)) 1) (0)))))
			tear_off (lambda (found most_torn)
				(each! (lambda ((& thing rec))
						(wreck-wake this thing rec (const (doubles +double_0 +double_0 +double_0)))
						(++ torn))
					(list found) 0 (min most_torn (length found)))))
		(each (lambda ((& thing rec)) (wreck-open this thing rec)) (wholes +rung_mass far))
		(each (lambda ((& thing rec)) (wreck-open this thing rec)) (wholes +rung_storey mid))
		(tear_off (filter (# (>= (first %0) near)) (wholes +rung_patch mid)) few)
		(tear_off (wholes +rung_storey far) 1)
		torn)

	(defmethod :wave (at far)
		; (. wreck :wave at far) -> wreck
		;a blast at a place, reaching so far, that goes out from it as one
		;does, the slower the further: its share of the ground it covers
		;each step, +wave_steps of them, the first now, so what a big one
		;does is no one frame's work. What it broke is told once it is done,
		;(:waved)
		(wreck-wave this (defq wave (list at far 0 0 (get :now this) :t)))
		(push (get :waves this) wave)
		this)

	(defmethod :waved ()
		; (. wreck :waved) -> ((at far broke) ...)
		;the blasts gone out as far as they reach, (:wave), since this was
		;last asked, and how many things each broke
		(defq out (get :waved this))
		(def this :waved (list))
		out)

	(defmethod :step (dt now)
		; (. wreck :step dt now) -> wreck
		;what moves moved on: one landed hard a rung down, one at rest a
		;while asleep where it lies; the shaken still again
		(def this :now now)
		(defq world (get :world this) mover (. world :mover) recs (get :recs this))
		;the blasts still going out, (:wave), but one begun since the last
		;step, this frame's work already
		(if (nempty? (get :waves this))
			(def this :waves (filter (# (if (elem-get %0 +wave_fresh) (progn (elem-set %0 +wave_fresh :nil) :t) (wreck-wave this %0))) (get :waves this))))
		;what the app does each step before what moves is moved, (:stepping)
		(. this :stepping)
		(defq drifts (wreck-weightless? this))
		(and drifts (= (% (get :turn this) +stray_every) 0) (wreck-strayed this))
		(defq moving (get :moving this))
		(when (nempty? moving)
			;what pulls each, if more than the wreck's gravity, (:gravity)
			(when (defq pull (get :pull this))
				(each (# (. mover :set %0 :accel (pull (. mover :place %0) (. mover :vel %0)))) moving))
			(. world :step dt)
			;each slowed as it rolls, counted as it crashes, turned over
			;toward lying flat as it slows leaning, and told by: broken,
			;come to rest or going on, in VP, (wreck-move), which stops
			;for what is not its to know
			(defq broke (list) rested (list) going (list) turn (get :turn this) state (nums 0 0 0) crash_at (get :crash_at this) look (. this :look)
				tuned (get :tuned this))
			;with no floor nothing leans far enough to be turned over, nor with
			;nothing pulling is any slow enough to come to rest
			(unless (get :floor this)
				(setq tuned (cat tuned))
				(elem-set tuned (const (- +mk_topple_cos +mk_tuned_first)) +double_-2)
				(elem-set tuned (const (- +mk_prop_cos +mk_tuned_first)) +double_-2)
				(if drifts (elem-set tuned (const (- +mk_settle_speed +mk_tuned_first)) +settle_never)))
			(defq
				nums (cat (doubles dt (* (second (get :gravity this)) +roll_air dt)
						(max +double_0 (- +double_1 (* +roll_slow dt))) (max +double_0 (- +double_1 (* +roll_turn dt)))
						(- (get :ground this) (get :lost_under this)) now (elem-get look +gaze_x) (elem-get look +gaze_z) (elem-get look +gaze_far) (. this :steep))
					tuned
						(doubles (elem-get look +gaze_section)) (const (doubles +double_1/2 +double_1 +double_0 +double_0 +double_0))))
			(def this :turn (inc turn))
			(while (/= (defq want (wreck-move (get :places mover) (get :vels mover) (get :spins mover) recs moving
						going rested broke turn crash_at state nums)) +want_none)
				(defq thing (elem-get moving (first state)) rec (elem-get recs thing) p (. mover :place thing) gone :nil)
				(case want
					;the ground's height under it, kept till it has gone so far
					;it may not be what it was, (:steep)
					(+want_high (defq track (elem-get rec +rec_track))
						(elem-set track +track_high (. this :height (first p) (third p)))
						(elem-set track +track_hx (first p)) (elem-set track +track_hz (third p)))
					;far from where the app looks, (:look), let go of as it
					;moves if it says, (:look_at?), each looked at every
					;+far_every steps
					(+want_look
						(if (setq gone (. this :look_at? thing rec p (elem-get nums +mk_air)))
							(progn (elem-set rec +rec_state :still) (. this :let_go thing rec))
							(elem-set state +move_stage 1)))
					(:t (wreck-gone this thing rec) (setq gone :t)))
				(when gone
					(elem-set state +move_at (inc (first state)))
					(elem-set state +move_stage 0)))
			(def this :crashes (+ (get :crashes this) (elem-get state +move_crashes)))
			(def this :moving going)
			;more moving than +moving_most, a section puffed as it would
			;break, not made more, (wreck-puff); no more than one whole
			;broken a step once +whole_time us are gone, the rest the next, so
			;those landed do not wait their turn for a minute
			(defq wholes 0 whole_began (pii-time))
			(each (lambda (thing)
					(defq rec (elem-get recs thing))
					(cond
						((and (within (first rec) +rung_section) (>= (wreck-many this) +moving_most))
							(wreck-puff this thing rec))
						((and (within (first rec) +rung_whole) (> (++ wholes) 1) (> (- (pii-time) whole_began) +whole_time))
							(push (get :moving this) thing))
						((wreck-break this thing :nil))
						((push (get :moving this) thing)))
					(task-slice))
				broke)
			(each (lambda (thing)
					(defq rec (elem-get recs thing) small (within (first rec) +rung_small))
					(cond
						;a leaf or a section at rest far from where the app looks
						;let go of as it comes to rest, never asleep among the
						;rubble, (:far?) (:let_go)
						((and small (. this :far? thing rec))
							(elem-set rec +rec_state :still)
							(. this :let_go thing rec))
						(:t (defq spin (elem-get (get :spins mover) thing))
							(elem-set spin +whirl_x +double_0) (elem-set spin +whirl_y +double_0) (elem-set spin +whirl_z +double_0)
							(. world :sleep thing)
							(wreck-still this thing rec :tree)
							;looked at itself, (wreck-stands), as what it came
							;to rest on may be moving yet and go on
							(push (get :fresh this) thing)
							;told the app, (:rested)
							(. this :rested thing rec small)))
					(task-slice))
				rested))
		;what falls as one, (wreck-drop)
		(wreck-drops this dt)
		;and what falls together, (wreck-clump)
		(wreck-clumps-drop this dt)
		;no more moving than +moving_most, (wreck-thin)
		(wreck-thin this)
		;the still standing on nothing woken, (wreck-stands)
		(wreck-stands this dt)
		;the shaken, still again
		(def this :shakes (filter (lambda ((thing until))
				(cond ((> until now))
					(:t (defq rec (elem-get recs thing))
						(if (eql (elem-get rec +rec_state) :shake) (wreck-still this thing rec))
						:nil)))
			(get :shakes this)))
		this)

	(defmethod :unmesh ()
		; (. wreck :unmesh) -> wreck
		;every mesh of it there is let go of by the render, its box's too: for
		;a wreck done with, as another takes its place
		(when (defq render (get :render this))
			(. (get :meshes this) :each (lambda (id) (. render :unmesh id)))
			(def this :meshes (Fset 101)))
		this)

	(defmethod :mesh_of (old got vertex)
		; (. wreck :mesh_of old got vertex) -> :nil | id | floats
		;a mesh of instances, got, with the vertex shader, its last, old, let
		;go: its number, of the wreck's, (:unmesh), or with no render the
		;instances, :nil if none
		(defq render (get :render this) in_use (get :meshes this))
		(and old render (num? old) (. render :unmesh old) (. in_use :erase old))
		(cond
			((= (length got) 0) :nil)
			(render (defq id (get :next this))
				(def this :next (inc id))
				(. render :mesh id got vertex)
				(. in_use :insert id)
				id)
			(got)))

	(defmethod :batches ()
		; (. wreck :batches) -> wreck
		;this frame's instances, by their meshes: each mass's standing, by
		;its leaves' shapes, and the rubble's, each a mesh of
		;the render's made again only as it changes, so the GPU is given it
		;the once; and what moves, shakes and flies, carried by the draw.
		;Each (mesh inst leaf box drop when whole), box what it is all in, (lo
		;hi), or :nil for what moves, its box not known, when, :near what is
		;too small to see in a wide map of the light, :wide what is drawn in
		;that alone, else in all, and whole :t if of masses that stand and
		;have lost nothing. A mass whose square of the ground is all so
		;far off its leaves are brought to nothing, (:morph), is drawn as
		;the square is, (wreck-cell), as every one is in the wide map
		(defq world (get :world this) mover (. world :mover) recs (get :recs this) out (list) render (get :render this) in_use (get :meshes this)
			shape (get :shape this) vertex (get :vertex this) mesh_of (# (. this :mesh_of %0 %1 %2)))
		;each mass's leaves as they stand, a storey changed shown again,
		;(wreck-drawn), and its floors, (wreck-floor)
		(defq masses (get :masses this))
		(. (get :cells this) :each (lambda (k cell)
			(bind '(fars & dirty lo hi & wholes &ignore) cell)
			(defq box (list lo hi) off (>= (. this :morph box) +double_1))
			(elem-set cell +square_off off)
			(each (lambda (field whole)
					(when dirty
						(defq insts (floats))
						(each (# (if (eql %1 whole) (setq insts (cat insts %0)))) fars wholes)
						(elem-set cell field (mesh_of (elem-get cell field) insts vertex)))
					(if (defq mesh (elem-get cell field)) (push out (list (shape "far") mesh :far box :nil (if off :nil :wide) whole))))
				(list +square_mesh +square_lost_mesh) '(:t :nil))
			(elem-set cell +square_dirty :nil)))
		(each (lambda (det)
			(unless (eql (defq isle (if (> (length det) +det_isle) (elem-get det +det_isle))) :done)
				(defq d (!) rows (elem-get det +det_rows))
				(each (lambda (got) (unless got (wreck-show this d (!)) (elem-set rows (!) :t))) rows)
				(bind '(& keys & & & & & meshes dirty &ignore) det)
				;an island's, (wreck-drop), as far down as it has fallen
				(defq drop (if isle (elem-get isle +isle_dy) +double_0) box (elem-get det +det_box) fl (elem-get det +det_floors) fm (elem-get det +det_flat)
					cell (elem-get fm +flat_cell) when_at (if cell :near) whole (and (not isle) (elem-get fm +flat_whole)))
				(and isle box (setq box (map (# (nums-sub %0 (doubles +double_0 drop +double_0))) box)))
				(cond
				((and cell (elem-get cell +square_off)))
				;nothing of it lost, its look while whole, its leaves not asked for
				((elem-get fm +flat_look)
					(each (lambda (part)
							(bind '(key insts mesh) part)
							(unless mesh (elem-set part +look_mesh (setq mesh (mesh_of :nil insts vertex))))
							(push out (list (shape key) mesh :t box drop when_at whole)))
						(elem-get fm +flat_look)))
				(:t (each (lambda (key)
						(defq k (!))
						(when (elem-get dirty k)
							(elem-set meshes k (mesh_of (elem-get meshes k) (wreck-drawn (elem-get (elem-get det +det_runs) k) (elem-get det +det_shown) (elem-get (elem-get det +det_bufs) k)) vertex))
							(elem-set dirty k :nil))
						(if (defq m (elem-get meshes k)) (push out (list (shape key) m :t box drop when_at whole))))
					keys)
				(when (elem-get fm +flat_dirty)
					(each (lambda (f) (unless f (elem-set fl (!) (wreck-floor det (elem-get masses d) (!))))) fl)
					(elem-set fm +flat_mesh (mesh_of (elem-get fm +flat_mesh) (apply (const cat) fl) vertex))
					(elem-set fm +flat_dirty :nil))
				(if (elem-get fm +flat_mesh) (push out (list (shape (elem-get keys (elem-get fm +flat_key))) (elem-get fm +flat_mesh) :t box drop when_at whole)))))
				;all of it crushed, never drawn again
				(and isle (empty? (elem-get isle +isle_bands)) (elem-set det +det_isle :done)))
				(task-slice))
			(get :details this))
		;the rubble's, each buffer made again as it changes
		(. (get :rubble this) :each (lambda (key parts)
			(each (lambda (c)
					(when (elem-get c +pile_dirty)
						(elem-set c +pile_mesh (mesh_of (elem-get c +pile_mesh) (elem-get c +pile_insts) vertex))
						(elem-set c +pile_dirty :nil))
					(if (elem-get c +pile_mesh) (push out (list (shape key) (elem-get c +pile_mesh) :t (elem-get c +pile_box) :nil :near))))
				parts)))
		;the clumps', each its own meshes, as far down as it has fallen,
		;(wreck-clump); those of one landed let go of
		(each (# (when render (. render :unmesh %0) (. in_use :erase %0))) (get :unmeshed this))
		(def this :unmeshed (list))
		(each (lambda (clump)
				(bind '(dy & & & & parts (lo hi) &ignore) clump)
				(defq fell (doubles +double_0 dy +double_0) box (list (nums-sub lo fell) (nums-sub hi fell)))
				(each (lambda (part)
						(unless (elem-get part +clumped_mesh) (elem-set part +clumped_mesh (mesh_of :nil (elem-get part +clumped_insts) vertex)))
						(if (elem-get part +clumped_mesh) (push out (list (shape (elem-get part +clumped_key)) (elem-get part +clumped_mesh) :t box dy))))
					parts))
			(get :clumps this))
		;what moves and shakes, its leaves placed as it now is, carried
		(defq order (list) now (get :now this) shaken (list) jolts (doubles)
			carry (lambda (things jolts)
				(defq at 0)
				(while (< (setq at (wreck-carry (get :places mover) (get :spins mover) recs things at order jolts)) (length things))
					;one new among them, its leaves not asked for yet
					(wreck-groups this (elem-get recs (elem-get things at))))))
		(carry (get :moving this) :nil)
		(each (lambda ((thing until))
				(when (eql (elem-get (elem-get recs thing) +rec_state) :shake)
					(defq k (* +shake_most (max +double_0 (/ (- until now) +shake_for))))
					(push shaken thing)
					(push jolts (rnd-between (neg k) k) (rnd-between (neg k) k) (rnd-between (neg k) k))))
			(get :shakes this))
		(carry shaken jolts)
		;those of what came from each other wreck first, apart,
		;(:take_loose), each then left with none, then its own
		(defq from_out (get :batches_from this)
			sent (lambda (cell to)
				(when (nempty? (defq insts (elem-get cell +carried_insts)))
					(push to (list (shape (elem-get cell +carried_key)) insts :t :nil))
					;the next frame's its own, as big as this one's was
					(elem-set cell +carried_insts (cap (length insts) (floats))))))
		(. from_out :empty)
		(. (get :carried_from this) :each (lambda (from cells)
			(defq to (list))
			(. cells :each (lambda (& cell) (sent cell to)))
			(if (nempty? to) (. from_out :insert from to))))
		(each (# (sent %0 out)) order)
		(def this :batches out)
		this)

	(defmethod :draws (vals pvals pics files own_files &optional seen wide from whole_pvals)
		; (. wreck :draws vals pvals pics files own_files [seen wide from whole_pvals]) -> draws
		;this frame's batches as draws of the render, (:batches), each its
		;mesh and its instances, a mesh's number or carried, the leaves with
		;the shaders of files, the app's own batches of own_files; only those whose box
		;(seen lo hi) says is seen, if it is given, and those of no box; the
		;leaves in a box each their morph, (:morph); for a wide map of
		;the light if wide, what is far off as all of it is; and of what it
		;has taken from other wrecks, (:take_loose), only that from one, if
		;said, else none of it; the masses that have lost nothing with
		;whole_pvals in place of pvals, if given
		(defq out (list))
		(each (lambda ((mesh inst leaf box &optional drop at whole))
			(defq vals (if (and drop (> drop +double_0)) (cat vals (list (list 'drop drop))) vals))
				(and (nql at (if wide :near :wide)) (or (not seen) (not box) (seen (first box) (second box)))
					(push out (list (list mesh inst)
						(if (and (eql leaf :t) box (> (defq m (. this :morph box)) +double_0)) (cat vals (list (list 'morph m))) vals)
						(if (and whole whole_pvals) whole_pvals pvals) pics (if leaf files own_files)))))
			(if from (ifn (. (get :batches_from this) :find from) '()) (get :batches this)))
		out)

	(defmethod :dusted ()
		; (. wreck :dusted) -> ((at size vel leafy box glass) ...)
		;the parts gone since this was last asked, for the app to show in
		;its particles, (wreck-puff): where each was, how big, how fast it
		;went, if leaves, a whole's box, (dims turn), else :nil, and if a
		;window's pane burst
		(defq out (get :dusted this))
		(def this :dusted (list))
		out)

	(defmethod :crashed ()
		; (. wreck :crashed) -> :nil | (count at)
		;the things that met what they fell on or into, a jolt over
		;+crash_jolt, since this was last asked, (:step), how many and the
		;middle of where they met it
		(when (> (defq n (get :crashes this)) 0)
			(defq at (nums-scale (get :crash_at this) (/ +double_1 (n2d n))))
			(def this :crashes 0 :crash_at (doubles +double_0 +double_0 +double_0))
			(list n at)))

	)

;module
;and for an app's own class, made over Wreck, what it does with what is its
;own as the library does with its parts
(export-symbols '(*wreck_joins* wreck-levels wreck-spin-pull wreck-groups wreck-joins wreck-joined-cells wreck-joined
	wreck-break wreck-celled wreck-gone wreck-hand wreck-kick wreck-pulverise? wreck-rec wreck-turned-aim
	wreck-wake wreck-tree-break))
(export-classes '(Wreck))
(env-pop)
