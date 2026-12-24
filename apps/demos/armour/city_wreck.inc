;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour's city as what can be wrecked, lib/wreck/wreck.inc: the class
; Wreck given the city's ground, and its trees and lamps.
;
; A tree, trees.inc, stands fixed, its trunk and its crown each a box a
; shot meets, (:plant). Blasted or walked into it is felled, (:fell): its
; stump left standing as the app draws it, (:felled), the rest a part of
; Armour's own rung, +rung_city_tree, (:break_own), falling away from
; what felled it, or near a blast torn apart, its trunk and each clump of
; its crown a piece of its own, as one fallen breaks when it lands or is
; struck again. A clump meets only the ground, the buildings and the
; trees standing, not another clump nor the trunk, so they lie together
; as the crown fell, each on the ground; one blasted is green dust,
; (:dusted). A missile's blast makes dust of all it reaches,
; (tree-felled-dust).
;
; The walker breaks what it treads on, (:crush), and meets what stands,
; (:crash). What has come to rest far from it is let go of, the grit it
; leaves the app's, (:tidy) (:swept), and what is far off drawn as it is
; seen far off, (:morph). A fire burns on rubble, (:kindle), as long as it is there,
; (:burning). The city's ground is made in tiles as a building is made
; live, round it, (:made), the rest a piece a step, (:stepping), and a
; plinth under each mass standing on it, from the ground to its foot.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/wreck/wreck.inc")
(import "./trees.inc")

;a tree's and a crown's types, the wreck's own after the library's, and
;its rung; what a tree standing is kept as when rubble lies on it,
;(:fixed_key); a tree felled: its stump how high, how fast its top is
;pushed and how fast it is turned over, its body how wide of its crown's
;top clump, and how far round it the ground is made; a standing crown's
;box, a share of its clumps' reach each way, from its middle; a tree's
;pieces torn apart by a blast are heavy, not bricks: thrown out so much as
;fast, their up and down as fast, up no faster than so much
(bits +type_city +type_size
	(bit tree leafy))
(enums +rung_city +rung_size
	(enum tree))
;a tree felled, each of its pieces, (tree-felled-specs): its shape's key,
;its instance, where its middle is, its size and its kind
(enums +spec 0
	(enum key inst mid dims kind))
;a part of a tree standing, (:plant): its shape, which of its tile's
;instances of that it is, and the instance
(enums +tree_part 0
	(enum key at inst))
(defq +key_trees 0x1000000
	+stump_high (n2d 0.6) +fell_push +double_2 +fell_turn (n2d 0.9) +crown_body (n2d 0.5) +tree_land (n2d 40)
	+crown_hold (n2d 0.38) +tree_throw (n2d 0.4) +tree_up +double_3
	;how far from the walker a leaf at rest is let go of, in view, till the
	;app says, (:sweep), where it is a few pixels, out of view half as far,
	;so what is thrown aside is not missed as the walker turns, a section
	;at rest as many times as far, how many at most at a time, (:tidy),
	;each the most, out of view nearer and fewer as (:effects) says; how
	;much wider than the view it is taken to be, and how far out of its
	;sides it is still in it, as big as a leaf; how many of those at rest
	;are looked at a time; for how long the ways it faced are kept, and how
	;often one is
	+tidy_far (n2d 160) +tidy_section +double_2 +tidy_wider (n2d 1.5) +tidy_edge +double_4
	+tidy_most 4 +tidy_look 64 +seen_for +double_3 +seen_every (n2d 0.75)
	;how big a thing is at least for a fire to burn on it, (:kindle)
	+kindle_least +double_1/2
	;the ground round a building made live, how far, how far each of its
	;tiles reaches over its neighbours, how far up it is, as much as what
	;rests on it sinks in, and how deep it is, (:made)
	+ground_half (n2d 120) +ground_soon (n2d 25) +ground_seam (n2d 0.05) +ground_up (n2d 0.01)
	+ground_deep +double_5 +sunk_up (n2d 0.3)
	;the share of the way to where the buildings round are drawn in full
	;the morph of a mass's leaves begins and ends, (city-morph)
	+morph_from (n2d 0.6) +morph_to (n2d 0.95))

;module
(env-push)

(defun city-box-mesh ()
	; (city-box-mesh) -> floats
	;a box a unit across about its middle, box_vertex.shader's: each corner
	;where it is, 1, its normal, where it is across its face and the ways
	;across and up it
	(defq out (list) h +double_1/2 x (const (doubles +double_1 +double_0 +double_0))
		y (const (doubles +double_0 +double_1 +double_0)) z (const (doubles +double_0 +double_0 +double_1))
		corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			(defq ps (map (lambda (ab)
					(cat (nums-add (nums-scale n h) (nums-add (nums-scale u (- (first ab) h)) (nums-scale v (- (second ab) h))))
						(const (doubles +double_1)) n ab u v)) corners))
			(each (lambda (i) (push out (elem-get ps i)))
				(if (> (vec-dot (vec-cross-3d u v) n) +double_0) '(0 1 2 0 2 3) '(0 2 1 0 3 2))))
		(list (list z x y) (list (nums-scale z +double_-1) x y) (list x z y) (list (nums-scale x +double_-1) z y)
			(list y x z) (list (nums-scale y +double_-1) x z)))
	(nums-convert (apply (const cat) out) (floats)))

(defun tree-kick (v)
	; (tree-kick v) -> doubles
	;a piece of a tree thrown at v, (wreck-kick), as heavy as it is: out
	;+tree_throw as fast, up and down as fast, up no faster than +tree_up
	(defq out (nums-scale v +tree_throw))
	(elem-set out 1 (min (second v) +tree_up))
	out)

(defun tree-piece? (rec)
	; (tree-piece? rec) -> :t | :nil
	;is a thing of a tree, a piece of one torn apart or one fallen whole:
	;its record's second field (:felled ...), where a building's has its
	;slot or a part of it
	(and (list? (defq of (elem-get rec +rec_slot))) (nempty? of) (eql (first of) :felled)))

(defun tree-pieces (this p q o v specs blast)
	; (tree-pieces this p q o v specs blast)
	;pieces of a tree, each (key insts mid dims kind), its instances as it
	;stood about o, now at p turned q, moving v: each a part, +rung_leaf,
	;thrown, the faster if near a blast, as heavy as it is, (tree-kick); a
	;clump of its crown leafy, meeting only the ground, the buildings and
	;the trees standing
	(defq world (get :world this))
	(each (lambda ((key insts mid dims kind))
			(defq at (nums-add p (quat-vec3-rot q (nums-sub mid o))) half (nums-scale dims (* +double_1/2 +shrink))
				leafy (. this :leafy? kind)
				piece (. world :add :part at (list :box (first half) (second half) (third half))
					:type (if leafy +type_city_leafy +type_part) :mask (if leafy (const (bit-mask +type_ground +type_whole +type_city_tree)) -1)
					:spin (cat +still_spin q) :mass (* (first dims) (second dims) (third dims) +density) :spin_top +tumble_most)
				rec (list +rung_leaf (list :felled) :nil -1 0 dims kind :new :nil :nil :nil +double_0
					(wreck-celled this (list (list key insts))) mid))
			(wreck-rec this piece rec)
			(wreck-wake this piece rec (tree-kick (wreck-kick this v at blast)) (nums-scale (rnd-way) (rnd-between +double_0 +break_turn))))
		specs))

(defun tree-felled-specs (this parts)
	; (tree-felled-specs this parts) -> ((key insts mid dims kind) ...)
	;a tree's pieces above its stump, of its instances as it stood, its
	;trunk first: the trunk cut at the stump's top, each clump of its crown;
	;or a lamp's, its post, its arm and its head, gone dark
	(defq trunk (nums-convert (elem-get (first parts) +tree_part_inst) (doubles)) at (slice trunk +inst_at_first (const (inc +inst_at_last))) size (slice trunk +inst_dims_first (const (inc +inst_dims_last)))
		low (+ (second at) +tree_sink +stump_high) top (+ (second at) (second size)))
	(elem-set trunk +inst_y low) (elem-set trunk +inst_sy (- top low))
	(cat (list (list "trunk" (nums-convert trunk (floats))
			(doubles (+ (first at) (* (first size) +double_1/2)) (* (+ low top) +double_1/2) (+ (third at) (* (third size) +double_1/2)))
			(doubles (first size) (- top low) (third size)) (elem-get trunk +inst_kind)))
		(map! (lambda (part)
				(enum-bind +tree_part part key inst)
				(defq d (nums-convert inst (doubles)) q (wreck-inst-turn d)
					dims (slice d +inst_dims_first (const (inc +inst_dims_last))) kind (elem-get d +inst_kind) inst (nums-convert d (floats)))
				(when (/= kind (defq down (. this :felled_kind kind)))
					(setq kind down)
					(elem-set inst +inst_kind (n2f kind)))
				(list key inst (nums-add (slice d +inst_at_first (const (inc +inst_at_last))) (quat-vec3-rot q (nums-scale dims +double_1/2))) dims kind))
			(list parts) 1)))

(defun tree-drawn (specs)
	; (tree-drawn specs) -> ((key insts) ...)
	;a tree's pieces, (tree-felled-specs), as they are drawn, each shape
	;all of it that there is
	(map (lambda (key) (list key (apply (const cat) (map (# (elem-get %0 +spec_inst)) (filter (# (eql (first %0) key)) specs)))))
		(reduce (# (if (find (first %1) %0) %0 (push %0 (first %1)))) specs (list))))

(defun tree-felled-dust (this p q o v specs)
	; (tree-felled-dust this p q o v specs)
	;a tree's or a lamp's pieces, as (tree-pieces) has them, all dust: each
	;clump of a crown a puff of green, its trunk or a lamp's post one all
	;along it
	(each (lambda (spec)
			(enum-bind +spec spec mid dims kind)
			(defq leafy (. this :leafy? kind))
			(push (get :dusted this) (list (nums-add p (quat-vec3-rot q (nums-sub mid o))) (reduce max dims) (cat v) leafy
				(unless leafy (list dims q)) :nil)))
		specs))

(defun tree-felled-break (this thing rec blast)
	; (tree-felled-break this thing rec blast)
	;a tree fallen broken, its trunk and each clump of its crown a piece, or
	;by a missile's blast dust
	(defq mover (. (get :world this) :mover) p (cat (. mover :place thing))
		q (. mover :turned thing) v (cat (. mover :vel thing)))
	(wreck-gone this thing rec)
	(if (wreck-pulverise? this blast)
		(tree-felled-dust this p q (elem-get rec +rec_origin) v (second (elem-get rec +rec_slot)))
		(tree-pieces this p q (elem-get rec +rec_origin) v (second (elem-get rec +rec_slot)) blast)))

(defun tree-fell (this id from way blast)
	; (tree-fell this id from way blast)
	;tree id felled from a place: its stump left for the app, (:felled),
	;the ground round made, and the rest falling over away from it, along
	;way if given, else from the place, or torn apart if a blast is near,
	;or all dust if a missile's reaches it
	(defq world (get :world this))
	(bind '(parts bodies) (. (get :trees this) :find id))
	;what lay on it asked again what holds it
	(wreck-hand this (- -1 +key_trees id))
	(. world :unfix (cat "tree " (str id)))
	(each (# (. (get :tree_bodies this) :erase %0)) bodies)
	(. (get :trees this) :erase id)
	(push (get :felled this) id)
	(defq specs (tree-felled-specs this parts) trunk (first specs) mid (elem-get trunk +spec_mid) x (first mid) z (third mid)
		low (- (second mid) (* (second (elem-get trunk +spec_dims)) +double_1/2)) lamp (. this :pole? (elem-get trunk +spec_kind)))
	(. this :land (- x +tree_land) (- z +tree_land) (+ x +tree_land) (+ z +tree_land))
	(cond
		((wreck-pulverise? this blast)
			(tree-felled-dust this mid (quat-unity) mid (const (doubles +double_0 +double_0 +double_0)) specs))
		((and blast (< (vec-length (doubles (- x (first from)) (- z (third from)))) (* (get :blast_reach this) +blast_break)))
			;its leaves blown off in green dust
			(each! (lambda (spec)
					(enum-bind +spec spec mid dims kind)
					(if (. this :leafy? kind)
						(push (get :dusted this) (list mid (reduce max dims) (const (doubles +double_0 +double_0 +double_0)) :t :nil :nil))))
				(list specs) 1)
			(tree-pieces this mid (quat-unity) mid (const (doubles +double_0 +double_0 +double_0)) specs blast))
		;a lamp falling as its post, twice as wide, a tree as the middle of
		;its crown's first clump, its biggest, up to its top
		(:t (defq crown (second specs)
				top (if lamp (+ (second mid) (* (second (elem-get trunk +spec_dims)) +double_1/2))
					(reduce! (# (max %0 (+ (second (elem-get %1 +spec_mid)) (* (second (elem-get %1 +spec_dims)) +double_1/2)))) (list specs) low 1 -1))
				w (* (first (elem-get (if lamp trunk crown) +spec_dims)) (if lamp +double_2 +crown_body)) dims (doubles w (- top low) w)
				o (doubles x (* (+ low top) +double_1/2) z) half (nums-scale dims (* +double_1/2 +shrink))
				off (ifn way (doubles (- x (first from)) +double_0 (- z (third from))))
				off (if (> (vec-length off) +double_0) (vec-norm (doubles (first off) +double_0 (third off)))
					(const (doubles +double_1 +double_0 +double_0)))
				thing (. world :add :part o (list :box (first half) (second half) (third half)) :type +type_part
					:spin (cat +still_spin (quat-unity)) :mass (* w w (- top low) +density) :spin_top +tumble_most)
				rec (list +rung_city_tree (list :felled specs) :nil -1 0 dims (elem-get trunk +spec_kind) :new :nil :nil :nil +double_0
					(wreck-celled this (tree-drawn specs)) o))
			(wreck-rec this thing rec)
			(wreck-wake this thing rec (nums-scale off +fell_push)
				(nums-scale (vec-cross-3d (const (doubles +double_0 +double_1 +double_0)) off) +fell_turn)))))

(defun city-sweep (this thing rec)
	; (city-sweep this thing rec)
	;a thing at rest swept away, where it lay and how big kept for the app,
	;(:swept), the grit it leaves
	(defq p (. (. (get :world this) :mover) :place thing))
	(push (get :swept this) (list (first p) (third p) (reduce max (elem-get rec +rec_dims))))
	(wreck-gone this thing rec))

(defun city-seen? (this p &optional way)
	; (city-seen? this p [way]) -> :t | :nil
	;is a place in the walker's view across, a little wider, (:tidy), or
	;would it be if it faced way
	(defq way (ifn way (get :tidy_way this)) dx (- (first p) (get :tidy_x this)) dz (- (third p) (get :tidy_z this))
		ahead (+ (* dx (first way)) (* dz (second way))))
	(and (> ahead (const (neg +tidy_edge)))
		(<= (abs (- (* dx (second way)) (* dz (first way)))) (+ (* ahead (get :tidy_spread this) +tidy_wider) +tidy_edge))))

(defun city-seen-since? (this p)
	; (city-seen-since? this p) -> :t | :nil
	;is a place in the walker's view, or was it any time in the last
	;+seen_for, by the ways it has faced, so what falls as the walker
	;glances away is still falling as it looks back
	(or (city-seen? this p) (some (# (city-seen? this p (second %0))) (get :tidy_ways this))))

(defun city-far? (this thing rec)
	; (city-far? this thing rec) -> :t | :nil
	;is a leaf or a section further from the walker than one at rest is
	;kept, a section the further, nearer if it is out of the walker's view
	;across, (:tidy) (:effects), (city-seen?)
	(defq p (. (. (get :world this) :mover) :place thing))
	(> (/ (vec-length (doubles (- (first p) (get :tidy_x this)) (- (third p) (get :tidy_z this))))
			(if (= (elem-get rec +rec_rung) +rung_leaf) +double_1 +tidy_section))
		(if (city-seen? this p) (get :tidy_far this) (get :tidy_behind this))))

(defun city-morph (this box)
	; (city-morph this box) -> double
	;how far the leaves in a box are brought to what they are far off,
	;live.shader's (leaf-morphed), by how far across from the walker it
	;is: 0 till +morph_from of the way to where the buildings round are
	;drawn in full, (:sweep), to 1 at +morph_to
	(bind '(lo hi) box)
	(defq x (get :tidy_x this) z (get :tidy_z this) far (get :tidy_far this)
		dx (max +double_0 (- (first lo) x) (- x (first hi))) dz (max +double_0 (- (third lo) z) (- z (third hi))))
	(max +double_0 (min +double_1 (/ (- (sqrt (+ (* dx dx) (* dz dz))) (* far +morph_from)) (* far (- +morph_to +morph_from))))))

(defun land-tile (this ax az bx bz off)
	; (land-tile this ax az bx bz off)
	;a tile of the ground of the world from ax az to bx bz, a box, its top
	;off above the ground and tilted as the ground is at its corners,
	;(:height), so what slides over it rests on the ground as it is
	;drawn, neither in it nor off it
	(defq h00 (. this :height ax az) h10 (. this :height bx az)
		h01 (. this :height ax bz) h11 (. this :height bx bz)
		up (vec-norm (doubles (/ (- (+ h00 h01) (+ h10 h11)) (* +double_2 (- bx ax))) +double_1
			(/ (- (+ h00 h10) (+ h01 h11)) (* +double_2 (- bz az)))))
		top (doubles (* (+ ax bx) +double_1/2) (+ (* (+ h00 h10 h01 h11) +double_1/4) off +ground_up) (* (+ az bz) +double_1/2)))
	(. (get :world this) :fix :ground :ground (nums-sub top (nums-scale up +ground_deep))
		(list :box (+ (* (- bx ax) +double_1/2) +ground_seam) +ground_deep (+ (* (- bz az) +double_1/2) +ground_seam))
		:turn (quat-between (const (doubles +double_0 +double_1 +double_0)) up) :type +type_ground))

(defun land-tiles (this xs zs x0 z0 x1 z1 off)
	; (land-tiles this xs zs x0 z0 x1 z1 off)
	;the ground of the world from x0 z0 to x1 z1, off above it, in tiles
	;cut at the xs and zs within it, (land-tile), each a face of the
	;ground as it is drawn, corner to corner
	(defq cx (filter (# (and (>= %0 x0) (<= %0 x1))) xs) cz (filter (# (and (>= %0 z0) (<= %0 z1))) zs))
	(each (lambda (az bz)
			(each (# (land-tile this %0 az %1 bz off)) (slice cx 0 -2) (rest cx)))
		(slice cz 0 -2) (rest cz)))

(defun city-land-rim (this bi bj x0 z0 x3 z3 xs zs)
	; (city-land-rim this bi bj x0 z0 x3 z3 xs zs)
	;the rim of the city outside a block at its edge, (city-rim), in the
	;world: the outer half of the road at the ground, its pavement a kerb up,
	;those across x out to the corners
	(defq end (const (dec +blocks)) west (= bi 0) east (= bi end)
		xs (cat (list (neg +rim_out) (neg +rim_kerb)) xs (list +rim_kerb +rim_out))
		zs (cat (list (neg +rim_out) (neg +rim_kerb)) zs (list +rim_kerb +rim_out)))
	(when west
		(land-tiles this xs zs (neg +rim_kerb) z0 x0 z3 +double_0)
		(land-tiles this xs zs (neg +rim_out) z0 (neg +rim_kerb) z3 +kerb))
	(when east
		(land-tiles this xs zs x3 z0 +rim_kerb z3 +double_0)
		(land-tiles this xs zs +rim_kerb z0 +rim_out z3 +kerb))
	(defq from (if west (neg +rim_out) x0) to (if east +rim_out x3))
	(when (= bj 0)
		(land-tiles this xs zs from (neg +rim_kerb) to z0 +double_0)
		(land-tiles this xs zs from (neg +rim_out) to (neg +rim_kerb) +kerb))
	(when (= bj end)
		(land-tiles this xs zs from z3 to +rim_kerb +double_0)
		(land-tiles this xs zs from +rim_kerb to +rim_out +kerb)))

(defun city-land-block (this plan bi bj)
	; (city-land-block this plan bi bj)
	;block bi bj's ground in the world, as city.inc draws it: half of each
	;road round it and its junctions' quarters at the ground, and all
	;inside its kerbs, its pavement and its own ground, a kerb up
	(bind '(lanes_x lanes_z &ignore) plan)
	(bind '(x0 z0) (city-block-at bi bj))
	(defq x3 (+ x0 +block) z3 (+ z0 +block)
		lw (elem-get lanes_x bi) le (elem-get lanes_x (inc bi)) ln (elem-get lanes_z bj) ls (elem-get lanes_z (inc bj))
		x1 (+ x0 (city-half-road lw)) x2 (- x3 (city-half-road le))
		z1 (+ z0 (city-half-road ln)) z2 (- z3 (city-half-road ls))
		xs (city-cuts x0 lw le) zs (city-cuts z0 ln ls))
	(land-tiles this xs zs x0 z0 x1 z3 +double_0)
	(land-tiles this xs zs x2 z0 x3 z3 +double_0)
	(land-tiles this xs zs x1 z0 x2 z1 +double_0)
	(land-tiles this xs zs x1 z2 x2 z3 +double_0)
	(land-tiles this xs zs x1 z1 x2 z2 +kerb)
	(if (or (= bi 0) (= bj 0) (= bi (dec +blocks)) (= bj (dec +blocks))) (city-land-rim this bi bj x0 z0 x3 z3 xs zs)))

(defclass City-wreck (plan render box_files ids &optional vertex shape) (Wreck render ids vertex shape)
	; (City-wreck plan render box_files ids [vertex shape]) -> wreck
	;the buildings of a plan made live, (Wreck), and which of its blocks'
	;ground is in the world yet; a box, a plinth, of box_files, its mesh
	;the first of ids
	(def this :box_files box_files :mesh ids :plan plan :ground_blocks (fill (nums) (* +blocks +blocks) 0) :kind_plain +kind_trim
		;the trees standing, each its instances and bodies, (:plant), each
		;body's tree, and those felled since the app last asked, (:felled);
		;a tree fixed, holding what lies on it, a crown's clump loose
		:trees (Fmap 101) :tree_bodies (Fmap 101) :felled (list)
		:fixed_types (const (bit-mask +type_ground +type_whole +type_city_tree)) :loose_types (const (bit-mask +type_part +type_city_leafy))
		;the loose at rest to be let go of when the walker is far, (:tidy),
		;and those swept since the app last asked, (:swept); how far, as
		;(:sweep) and (:effects) say; where the walker is, the way it faces
		;and the ways it faced of late, and how wide its view
		:loose (list) :swept (list) :tidy_far +tidy_far :tidy_behind (* +tidy_far +double_1/2) :tidy_near +double_1
		:tidy_most +tidy_most :tidy_at 0 :tidy_x +double_0 :tidy_z +double_0 :tidy_way (doubles +double_0 +double_-1)
		:tidy_spread +double_1 :tidy_ways (list)
		;the plinths, and their batch, (inst), its instances a mesh of the
		;render's by its number, or a floats with none, :nil to be made
		;again; the ground still to make round what was made live of late
		:plinths (list) :standing :nil :old_standing :nil :lands (list))
	(. (get :world this) :boxes :part :tree +bounce +grind +up_way +up_bias +up_most)
	(. (get :world this) :boxes :part :plinth +bounce +grind +up_way +up_bias +up_most)
	(when render
		(. render :mesh ids (city-box-mesh) (first box_files))
		(. (get :meshes this) :insert ids))

	(defmethod :height (x z) (city-height (get :plan this) x z))

	(defmethod :steep () +wave_steep)

	(defmethod :foot (x0 z0 x1 z1) (foot-of (get :plan this) x0 z0 x1 z1))

	(defmethod :top (m) (mass-top m))

	(defmethod :whole_boxes (m)
		;a shed's its walls, up to its eaves, and its roof's two slopes, each
		;as deep as its ridge is high, so its gables are closed,
		;(trim-gable), not a box up to the ridge, metres over its eaves
		(bind '(x0 z0 x1 z1 y0 y1 kind &ignore) m)
		(cond
			((/= kind +kind_shed) (.super this :whole_boxes m))
			(:t (defq along_x (>= (- x1 x0) (- z1 z0)) y0 (- y0 +double_1) rise (- (mass-top m) y1)
					hx (* (- x1 x0) +double_1/2) hz (* (- z1 z0) +double_1/2) half (min hx hz) long (max hx hz)
					lean (atan (/ rise half)) deep (* rise (cos lean) +double_1/2) slope (* (vec-length (doubles half rise)) +double_1/2)
					axis (if along_x (const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_1)))
					up (* rise +double_1/2) mid (doubles (+ x0 hx) (+ y1 up) (+ z0 hz)))
				(cat (list (list (doubles (+ x0 hx) (* (+ y0 y1) +double_1/2) (+ z0 hz)) (doubles hx (* (- y1 y0) +double_1/2) hz) :nil y1))
					(map (lambda (s)
							;out half way from the ridge to an eave, down from the slope by half
							;its depth
							(defq turn (quat-axis-angle axis (if along_x (* s lean) (* s (neg lean)))) n (quat-vec3-rot turn (const (doubles +double_0 +double_1 +double_0)))
								out (* s half +double_1/2))
							(list (nums-sub (nums-add mid (if along_x (doubles +double_0 +double_0 out) (doubles out +double_0 +double_0))) (nums-scale n deep))
								(if along_x (doubles long deep slope) (doubles slope deep long)) turn))
						(list +double_-1 +double_1))))))

	(defmethod :leafy? (kind) (tree-leafy? kind))

	(defmethod :pole? (kind) (= kind +kind_post))

	(defmethod :leaf_verts (key) (leaf-corners key))

	(defmethod :apart? (rec)
		;a bay of a shed's roof, its sloped sheets metres over its ceiling's
		;slabs
		(defq slot (elem-get rec +rec_slot))
		(and (= (elem-get rec +rec_rung) +rung_floor)
			(defq keys (elem-get (elem-get (get :details this) (elem-get slot +slot_det)) +det_keys))
			(some (lambda ((k & &)) (if (leaf-corners (elem-get keys k)) :t)) (partition (elem-get slot +slot_at) 3))))

	(defmethod :felled_kind (kind) (if (= kind +kind_head) +kind_head_dark kind))

	(defmethod :fixed_key (o)
		;a building whole, or a tree standing, (wreck-fixed-key)
		(cond
			((.super this :fixed_key o))
			((defq got (. (get :tree_bodies this) :find o)) (- -1 +key_trees got))))

	(defmethod :break_own (thing rec blast)
		;a tree fallen, rung +rung_city_tree, broken, (tree-felled-break)
		(tree-felled-break this thing rec blast)
		this)

	(defmethod :blast_own (at reach)
		;the trees a blast reaches felled, or dust, after, so the pieces of
		;one torn are not blasted again
		(. this :fell at reach :nil at)
		this)

	(defmethod :blown (rec kick)
		;a tree's thrown as heavy as it is, (tree-kick), so a piece of one, a
		;crown's clump or a trunk, or one fallen whole, is thrown again as it
		;was first, never as a brick
		(if (tree-piece? rec) (tree-kick kick) kick))

	(defmethod :aim (from way far &optional past no_trees)
		;through the trees and posts standing if no_trees, a shot in flight
		;that was not aimed at one, whose trunk and crown are boxes round them
		(.super this :aim from way far past (if no_trees +type_city_tree 0)))

	(defmethod :effects (near most)
		; (. wreck :effects near most) -> wreck
		;how much of its effects: how near the debris at rest out of the
		;walker's view is let go of, a share of the furthest, 1 as far, and
		;how many at most at a time, (:tidy); in view always as far, so none
		;is seen to go
		(def this :tidy_near near :tidy_most most :tidy_behind (* (get :tidy_far this) +double_1/2 near))
		this)

	(defmethod :look ()
		;the walker's place, and as far as one at rest is kept, in view or
		;out of it, the nearer, (city-far?)
		(list (get :tidy_x this) (get :tidy_z this) (min (get :tidy_far this) (get :tidy_behind this)) +tidy_section))

	(defmethod :look_at? (thing rec p air)
		;far from the walker let go of as it moves, as it would be as it came
		;to rest: out of its view a while, or in it once it has landed, never
		;seen to go in the air
		(and (city-far? this thing rec)
			(or (not (city-seen-since? this p))
				(and (> (- (second (. (. (get :world this) :mover) :vel thing)) (elem-get (elem-get rec +rec_track) +track_vy)) air)
					(city-seen? this p)))))

	(defmethod :far? (thing rec) (city-far? this thing rec))

	(defmethod :let_go (thing rec)
		;swept, the grit it leaves the app's, (city-sweep)
		(city-sweep this thing rec)
		this)

	(defmethod :rested (thing rec small)
		;a leaf or a section at rest, let go of when the walker is far; what
		;is bigger kept, the ruin
		(if small (push (get :loose this) thing))
		this)

	(defmethod :seen? (p) (city-seen? this p))

	(defmethod :morph (box) (city-morph this box))

	(defmethod :crash (at r)
		; (. wreck :crash at r) -> :nil | :t | (b n id)
		;what standing a ball at a place meets: a building whole, (b n id),
		;else :t for a part still held in its cells; what has fallen or come
		;to rest, rubble, :nil, passed through
		(defq world (get :world this) recs (get :recs this) wholes (get :whole_bodies this) got :nil)
		(each (lambda ((thing &ignore)) (setq got (. wholes :find thing)))
			(. world :near at r (const (bit-mask +type_whole))))
		(unless got
			(each (lambda ((thing &ignore))
					(and (defq rec (elem-get recs thing)) (elem-get rec +rec_mass) (setq got :t)))
				(. world :near at r (const (bit-mask +type_part)))))
		got)

	(defmethod :crush (at r)
		; (. wreck :crush at r) -> count
		;what is underfoot crushed: each part a ball at a place meets that
		;no longer stands in its building, rubble, broken a rung down where
		;it is, a piece to dust, (wreck-break); what stands left to (:crash).
		;How many
		(defq world (get :world this) recs (get :recs this) n 0)
		(each (lambda ((thing &ignore))
				(when (and (< thing (length recs)) (defq rec (elem-get recs thing))
						(nql (elem-get rec +rec_state) :gone) (not (elem-get rec +rec_mass)))
					(wreck-break this thing at)
					(++ n)))
			(. world :near at r (get :loose_types this)))
		n)

	(defmethod :sweep (far)
		; (. wreck :sweep far) -> wreck
		;how far from the walker the debris at rest in its view is let go
		;of, as far as the app draws the buildings round in full, and out
		;of view half as far, nearer as (:effects) says
		(def this :tidy_far far :tidy_behind (* far +double_1/2 (get :tidy_near this)))
		this)

	(defmethod :tidy (x z way spread)
		; (. wreck :tidy x z way spread) -> count
		;the loose at rest let go of, so many at most, as if blasted to
		;nothing, and what lay on them woken: a leaf or a section further
		;than so far from the walker at x z, as (:effects) says, nearer if
		;it is out of its view across, way the doubles x z it faces, spread
		;its view's either side at a distance of 1, (city-far?); those that
		;have moved since they came to rest no longer looked at. Only so many looked at a call, the
		;next so many the next, round them all, so the time it takes does
		;not grow with them: one far as it comes to rest is let go of then,
		;(:step), so these are those the walker has left. How many
		(def this :tidy_x x :tidy_z z :tidy_way way :tidy_spread spread)
		;the ways it faced of late, one every +seen_every, (city-seen-since?)
		(defq now (get :now this) ways (get :tidy_ways this))
		(if (or (empty? ways) (>= (- now (first (last ways))) +seen_every))
			(def this :tidy_ways (push (filter (# (< (- now (first %0)) +seen_for)) ways) (list now way))))
		(defq recs (get :recs this) gone 0 most (get :tidy_most this) loose (get :loose this)
			n (length loose) at (min (get :tidy_at this) n) end (min n (+ at +tidy_look))
			kept (filter! (lambda (thing)
				(defq rec (elem-get recs thing))
				(cond
					((nql (elem-get rec +rec_state) :still) :nil)
					((>= gone most))
					((city-far? this thing rec) (city-sweep this thing rec) (++ gone) :nil)
					(:t)))
			loose at end))
		(def this :loose (cat (slice loose 0 at) kept (slice loose end n))
			:tidy_at (if (< end n) (+ at (length kept)) 0))
		gone)

	(defmethod :swept ()
		; (. wreck :swept) -> ((x z size) ...)
		;the things at rest swept away since this was last asked, (:tidy),
		;where each lay and how big it was
		(defq out (get :swept this))
		(def this :swept (list))
		out)

	(defmethod :kindle (at r n)
		; (. wreck :kindle at r n) -> ((at key) ...)
		;what a fire may burn on near a place, rubble, moving or at rest,
		;not of leaves nor too small, at most n, spread through what there
		;is: each where it is and the key to ask by, (:burning)
		(defq recs (get :recs this) mover (. (get :world this) :mover)
			got (filter (lambda ((thing &ignore))
					(and (< thing (length recs)) (defq rec (elem-get recs thing)) (within (elem-get rec +rec_rung) +rung_small) (not (elem-get rec +rec_mass))
						(find (elem-get rec +rec_state) '(:moving :still :shake)) (not (. this :leafy? (elem-get rec +rec_kind)))
						(> (reduce max (elem-get rec +rec_dims)) +kindle_least)))
				(. (get :world this) :near at r +type_part))
			all (length got) n (min n all))
		(if (= n 0) (list)
			(map! (lambda ()
					(defq thing (first (elem-get got (/ (* (!) all) n))))
					(list (cat (. mover :place thing)) (list thing (elem-get recs thing))))
				'() 0 n)))

	(defmethod :burning (key)
		; (. wreck :burning key) -> :nil | (at rests)
		;where what a fire is on is now, its key (:kindle)'s, and if it is
		;at rest, :nil if it is gone, or falling as one with what it lay on
		(bind '(thing rec) key)
		(and (eql (elem-get (get :recs this) thing) rec) (find (elem-get rec +rec_state) '(:moving :still :shake))
			(list (cat (. (. (get :world this) :mover) :place thing)) (nql (elem-get rec +rec_state) :moving))))

	(defmethod :plant (id parts)
		; (. wreck :plant id parts) -> wreck
		;a tree standing, fixed, its instances, its trunk first, each (key at
		;inst): its trunk's box and its crown's, which a shot
		;meets and a blast and the walker fell, (:fell)
		(defq world (get :world this) group (cat "tree " (str id)) lo :nil hi :nil)
		(each! (lambda (part)
				(defq d (nums-convert (elem-get part +tree_part_inst) (doubles)) at (slice d +inst_at_first (const (inc +inst_at_last))) dims (slice d +inst_dims_first (const (inc +inst_dims_last))) r (* (reduce max dims) +double_1/2)
					c (nums-add at (quat-vec3-rot (wreck-inst-turn d) (nums-scale dims +double_1/2)))
					a (nums-sub c (doubles r r r)) b (nums-add c (doubles r r r)))
				(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
			(list parts) 1)
		(defq trunk (nums-convert (elem-get (first parts) +tree_part_inst) (doubles)) at (slice trunk +inst_at_first (const (inc +inst_at_last))) size (slice trunk +inst_dims_first (const (inc +inst_dims_last)))
			bodies (list (. world :fix group :tree (nums-add at (nums-scale size +double_1/2))
					(list :box (* (first size) +double_1/2) (* (second size) +double_1/2) (* (third size) +double_1/2)) :type +type_city_tree)
				(. world :fix group :tree (nums-scale (nums-add lo hi) +double_1/2)
					(list :box (* (- (first hi) (first lo)) +crown_hold) (* (- (second hi) (second lo)) +crown_hold)
						(* (- (third hi) (third lo)) +crown_hold)) :type +type_city_tree)))
		(each (# (. (get :tree_bodies this) :insert %0 id)) bodies)
		(. (get :trees this) :insert id (list parts bodies))
		this)

	(defmethod :posts (at r)
		; (. wreck :posts at r) -> ((x z) ...)
		;where the trunks of the trees and the posts of the street lamps
		;standing about a place are, no further off than r, what is over
		;them, crown or arm, gone under
		(defq ids (list) bodies (get :tree_bodies this) trees (get :trees this) out (list))
		(each (lambda ((body &ignore)) (and (defq id (. bodies :find body)) (not (find id ids)) (push ids id)))
			(. (get :world this) :near at r +type_city_tree))
		(each (lambda (id)
				(enum-bind +inst (elem-get (first (first (. trees :find id))) +tree_part_inst) x z sx sz)
				(push out (list (+ (n2d x) (* (n2d sx) +double_1/2)) (+ (n2d z) (* (n2d sz) +double_1/2)))))
			ids)
		out)

	(defmethod :fell (at r &optional way blast)
		; (. wreck :fell at r [way blast]) -> count
		;the trees a ball at a place meets felled, (tree-fell), away along
		;way if given, else from the place; how many
		(defq ids (list) bodies (get :tree_bodies this))
		(each (lambda ((body &ignore)) (and (defq id (. bodies :find body)) (not (find id ids)) (push ids id)))
			(. (get :world this) :near at r +type_city_tree))
		(each (# (tree-fell this %0 at way blast)) ids)
		(length ids))

	(defmethod :felled ()
		; (. wreck :felled) -> (id ...)
		;the trees felled since this was last asked, for the app to leave
		;their stumps
		(defq out (get :felled this))
		(def this :felled (list))
		out)

	(defmethod :made (ms)
		;a building made live, ms its masses: the ground round it, (:land),
		;what is thrown out past the last of that gone, +lost under, and each
		;mass's plinth that stands on the ground, from the ground to its foot
		(defq world (get :world this) id (elem-get (first ms) +box_id)
			x0 (reduce min (map (# (elem-get %0 +box_x0)) ms)) z0 (reduce min (map (# (elem-get %0 +box_z0)) ms))
			x1 (reduce max (map (# (elem-get %0 +box_x1)) ms)) z1 (reduce max (map (# (elem-get %0 +box_z1)) ms))
			foot (. this :foot x0 z0 x1 z1) top (+ foot +sunk_up))
		(def this :ground top)
		(defq cx (* (+ x0 x1) +double_1/2) cz (* (+ z0 z1) +double_1/2))
		;the ground it falls on now, the rest of what it may be thrown over a
		;piece a step, (:step)
		(. this :land (- x0 +ground_soon) (- z0 +ground_soon) (+ x1 +ground_soon) (+ z1 +ground_soon))
		(push (get :lands this) (list (- cx +ground_half) (- cz +ground_half) (+ cx +ground_half) (+ cz +ground_half)))
		(each (lambda (m)
				(bind '(mx0 mz0 mx1 mz1 y0 &ignore) m)
				(when (and (get :floor this) (< (- y0 top) +plinth_near))
					(defq dims (doubles (- mx1 mx0) (- y0 foot) (- mz1 mz0))
						mid (doubles (* (+ mx0 mx1) +double_1/2) (* (+ y0 foot) +double_1/2) (* (+ mz0 mz1) +double_1/2)))
					(. world :fix id :plinth mid (list :box (* (first dims) +double_1/2) (* (second dims) +double_1/2) (* (third dims) +double_1/2))
						:type +type_ground)
					(push (get :plinths this) (nums-convert (cat mid (doubles id +double_0 +double_0 +double_0 +double_1)
						dims (doubles (get :kind_plain this) mx0 foot +double_0 +double_0)) (floats)))))
			ms)
		this)

	(defmethod :stepping ()
		;a piece of the ground round what was made live of late, (:made)
		(when (defq land (last (get :lands this)))
			(bind '(x0 z0 x1 z1) land)
			(unless (. this :land x0 z0 x1 z1 1) (pop (get :lands this))))
		this)

	(defmethod :batches ()
		;the plinths' batch the first of them, made the once, (:made), and
		;the rest, (Wreck)
		(unless (get :standing this)
			(def this :standing (list (. this :mesh_of (first (get :old_standing this))
				(if (nempty? (get :plinths this)) (apply (const cat) (get :plinths this)) (floats)) (first (get :box_files this)))))
			(def this :old_standing (get :standing this))
			;the box round the plinths, each its middle and its size
			(defq lo :nil hi :nil)
			(each (lambda (f)
					(defq d (nums-convert f (doubles)) m (slice d 0 3) e (nums-scale (slice d 8 11) +double_1/2)
						a (nums-sub m e) b (nums-add m e))
					(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
				(get :plinths this))
			(def this :plinths_box (if lo (list lo hi))))
		(.super this :batches)
		(if (first (get :standing this))
			(def this :batches (cat (list (list (get :mesh this) (first (get :standing this)) :nil (get :plinths_box this))) (get :batches this))))
		this)

	(defmethod :land (x0 z0 x1 z1 &optional most)
		;the blocks from x0 z0 to x1 z1, each not yet made,
		;(city-land-block); kept for good, of all the buildings; no more
		;than most of them if said, :t if it made as many
		(defq made (get :ground_blocks this)
			bi0 (max 0 (n2i (floor (/ (+ x0 +city_half) +block)))) bi1 (min (dec +blocks) (n2i (floor (/ (+ x1 +city_half) +block))))
			bj (max 0 (n2i (floor (/ (+ z0 +city_half) +block)))) bj1 (min (dec +blocks) (n2i (floor (/ (+ z1 +city_half) +block)))))
		(setq most (ifn most (* +blocks +blocks)))
		(while (and (<= bj bj1) (> most 0))
			(defq bi bi0)
			(while (and (<= bi bi1) (> most 0))
				(when (= (elem-get made (defq k (+ bi (* bj +blocks)))) 0)
					(elem-set made k 1) (-- most)
					(city-land-block this (get :plan this) bi bj))
				(++ bi))
			(++ bj))
		(= most 0))
	)

;module
(export-classes '(City-wreck))
(env-pop)
