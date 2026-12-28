;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A level of a WAD baked into what the GPU draws: the one mesh of all its
; walls, floors and ceilings, a picture of every texture and flat it uses,
; and the palette's maps to darker, so a shader draws it as the game had
; it, each pixel an index of the palette, made darker by how lit its
; sector is and how far off it is.
;
; The world's x is the map's x, its y the height, its z the map's y the
; other way, so what goes round counter clockwise on the map does seen
; from above. A unit is the map's.
;
; A floor or a ceiling is a subsector's: the cell of its leaf of the bsp,
; lib/math/bsp.inc, cut again by each of its segs, the side its sector is
; on, a convex polygon, a fan of triangles. A wall is a line's: each side's
; sector against the other's, a middle where there is none behind, a lower
; where the floor behind is higher, an upper where its ceiling is lower,
; and a middle seen through, a grate, where one is given; its texture
; placed along the line and up it as the line's flags peg it.
;
; The atlas is the one picture of all of them, each a box of it. A
; picture's column is a row of the atlas, so a wall's texture lies on its
; side, its u down and its v across, and a run of a column is one copy into
; a row; a flat's rows are its columns, so a flat lies as a floor has it. A
; pixel is 0xff, where there is one, 0xff or 0, and its index: alpha,
; green and blue. A vertex has where in its box it is, uv, which goes on
; past it, the box repeated, (bake-vertex).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./wad.inc")
(import "./things.inc")
(import "./movers.inc")
(import "./kinds.inc")
(import "lib/math/bsp.inc")
(import "lib/math/triangulate.inc")
(import "lib/consts/numbers.inc")

;the floats of a vertex, (bake-vertex), level_vertex.shader's attributes
(enums +bake_vert 0
	(enum x y z u v box_x box_y box_w box_h light kind anim dim effect scroll))

;module
(env-push)

;a picture's box of the atlas, count how many are in it, one after
;another, of one that takes turns
(enums +atlas_place 0
	(enum x y w h count))

;how much less or more lit a wall is that runs along x or along y, as the
;game drew them
(defq +bake_contrast 16
	;the widest the atlas is made, and how much of the area of its square
	;its pictures may fill before it is made wider, of ten
	+bake_atlas_least 512 +bake_atlas_most 4096 +bake_atlas_fill 7
	;the flat of the sky, a side with no texture, and the box of the
	;map, more than it ever reaches
	+bake_sky_flat "F_SKY1" +bake_no_texture "-" +bake_far (n2d 32768)
	;the thing a player starts at, and a light's most
	+bake_start_thing 1 +bake_light_most 255
	;what a vertex carries for its kind, kinds.inc, a surface or the sky
	+bake_surface (n2d +vertex_kind_surface) +bake_sky (n2d +vertex_kind_sky)
	;welding the cells, (bake-weld): how near two corners are the one, the
	;squares of the grid they are found by, the offsets round a place
	;looked in, how near an edge a corner is on it, how near a whole number
	;one is, and a square's x and y made one number
	+bake_weld_snap (n2d 1.5) +bake_weld_cell (n2d 64) +bake_weld_round (doubles (n2d -64) +double_0 (n2d 64))
	+bake_weld_near (n2d 1.5) +bake_weld_whole (n2d 0.001) +bake_weld_half 1048576 +bake_weld_span 4194304
	;how far round a thing that stands about may be, things.inc, one
	;further a thing that moves
	+bake_stands 16
	;how much less than its cells a sector's triangles may cover, a part
	;of them and twice an area, (bake-sector-flats)
	+bake_flat_short (n2d 0.02) +bake_flat_least (n2d 256)
	;the flats and walls that are each of so many pictures in turn, the
	;first and the last of them, a flat's of F_START to F_END and a wall's
	;of TEXTURE1 and TEXTURE2, as the game has them
	+bake_anims ''((:flat "NUKAGE1" "NUKAGE3") (:flat "FWATER1" "FWATER4") (:flat "SWATER1" "SWATER4")
		(:flat "LAVA1" "LAVA4") (:flat "BLOOD1" "BLOOD3") (:flat "RROCK05" "RROCK08")
		(:flat "SLIME01" "SLIME04") (:flat "SLIME05" "SLIME08") (:flat "SLIME09" "SLIME12")
		(:wall "BLODGR1" "BLODGR4") (:wall "SLADRIP1" "SLADRIP3") (:wall "BLODRIP1" "BLODRIP4")
		(:wall "FIREWALA" "FIREWALL") (:wall "GSTFONT1" "GSTFONT3") (:wall "FIRELAV3" "FIRELAVA")
		(:wall "FIREMAG1" "FIREMAG3") (:wall "FIREBLU1" "FIREBLU2") (:wall "ROCKRED1" "ROCKRED3")
		(:wall "BFALL1" "BFALL4") (:wall "SFALL1" "SFALL4") (:wall "WFALL1" "WFALL4")
		(:wall "DBRAIN1" "DBRAIN4"))
	;the special of a line whose texture slides along it, to the left as
	;seen, and how fast, the map's units a second
	+bake_slides 48 +bake_slide (n2d 35)
	;how a sector's light goes, kinds.inc, by its special
	+bake_effects (pmap 1 +effect_flicker 2 +effect_quick 3 +effect_slow 4 +effect_quick
		8 +effect_glow 12 +effect_slow 13 +effect_quick 17 +effect_flicker))

(defq +bake_light_scale (/ +double_1 (n2d +bake_light_most)))

(defun bake-sky-name (level_name)
	; (bake-sky-name level_name) -> str
	;the sky of a level: E1 to E4 of the first game, SKY1 to SKY4, MAP01
	;to 11 of the second SKY1, to 20 SKY2, the rest SKY3
	(cond
		((starts-with "E" level_name) (cat "SKY" (slice level_name 1 2)))
		((<= (defq n (str-to-num (slice level_name 3 -1))) 11) "SKY1")
		((<= n 20) "SKY2")
		("SKY3")))

(defun bake-anims (wad)
	; (bake-anims wad) -> Fmap
	;of each picture that is one of a turn of them, its key, a flat's "F:"
	;and its name, to (group frames), group the key of the one picture of
	;them all, "A:" and its first's key, and frames their keys in turn
	(defq out (Fmap 31) flats (wad-order wad "F_START" "F_END") walls (wad-texture-names wad))
	(each (lambda ((kind from to))
			(defq names (if (eql kind :flat) flats walls) a (find from names) b (find to names))
			(when (and a b (< a b))
				(defq keys (map! (# (if (eql kind :flat) (cat "F:" %0) %0)) (list names) a (inc b))
					group (list (cat "A:" (first keys)) keys))
				(each (# (. out :insert %0 group)) keys)))
		+bake_anims)
	out)

(defun bake-group (pics)
	; (bake-group pics) -> picture
	;pictures of one size as the one, their columns one after another
	(bind '(w h &ignore) (first pics))
	(list (* w (length pics)) h 0 0
		(apply (const cat) (map (# (elem-get %0 +picdef_cols)) pics))
		(apply (const cat) (map (# (elem-get %0 +picdef_masks)) pics))))

(defun bake-alias (places anims)
	; (bake-alias places anims) -> places
	;each picture of a turn given the box of its first, and how many: its
	;group's box of the atlas is them all, one after another down it
	(. anims :each (lambda (key (group keys))
		(when (defq place (. places :find group))
			(bind '(x y w h) place)
			(. places :insert key (list x y w (/ h (length keys)) (length keys))))))
	places)

(defun bake-picture (wad textures flats key)
	; (bake-picture wad textures flats key) -> :nil | picture
	;a picture by its key, a flat's "F:" and its name, of the WAD's
	;textures and flats, :nil if it has none of that name
	(defq name (if (starts-with "F:" key) (slice key 2 -1) key))
	(if (starts-with "F:" key)
		(if (defq lump (. flats :find name)) (wad-flat (wad-lump wad lump)))
		(if (defq tex (. textures :find name)) (wad-texture wad tex))))

(defun bake-switch (name)
	; (bake-switch name) -> :nil | str
	;the other picture of a switch, SW1 to SW2 and back, :nil if not one
	(and (str? name) (> (length name) 3)
		(cond
			((starts-with "SW1" name) (cat "SW2" (slice name 3 -1)))
			((starts-with "SW2" name) (cat "SW1" (slice name 3 -1))))))

(defun bake-pictures (wad level sky anims)
	; (bake-pictures wad level sky anims) -> Fmap
	;every picture a level uses, by its key, its name, a flat's with "F:"
	;before it: the walls' textures of its sides, and of a switch its
	;other, (bake-switch), the flats of its sectors, and its sky; one of a
	;turn of them, anims, all of the turn as the one picture, its group's
	(defq out (Fmap 101) textures (wad-textures wad) flats (wad-range wad "F_START" "F_END"))
	(each (lambda (key)
			(cond
				((or (eql key +bake_no_texture) (eql key "F:-") (. out :find key)))
				((defq group (. anims :find key))
					(bind '(group keys) group)
					(unless (. out :find group)
						(defq pics (map (# (bake-picture wad textures flats %0)) keys))
						(if (every (const identity) pics) (. out :insert group (bake-group pics)))))
				((defq pic (bake-picture wad textures flats key)) (. out :insert key pic))))
		(cat (reduce (lambda (names side)
				(enum-bind +sidedef side upper lower middle)
				(push names upper lower middle)
				(each (# (if (defq other (bake-switch %0)) (push names other))) (list upper lower middle))
				names)
			(. level :find :sides) (list sky))
			(reduce (lambda (names sector)
				(enum-bind +sectordef sector floor_flat ceiling_flat)
				(push names (cat "F:" floor_flat) (cat "F:" ceiling_flat)))
			(. level :find :sectors) (list))))
	out)

(defun bake-pack (pictures)
	; (bake-pack pictures) -> (width height places)
	;the atlas's size and each picture's box in it, places an Fmap of name
	;to (x y w h) of the atlas, a picture of w columns of h a box h wide
	;and w high: in shelves, the highest first, each as high as its first
	(defq order (list) area 0)
	(. pictures :each (lambda (name pic)
		(enum-bind +picdef pic w h)
		(push order (list name w h))
		(setq area (+ area (* w h)))))
	(setq order (sort order (lambda (a b) (- (second b) (second a)))))
	(defq width +bake_atlas_least)
	(while (and (< width +bake_atlas_most) (> (* area 10) (* width width +bake_atlas_fill)))
		(setq width (* width 2)))
	(defq x 0 y 0 shelf 0 places (Fmap 101))
	(each (lambda ((name w h))
			(when (> (+ x h) width) (setq x 0 y (+ y shelf) shelf 0))
			(if (= shelf 0) (setq shelf w))
			(. places :insert name (list x y h w))
			(setq x (+ x h)))
		order)
	(list width (+ y shelf) places))

(defun bake-row (pieces width)
	; (bake-row pieces width) -> str
	;a row of the atlas of the pieces put in it, each (x bytes), noughts
	;between
	(defq out (string-stream (str-alloc width)) at 0)
	(each (lambda ((x bytes))
			(if (> x at) (write-blk out (pad "" (- x at) "\x00")))
			(write-blk out bytes)
			(setq at (+ x (length bytes))))
		(sort pieces (lambda (a b) (- (first a) (first b)))))
	(if (< at width) (write-blk out (pad "" (- width at) "\x00")))
	(str out))

(defun bake-pixels (indexes masks alpha)
	; (bake-pixels indexes masks alpha) -> str
	;a row's pixels of its bytes of indexes and of masks, 0xff000000 in
	;each of alpha
	(defq n (* (length indexes) 4)
		v (nums-add (nums-add-scaled (nums-convert (push (bytes) indexes) (nums))
			(nums-convert (push (bytes) masks) (nums)) 256) alpha))
	(obj-set (str-alloc n) +str_data n (nums-convert v (ints))))

(defun bake-atlas (pictures pack)
	; (bake-atlas pictures pack) -> str
	;the atlas's pixels, its rows one after another, each pixel 4 bytes
	(bind '(width height places) pack)
	(defq idx_rows (map! (const list) '() 0 height) mask_rows (map! (const list) '() 0 height)
		alpha (fill (nums) width 0xff000000) out (string-stream (str-alloc (* width height 4))))
	(. places :each (lambda (name (x y &ignore))
		;a picture of a turn has the box of its group, which is laid in
		(when (defq pic (. pictures :find name))
			(enum-bind +picdef pic cols masks)
			(each (lambda (col mask)
					(push (elem-get idx_rows (+ y (!))) (list x col))
					(push (elem-get mask_rows (+ y (!))) (list x mask)))
				cols masks))))
	(each (lambda (idx mask)
			(write-blk out (bake-pixels (bake-row idx width) (bake-row mask width) alpha)))
		idx_rows mask_rows)
	(str out))

(defun bake-colormap (palette colormap)
	; (bake-colormap palette colormap) -> str
	;the maps of the palette as a picture, 256 across, a map a row, each
	;pixel the colour its index is made, 34 rows
	(defq n (length colormap)
		v (apply (const nums) (map (# (elem-get palette (code %0))) colormap)))
	(obj-set (str-alloc (* n 4)) +str_data (* n 4) (nums-convert v (ints))))

(defun bake-vertex (out x y z u v place look kind &optional slide)
	; (bake-vertex out x y z u v place look kind [slide]) -> out
	;a vertex, of the world, the map's x and y and a height z, all
	;doubles: where it is, its uv in its box, the box (x y w h) of the
	;atlas, how lit, its kind, a surface or the sky, how many pictures its
	;box is of in turn, how dark it goes and how, and how fast its texture
	;slides along it, a wall's, 0 if not said; look is (lit dark how) of
	;(bake-look), place (x y w h [count])
	(bind '(px py pw ph &optional pn) place)
	(bind '(lit dark how) look)
	(push out x z (neg y) u v (n2d px) (n2d py) (n2d pw) (n2d ph) lit kind
		(n2d (ifn pn 1)) dark how (ifn slide +double_0)))

(defun bake-light (light)
	; (bake-light light) -> double
	(* (n2d (max 0 (min +bake_light_most light))) +bake_light_scale))

(defun bake-look (look)
	; (bake-look (light dark how)) -> doubles
	;a sector's light, the darkest it goes, each 0 to 1, and how, an
	;+effect, (bake-looks)
	(bind '(light dark how) look)
	(doubles (bake-light light) (bake-light dark) (n2d how)))

(defun bake-looks (level)
	; (bake-looks level) -> ((light dark how) ...)
	;of each sector its light, and how it goes dark, by its special: the
	;darkest of the sectors round it, or none if none is darker for a
	;blink, +bake_effects
	(bind '(lines sides sectors) (gather level :lines :sides :sectors))
	(defq darks (apply (const nums) (map (# (elem-get %0 +sectordef_light)) sectors)))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left)))
			(when (and (< right (length sides)) (< left (length sides)))
				(defq a (elem-get (elem-get sides right) +sidedef_sector) b (elem-get (elem-get sides left) +sidedef_sector))
				(elem-set darks a (min (elem-get darks a) (elem-get (elem-get sectors b) +sectordef_light)))
				(elem-set darks b (min (elem-get darks b) (elem-get (elem-get sectors a) +sectordef_light)))))
		'() 0 (/ (length lines) +linedef_size))
	(map (lambda (sector dark)
			(defq light (elem-get sector +sectordef_light)
				how (ifn (pfind +bake_effects (elem-get sector +sectordef_special)) +effect_none))
			(list light (cond ((= how +effect_none) light) ((and (within how +effect_blink) (= dark light)) 0) (dark)) how))
		sectors darks))

(defun bake-wall (out ax ay bx by z0 z1 top xoff yoff place look slide)
	; (bake-wall out ax ay bx by z0 z1 top xoff yoff place look slide) -> out
	;a wall from a to b, seen from its right, from z0 up to z1, its
	;texture's top at the height top: two triangles, counter clockwise as
	;seen, each corner's uv its texture's v across and its u down
	(when (and place (< z0 z1))
		(defq len (sqrt (+ (* (- bx ax) (- bx ax)) (* (- by ay) (- by ay))))
			u0 (n2d xoff) u1 (+ u0 len) v0 (n2d (+ (- top z0) yoff)) v1 (n2d (+ (- top z1) yoff))
			lz0 (n2d z0) lz1 (n2d z1) lit (bake-look look))
		(bake-vertex out ax ay lz0 v0 u0 place lit +bake_surface slide)
		(bake-vertex out bx by lz0 v0 u1 place lit +bake_surface slide)
		(bake-vertex out bx by lz1 v1 u1 place lit +bake_surface slide)
		(bake-vertex out ax ay lz0 v0 u0 place lit +bake_surface slide)
		(bake-vertex out bx by lz1 v1 u1 place lit +bake_surface slide)
		(bake-vertex out ax ay lz1 v1 u0 place lit +bake_surface slide))
	out)

(defun bake-side (out ax ay bx by flags special side front back places sky_place look)
	; (bake-side out ax ay bx by flags special side front back places sky_place look) -> out
	;the walls of a side of a line, a to b, front its sector and back the
	;other's or :nil, look its front's light, (bake-looks); a line of
	;special +bake_slides its texture sliding along it
	(bind '(xoff yoff upper lower middle &ignore) side)
	(enum-bind +sectordef front floor ceiling ceiling_flat)
	(bind '(light dark how) look)
	;the walls that run along x are darker, along y lighter
	(defq contrast (cond ((= ay by) (neg +bake_contrast)) ((= ax bx) +bake_contrast) (0))
		light (list (+ light contrast) (+ dark contrast) how)
		slide (if (= special +bake_slides) +bake_slide +double_0))
	(defq lower_unpegged (bits? flags +lineflag_lower_unpegged)
		upper_unpegged (bits? flags +lineflag_upper_unpegged))
	(ifn back
		(when (defq place (. places :find middle))
			(bake-wall out ax ay bx by floor ceiling
				(if lower_unpegged (+ floor (elem-get place +atlas_place_w)) ceiling) xoff yoff place light slide))
		(defq back_floor (elem-get back +sectordef_floor) back_ceiling (elem-get back +sectordef_ceiling)
			back_ceiling_flat (elem-get back +sectordef_ceiling_flat))
		(and (> back_floor floor) (defq place (. places :find lower))
			(bake-wall out ax ay bx by floor back_floor
				(if lower_unpegged ceiling back_floor) xoff yoff place light slide))
		(and (< back_ceiling ceiling) (defq place (. places :find upper))
			(nand (eql ceiling_flat +bake_sky_flat) (eql back_ceiling_flat +bake_sky_flat))
			(bake-wall out ax ay bx by back_ceiling ceiling
				(if upper_unpegged ceiling (+ back_ceiling (elem-get place +atlas_place_w))) xoff yoff place light slide))
		(when (defq place (. places :find middle))
			(defq lo (max floor back_floor) hi (min ceiling back_ceiling)
				top (if lower_unpegged (+ lo (elem-get place +atlas_place_w)) hi))
			(bake-wall out ax ay bx by (max lo (- top (elem-get place +atlas_place_w))) (min hi top)
				top xoff yoff place light slide)))
	out)

(defun bake-walls (out level places sky_place moving pick)
	; (bake-walls out level places sky_place moving pick) -> out
	;the walls of every line, each side of it there is: of pick :still
	;those of no sector that moves, of :moving those of one that does, by
	;moving, of each sector 1 if it may move, and those of a switch, as its
	;picture changes
	(bind '(lines sides sectors corners looks) (gather level :lines :sides :sectors :corners :looks))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2)))
				flags (elem-get lines (+ at +linedef_flags)) special (elem-get lines (+ at +linedef_special))
				right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left))
				ax (elem-get corners v1) ay (elem-get corners (inc v1))
				bx (elem-get corners v2) by (elem-get corners (inc v2))
				front (if (< right (length sides)) (elem-get sides right))
				back (if (< left (length sides)) (elem-get sides left))
				front_sector (if front (elem-get sectors (elem-get front +sidedef_sector)))
				back_sector (if back (elem-get sectors (elem-get back +sidedef_sector)))
				moves (or (and front (/= 0 (elem-get moving (elem-get front +sidedef_sector)))) (and back (/= 0 (elem-get moving (elem-get back +sidedef_sector))))
					(and front (some! (const bake-switch) (list front) :nil +sidedef_upper (inc +sidedef_middle)) :t)))
			(when (eql moves (eql pick :moving))
				(if front (bake-side out ax ay bx by flags special front front_sector back_sector places sky_place
					(elem-get looks (elem-get front +sidedef_sector))))
				(if back (bake-side out bx by ax ay flags special back back_sector front_sector places sky_place
					(elem-get looks (elem-get back +sidedef_sector))))))
		'() 0 (/ (length lines) +linedef_size))
	out)

(defun bake-leaf-sectors (level)
	; (bake-leaf-sectors level) -> nums
	;the sector of each leaf, of the side of the line of its first seg
	(bind '(lines sides segs leaves) (gather level :lines :sides :segs :leaves))
	(apply (const nums) (map! (lambda ()
			(defq seg (* +segdef_size (elem-get leaves (+ (* (!) +leafdef_size) +leafdef_first))) line (* +linedef_size (elem-get segs (+ seg +segdef_line))))
			(elem-get (elem-get sides (elem-get lines (+ line +linedef_right (elem-get segs (+ seg +segdef_side))))) +sidedef_sector))
		'() 0 (/ (length leaves) +leafdef_size))))

(defun bake-area (poly)
	; (bake-area poly) -> double
	;twice the area of a polygon of corners x y, counter clockwise above 0
	(defq n (/ (length poly) 2) sum +double_0)
	(each! (lambda ()
			(defq i (* (!) 2) j (* (% (inc (!)) n) 2))
			(setq sum (+ sum (- (* (elem-get poly i) (elem-get poly (inc j)))
				(* (elem-get poly j) (elem-get poly (inc i)))))))
		'() 0 n)
	sum)

(defun bake-cells (level)
	; (bake-cells level) -> (doubles ...)
	;the floor of every subsector, its leaf's cell cut by each of its segs,
	;the side its sector is on, a convex polygon counter clockwise, x y.
	;A seg's ends where the node builder split a line are rounded to whole
	;units, so the way between two near ends of a short one, stretched
	;across a cell, may shave a sliver off it no cell has, a crack the sky
	;shows through; and the line it is of may be the way its node cut,
	;or not. So it is cut along both, the seg's own way and its line's,
	;through the line's corners, of its left side the other way, and the
	;cut that leaves the more of it kept: a sliver too much lies under a
	;floor beside it, one too little is a crack
	(bind '(segs leaves corners lines bsp) (gather level :segs :leaves :corners :lines :bsp))
	(map (lambda (cell)
			(defq leaf (* (!) +leafdef_size) count (elem-get leaves (+ leaf +leafdef_count)) first_seg (elem-get leaves (+ leaf +leafdef_first)))
			(each! (lambda ()
					(defq s (* (!) +segdef_size) a (* 2 (elem-get segs (+ s +segdef_v1))) b (* 2 (elem-get segs (+ s +segdef_v2)))
						at (* +linedef_size (elem-get segs (+ s +segdef_line))) v1 (* 2 (elem-get lines (+ at +linedef_v1))) v2 (* 2 (elem-get lines (+ at +linedef_v2))))
					(if (= (elem-get segs (+ s +segdef_side)) 1) (defq v v1 v1 v2 v2 v))
					(defq ax (elem-get corners a) ay (elem-get corners (inc a))
						lx (elem-get corners v1) ly (elem-get corners (inc v1))
						by_seg (bsp-cut cell ax ay (- (elem-get corners b) ax) (- (elem-get corners (inc b)) ay))
						by_line (bsp-cut cell lx ly (- (elem-get corners v2) lx) (- (elem-get corners (inc v2)) ly)))
					(setq cell (if (> (bake-area by_line) (bake-area by_seg)) by_line by_seg)))
				'() first_seg (+ first_seg count))
			cell)
		(bsp-cells bsp (list (neg +bake_far) (neg +bake_far) +bake_far +bake_far))))

(defun bake-weld-key (x y step)
	; (bake-weld-key x y step) -> num
	;the square of a grid of step a place is in, as one number
	(+ (* (+ (n2i (floor (/ x step))) +bake_weld_half) +bake_weld_span) (+ (n2i (floor (/ y step))) +bake_weld_half)))

(defun bake-weld-whole? (x)
	; (bake-weld-whole? x) -> :t | :nil
	;a whole number of the map's units, as the WAD's own corners are
	(< (abs (- x (floor (+ x +double_1/2)))) +bake_weld_whole))

(defun bake-weld-find (grid x y far)
	; (bake-weld-find grid x y far) -> :nil | doubles
	;a corner of the grid within far of a place, if any
	(defq best :nil)
	(each (lambda (ox)
			(each (lambda (oy)
					(each (lambda (p)
							(and (not best) (< (abs (- (first p) x)) far) (< (abs (- (second p) y)) far) (setq best p)))
						(ifn (. grid :find (bake-weld-key (+ x ox) (+ y oy) +bake_weld_cell)) '())))
				+bake_weld_round))
		+bake_weld_round)
	best)

(defun bake-weld (cells)
	; (bake-weld cells) -> (doubles ...)
	;the cells, (bake-cells), made to meet with no crack between. Each is
	;cut by its own lines, the tree's exact and its segs' through corners
	;the node builder made whole numbers, so a corner of one may be a unit
	;off a neighbour's of the same place, or along a neighbour's edge, not
	;a corner of it: a sliver or a hairline the GPU leaves open. Corners
	;within +bake_weld_snap of each other made the one, the WAD's own whole
	;ones first so floors stay to their walls; into each edge each corner
	;of any cell within +bake_weld_near of it put, in order along it; and a
	;corner the same as the one before let go of. So neighbours share
	;their corners, exactly
	(defq same (Fmap 1009) grid (Fmap 1009) wholes (list) others (list))
	(each (lambda (cell)
			(each! (lambda ()
					(defq x (elem-get cell (* 2 (!))) y (elem-get cell (inc (* 2 (!)))))
					(push (if (and (bake-weld-whole? x) (bake-weld-whole? y)) wholes others) (list x y)))
				'() 0 (/ (length cell) 2)))
		cells)
	;the one place of each corner, and each in the grid
	(each (lambda ((x y))
			(defq k (cat (str x) "," (str y)))
			(unless (. same :find k)
				(unless (defq p (bake-weld-find grid x y +bake_weld_snap))
					(setq p (doubles x y))
					(. grid :update (bake-weld-key x y +bake_weld_cell) (# (push (ifn %0 (list)) p))))
				(. same :insert k p)))
		(cat wholes others))
	(map (lambda (cell)
			(defq n (/ (length cell) 2) out (list)
				pts (map! (lambda ()
						(. same :find (cat (str (elem-get cell (* 2 (!)))) "," (str (elem-get cell (inc (* 2 (!))))))))
					'() 0 n))
			(each (lambda (a)
					(defq b (elem-get pts (% (inc (!)) n)) ax (first a) ay (second a)
						dx (- (first b) ax) dy (- (second b) ay) ll (+ (* dx dx) (* dy dy)) on (list) keys (Fset 31))
					(push out a)
					(when (> ll +double_0)
						;the squares of the grid along it, and round each
						(defq len (sqrt ll) steps (inc (n2i (/ len +bake_weld_cell))))
						(each! (lambda ()
								(defq f (/ (n2d (!)) (n2d steps)) sx (+ ax (* dx f)) sy (+ ay (* dy f)))
								(each (lambda (ox)
										(each (lambda (oy)
												(. keys :insert (bake-weld-key (+ sx ox) (+ sy oy) +bake_weld_cell)))
											+bake_weld_round))
									+bake_weld_round))
							'() 0 (inc steps))
						;each corner near the edge, between its ends
						(. keys :each (lambda (k)
							(each (lambda (p)
									(unless (or (eql p a) (eql p b))
										(defq px (- (first p) ax) py (- (second p) ay)
											f (/ (+ (* px dx) (* py dy)) ll))
										(and (> f +double_0) (< f +double_1)
											(< (/ (abs (- (* px dy) (* py dx))) len) +bake_weld_near)
											(push on (list f p)))))
								(ifn (. grid :find k) '()))))
						(each (lambda ((& p)) (push out p))
							(sort on (lambda ((f0 &ignore) (f1 &ignore)) (if (< f0 f1) -1 (if (> f0 f1) 1 0)))))))
				pts)
			;no corner the same as the one before it, round
			(defq flat (doubles))
			(each (lambda (p)
					(unless (eql p (elem-get out (dec (if (= (!) 0) (length out) (!)))))
						(push flat (first p) (second p))))
				out)
			(if (< (length flat) 6) (doubles) flat))
		cells))

(defun bake-key (x y)
	; (bake-key x y) -> num
	;a place of the map, whole numbers, as one number
	(+ (* (+ (n2i x) 65536) 262144) (+ (n2i y) 65536)))

(defun bake-sector-rings (level)
	; (bake-sector-rings level) -> (:nil | (nums ...) ...)
	;of each sector, the rings of the corners round it, outers counter
	;clockwise and holes clockwise, as (tri-rings) takes them, or :nil if
	;they do not close. A line is an edge of the sector its right side is
	;of, corner 1 to 2, and of its left side's, 2 to 1, so the sector is
	;on the right going round, a line of the one sector both sides of
	;none; going round, at a corner more go on from, the one that turns
	;most to the right, round the sector the tightest. Corners at the one
	;place are the one
	(bind '(lines sides sectors corners) (gather level :lines :sides :sectors :corners))
	(defq n (length sectors) edges (map (lambda (&ignore) (list)) sectors) out (list))
	(each! (lambda ()
			(defq at (* (!) +linedef_size) v1 (elem-get lines (+ at +linedef_v1)) v2 (elem-get lines (+ at +linedef_v2))
				right (elem-get lines (+ at +linedef_right)) left (elem-get lines (+ at +linedef_left))
				sr (if (< right (length sides)) (elem-get (elem-get sides right) +sidedef_sector))
				sl (if (< left (length sides)) (elem-get (elem-get sides left) +sidedef_sector)))
			(unless (or (eql sr sl)
					(and (= (elem-get corners (* 2 v1)) (elem-get corners (* 2 v2)))
						(= (elem-get corners (inc (* 2 v1))) (elem-get corners (inc (* 2 v2))))))
				(if sr (push (elem-get edges sr) (list v1 v2)))
				(if sl (push (elem-get edges sl) (list v2 v1)))))
		'() 0 (/ (length lines) +linedef_size))
	(each (lambda (own)
			(defq from (Fmap 31) used (Fset 31) rings (list) whole :t)
			(each (lambda ((a b)) (defq k (bake-key (elem-get corners (* 2 a)) (elem-get corners (inc (* 2 a)))))
					(. from :insert k (cat (ifn (. from :find k) '()) (list (!))))) own)
			(each (lambda (&ignore)
					(unless (. used :find (!))
						(defq start (!) e (!) ring (nums) going :t)
						(while going
							(. used :insert e)
							(bind '(a b) (elem-get own e))
							(push ring a)
							(defq ax (elem-get corners (* 2 a)) ay (elem-get corners (inc (* 2 a)))
								bx (elem-get corners (* 2 b)) by (elem-get corners (inc (* 2 b)))
								way (atan2 (- by ay) (- bx ax)) next :nil least +double_0)
							;on from b, the edge that turns most to the right
							(each (lambda (f)
									(unless (. used :find f)
										(bind '(& c) (elem-get own f))
										(defq turn (- (atan2 (- (elem-get corners (inc (* 2 c))) by) (- (elem-get corners (* 2 c)) bx)) way))
										(while (> turn +double_pi) (setq turn (- turn +double_2pi)))
										(while (<= turn (neg +double_pi)) (setq turn (+ turn +double_2pi)))
										(when (or (not next) (< turn least)) (setq next f least turn))))
								(ifn (. from :find (bake-key bx by)) '()))
							(cond
								((= (bake-key bx by) (bake-key (elem-get corners (* 2 (first ring))) (elem-get corners (inc (* 2 (first ring))))))
									(setq going :nil))
								(next (setq e next))
								((setq going :nil whole :nil))))
						;round the sector clockwise, the outers; turned to go
						;counter clockwise
						(and (>= (length ring) 3) (push rings (reverse ring)))))
				own)
			(push out (and whole (nempty? rings) rings)))
		edges)
	out)

(defun bake-sector-flats (level cells leaf_sectors)
	; (bake-sector-flats level cells leaf_sectors) -> (xs ys (:nil | nums ...))
	;the corners of the map, xs and ys, and of each sector the triangles
	;of its floor, three corners each, counter clockwise from above,
	;(tri-rings) of its rings, (bake-sector-rings): none for a sector of
	;no subsector, as the game drew none; :nil, its subsectors' cells
	;drawn in its place, for one whose rings do not close, or cover less
	;than its cells by more than +bake_flat_short of them, a floor its
	;lines do not go round, a line of it both sides
	(defq corners (. level :find :corners) xs (doubles) ys (doubles)
		cell_area (map (lambda (&ignore) +double_0) (. level :find :sectors)))
	(each! (lambda () (push xs (elem-get corners (* 2 (!)))) (push ys (elem-get corners (inc (* 2 (!))))))
		'() 0 (/ (length corners) 2))
	(each (lambda (cell sector)
			(if (nempty? cell) (elem-set cell_area sector (+ (elem-get cell_area sector) (bake-area cell)))))
		cells leaf_sectors)
	(list xs ys (map (lambda (rings area)
			(cond
				((<= area +double_0) (nums))
				((not rings) :nil)
				(:t (defq tris (tri-rings xs ys rings) got +double_0)
					(each! (lambda () (setq got (+ got (tri-turn xs ys (elem-get tris (* 3 (!)))
						(elem-get tris (inc (* 3 (!)))) (elem-get tris (+ 2 (* 3 (!))))))))
						'() 0 (/ (length tris) 3))
					(if (and (< got area) (> (- area got) (* area +bake_flat_short)) (> (- area got) +bake_flat_least))
						:nil tris))))
		(bake-sector-rings level) cell_area)))

(defun bake-flat-tri (out x0 y0 x1 y1 x2 y2 fz cz fplace cplace lit fsky csky)
	; (bake-flat-tri out x0 y0 x1 y1 x2 y2 fz cz fplace cplace lit fsky csky)
	;a triangle of a floor, counter clockwise from above, and of the
	;ceiling over it, the other way, from below
	(when fplace
		(bake-vertex out x0 y0 fz x0 (neg y0) fplace lit (if fsky +bake_sky +bake_surface))
		(bake-vertex out x1 y1 fz x1 (neg y1) fplace lit (if fsky +bake_sky +bake_surface))
		(bake-vertex out x2 y2 fz x2 (neg y2) fplace lit (if fsky +bake_sky +bake_surface)))
	(when cplace
		(bake-vertex out x0 y0 cz x0 (neg y0) cplace lit (if csky +bake_sky +bake_surface))
		(bake-vertex out x2 y2 cz x2 (neg y2) cplace lit (if csky +bake_sky +bake_surface))
		(bake-vertex out x1 y1 cz x1 (neg y1) cplace lit (if csky +bake_sky +bake_surface))))

(defun bake-flats (out level cells leaf_sectors flats places sky_place moving pick)
	; (bake-flats out level cells leaf_sectors flats places sky_place moving pick) -> out
	;the floor and the ceiling of every sector, of its triangles, flats as
	;(bake-sector-flats) made them, so two sectors meet along their line
	;whole, at its own corners; a sector of none, of the cells of its
	;subsectors, (bake-cells), a fan each: of the sectors pick has, as
	;(bake-walls)
	(bind '(xs ys tris) flats)
	(defq sectors (. level :find :sectors) looks (. level :find :looks))
	(defq look-of (lambda (sector)
		(bind '(floor ceiling floor_flat ceiling_flat &ignore) (elem-get sectors sector))
		(defq fplace (. places :find (cat "F:" floor_flat)) cplace (. places :find (cat "F:" ceiling_flat))
			fsky (eql floor_flat +bake_sky_flat) csky (eql ceiling_flat +bake_sky_flat))
		(list (n2d floor) (n2d ceiling) (if fsky sky_place fplace) (if csky sky_place cplace)
			(bake-look (elem-get looks sector)) fsky csky)))
	(each (lambda (sector_tris moves)
			(when (and sector_tris (eql (/= 0 moves) (eql pick :moving)))
				(bind '(fz cz fplace cplace lit fsky csky) (look-of (!)))
				(each! (lambda ()
						(defq a (elem-get sector_tris (* 3 (!))) b (elem-get sector_tris (inc (* 3 (!))))
							c (elem-get sector_tris (+ 2 (* 3 (!)))))
						(bake-flat-tri out (elem-get xs a) (elem-get ys a) (elem-get xs b) (elem-get ys b)
							(elem-get xs c) (elem-get ys c) fz cz fplace cplace lit fsky csky))
					'() 0 (/ (length sector_tris) 3))))
		tris moving)
	(each (lambda (cell sector)
			(when (and (nempty? cell) (not (elem-get tris sector))
					(eql (/= 0 (elem-get moving sector)) (eql pick :moving)))
				(bind '(fz cz fplace cplace lit fsky csky) (look-of sector))
				(defq x0 (first cell) y0 (second cell))
				(each! (lambda ()
						(defq i (* (!) 2))
						(bake-flat-tri out x0 y0 (elem-get cell i) (elem-get cell (inc i))
							(elem-get cell (+ i 2)) (elem-get cell (+ i 3)) fz cz fplace cplace lit fsky csky))
					'() 1 (dec (/ (length cell) 2)))))
		cells leaf_sectors)
	out)

(defun bake-start (level leaf_sectors)
	; (bake-start level leaf_sectors) -> (x y z angle)
	;where the first player starts, the map's x and y, the floor's height
	;there, and the way it faces, degrees from x round to y; the middle of
	;the map if there is none
	(bind '(things sectors bsp) (gather level :things :sectors :bsp))
	(defq start (some! (lambda ()
			(defq at (* (!) +thingdef_size))
			(if (= (elem-get things (+ at +thingdef_kind)) +bake_start_thing)
				(list (elem-get things (+ at +thingdef_x)) (elem-get things (+ at +thingdef_y)) (elem-get things (+ at +thingdef_angle)))))
		'() :nil 0 (/ (length things) +thingdef_size)))
	(unless start (setq start (list 0 0 0)))
	(bind '(x y angle) start)
	(defq leaf (bsp-leaf bsp (n2d x) (n2d y)))
	(list x y (elem-get (elem-get sectors (elem-get leaf_sectors leaf)) +sectordef_floor) angle))

(defun bake-sprite-names (wad)
	; (bake-sprite-names wad) -> Fmap
	;each frame of each sprite, its 5 letters, to the names of its pictures
	(defq out (Fmap 101))
	(. (wad-range wad "S_START" "S_END") :each (lambda (name lump)
		(when (>= (length name) 6)
			(defq key (slice name 0 5))
			(. out :insert key (push (ifn (. out :find key) (list)) (list name lump))))))
	out)

(defun bake-rotations (names)
	; (bake-rotations names) -> (rotation ...)
	;the 9 ways a frame is seen, 0 every way and 1 to 8 round from its
	;front, each (picture_name lump flip) or :nil: a name of 8 letters has
	;a second way, the picture turned over
	(defq out (map! (lambda () :nil) '() 0 9))
	(each (lambda ((name lump))
			(elem-set out (- (code name 1 5) (ascii-code "0")) (list name lump :nil))
			(if (>= (length name) 8)
				(elem-set out (- (code name 1 7) (ascii-code "0")) (list name lump :t))))
		names)
	out)

(defun bake-turn (names sprite frame radius)
	; (bake-turn names sprite frame radius) -> (key ...)
	;the frames a thing is shown by in turn, each a sprite's 5 letters: one
	;that moves, its first two, standing; one that lies dead, its own; any
	;other all it has from its first, A, B and on while there is the next
	(defq first_key (cat sprite frame))
	(unless (. names :find first_key) (setq first_key (cat sprite "A") frame "A"))
	(cond
		((not (. names :find first_key)) '())
		((nql frame "A") (list first_key))
		((> radius +bake_stands)
			(if (. names :find (defq b (cat sprite "B"))) (list first_key b) (list first_key)))
		(:t (defq out (list first_key) letter (ascii-code "B"))
			(while (. names :find (defq key (cat sprite (char letter 1))))
				(push out key)
				(setq letter (inc letter)))
			out)))

;the sprites of what a shot is: the pistol, its flash, a puff where it
;meets a wall and blood where it meets what moves; the fog where a teleport
;sends the player; the other weapons held and their flashes, weapons.inc;
;and what falling things drop, weapons.inc; every frame of each the WAD has
;what may come of what is in a level, by the sprite there: the kinds of
;what moves that may be made, and the sprites of what else is shown; a
;pain elemental's lost souls, and what the boss brain's eye sends, with
;its cube and the fire it makes them in
(defq +bake_spectre 58)
(defq +bake_spawns ''(("PAIN" (3006) ())
	("BBRN" (3001 3002 58 71 3005 64 66 68 67 69 3003 3006) ("BOSF" "FIRE"))))
(defq +bake_shot_sprites ''("PISG" "PISF" "PUFF" "BLUD" "TFOG" "PUNG" "SHTG" "SHTF" "CHGG" "CHGF"
	"CLIP" "SHOT" "MGUN" "MISG" "MISF" "PLSG" "PLSF" "BFGG" "BFGF" "MISL" "PLSS" "PLSE" "BFS1" "BFE1"
	"SAWG" "SHT2" "BAL1" "BAL2" "BAL7" "APLS" "APBX" "FATB" "FBXP" "MANF"))

(defun bake-frame (wad names frames pictures key)
	; (bake-frame wad names frames pictures key)
	;a frame's rotations in frames, (bake-rotations), and their pictures in
	;pictures, "S:" and the name, if not there already
	(unless (. frames :find key) (. frames :insert key (bake-rotations (. names :find key))))
	(each (lambda (rot)
			(and rot (not (. pictures :find (defq pname (cat "S:" (first rot)))))
				(. pictures :insert pname (wad-picture (wad-lump wad (second rot))))))
		(. frames :find key)))

(defun bake-letters (names sprite)
	; (bake-letters names sprite) -> (key ...)
	;every frame of a sprite, A and on while there is the next
	(defq out (list) letter (ascii-code "A"))
	(while (. names :find (defq key (cat sprite (char letter 1))))
		(push out key)
		(setq letter (inc letter)))
	out)

;the pictures of the status bar, by their lumps, wherever they are: the
;bar, the weapons' box, the large numbers and the percent, the small yellow
;and grey numbers, the faces, five of hurt each looking three ways and one
;dead, and the keys
(defq +bake_hud_lumps ''(
	"STBAR" "STARMS" "STTPRCNT" "STTNUM0" "STTNUM1" "STTNUM2" "STTNUM3" "STTNUM4" "STTNUM5"
	"STTNUM6" "STTNUM7" "STTNUM8" "STTNUM9" "STYSNUM0" "STYSNUM1" "STYSNUM2" "STYSNUM3"
	"STYSNUM4" "STYSNUM5" "STYSNUM6" "STYSNUM7" "STYSNUM8" "STYSNUM9" "STGNUM0" "STGNUM1"
	"STGNUM2" "STGNUM3" "STGNUM4" "STGNUM5" "STGNUM6" "STGNUM7" "STGNUM8" "STGNUM9"
	"STFST00" "STFST01" "STFST02" "STFST10" "STFST11" "STFST12" "STFST20" "STFST21"
	"STFST22" "STFST30" "STFST31" "STFST32" "STFST40" "STFST41" "STFST42" "STFDEAD0"
	"STKEYS0" "STKEYS1" "STKEYS2" "STKEYS3" "STKEYS4" "STKEYS5"))

(defun bake-hud-names ()
	; (bake-hud-names) -> (name ...)
	;those of the status bar, and the font of its messages, the tally's
	;pictures and its levels' names, and the face's looks to the side,
	;hurt, grinning and invulnerable
	(cat +bake_hud_lumps
		(map! (lambda () (cat "STCFN0" (str (!)))) '() 33 96)
		'("WIOSTK" "WIOSTI" "WISCRT2" "WIPCNT" "WIF" "WITIME" "WICOLON" "INTERPIC")
		(map! (lambda () (cat "WINUM" (str (!)))) '() 0 10)
		(map! (lambda () (cat "WILV" (str (/ (!) 9)) (str (% (!) 9)))) '() 0 36)
		(map! (lambda () (cat "CWILV" (if (< (!) 10) "0" "") (str (!)))) '() 0 32)
		(map! (lambda () (cat "STFTL" (str (!)) "0")) '() 0 5)
		(map! (lambda () (cat "STFTR" (str (!)) "0")) '() 0 5)
		(map! (lambda () (cat "STFOUCH" (str (!)))) '() 0 5)
		(map! (lambda () (cat "STFEVL" (str (!)))) '() 0 5)
		'("STFGOD0")))

(defun bake-hud-pictures (wad pictures)
	; (bake-hud-pictures wad pictures)
	;the status bar's pictures in pictures, "H:" and the name, those the WAD
	;has
	(each (lambda (name)
			(if (defq lump (wad-find wad name))
				(. pictures :insert (cat "H:" name) (wad-picture (wad-lump wad lump)))))
		(bake-hud-names)))

(defun bake-hud (pictures places)
	; (bake-hud pictures places) -> Fmap
	;each of the status bar's pictures by its name, a +frame_pic, as a
	;frame's rotation is, (bake-frames)
	(defq out (Fmap 31))
	(each (lambda (name)
			(when (defq pic (. pictures :find (defq pname (cat "H:" name))))
				(bind '(w h left top &ignore) pic)
				(bind '(bx by bw bh) (. places :find pname))
				(. out :insert name (doubles (n2d left) (n2d top) (n2d w) (n2d h)
					(n2d bx) (n2d by) (n2d bw) (n2d bh) +double_0))))
		(bake-hud-names))
	out)

(defun bake-moves (names sprite)
	; (bake-moves names sprite) -> (key ...)
	;the frames of a sprite seen from round it, A and on while there is the
	;next and it is not seen the same from every way: what moves walking,
	;aiming and hurt, not falling
	(defq out (list) letter (ascii-code "A"))
	(while (and (defq got (. names :find (defq key (cat sprite (char letter 1)))))
			(notany (# (eql (slice (first %0) 5 6) "0")) got))
		(push out key)
		(setq letter (inc letter)))
	out)

(defun bake-falls (names sprite falls)
	; (bake-falls names sprite falls) -> (key ...)
	;the frames a thing that moves falls by, from the first letter of falls
	;to the last, those the sprite has; none if no falls
	(and falls (> (length falls) 2) (setq sprite (slice falls 0 4) falls (slice falls 5 7)))
	(if falls
		(filter (# (. names :find %0))
			(map! (# (cat sprite (char (!) 1))) '() (code falls 1 0) (inc (code falls 1 1))))
		'()))

(defun bake-things (wad level leaf_sectors pictures skill)
	; (bake-things wad level leaf_sectors pictures skill) -> (things frames shot spawns)
	;the things of a level shown, each a +baked_thing, shadow of a spectre, keys its frames in turn, (bake-turn), falls
	;those it falls by, (bake-falls), moves of one that falls those seen
	;from round it, (bake-moves), gone if it is gone after its fall, deaf
	;if the level has it wake only by seeing the player, its ambush flag, z
	;where its place is,
	;on the floor or, of one that hangs, its picture's top at the
	;ceiling; and frames an Fmap of each frame shown to its 9 rotations,
	;(bake-rotations), those of +bake_shot_sprites too, and shot the frames
	;of each of those. Their pictures put in pictures, "S:" and the name.
	;Those of the skill, its flag, not only of a game of many
	(bind '(things sectors bsp) (gather level :things :sectors :bsp))
	(defq names (bake-sprite-names wad) frames (Fmap 31) out (list))
	(each! (lambda ()
			(defq at (* (!) +thingdef_size) flags (elem-get things (+ at +thingdef_flags)))
			(when (and (/= 0 (logand flags skill)) (not (bits? flags +thingflag_many))
					(defq look (things-look (elem-get things (+ at +thingdef_kind)))))
				(bind '(sprite frame hangs radius &optional taken falls gone) look)
				(when (nempty? (defq keys (bake-turn names sprite frame radius)))
					(setq falls (bake-falls names sprite falls))
					(defq moves (if (nempty? falls) (bake-moves names sprite) '()))
					(each (# (bake-frame wad names frames pictures %0)) (cat keys falls moves))
					(defq x (elem-get things (+ at +thingdef_x)) y (elem-get things (+ at +thingdef_y))
						sector (elem-get sectors (elem-get leaf_sectors (bsp-leaf bsp (n2d x) (n2d y))))
						pic (. pictures :find (cat "S:" (first (some (const identity) (. frames :find (first keys)))))))
					(when pic
						(push out (list x y (if hangs (- (elem-get sector +sectordef_ceiling) (elem-get pic +picdef_top)) (elem-get sector +sectordef_floor))
							(elem-get sector +sectordef_light) keys (elem-get things (+ at +thingdef_angle)) radius taken falls moves gone
							(bits? flags +thingflag_deaf) (= (elem-get things (+ at +thingdef_kind)) +bake_spectre)))))))
		'() 0 (/ (length things) +thingdef_size))
	(defq shot (map (# (bake-letters names %0)) +bake_shot_sprites) spawns (Fmap 7))
	(each (lambda (keys) (each (# (bake-frame wad names frames pictures %0)) keys)) shot)
	;what may come of what is here, +bake_spawns: each kind's sprite, keys,
	;falls, moves and if gone after its fall, by its number
	(each (lambda ((of kinds extras))
			(when (some (# (eql (slice (first (elem-get %0 +baked_thing_keys)) 0 4) of)) out)
				(each (lambda (kind)
						(bind '(sprite frame & radius &optional & falls gone) (things-look kind))
						(when (and (not (. spawns :find kind)) (nempty? (defq keys (bake-turn names sprite frame radius))))
							(setq falls (bake-falls names sprite falls))
							(defq moves (bake-moves names sprite))
							(each (# (bake-frame wad names frames pictures %0)) (cat keys falls moves))
							(. spawns :insert kind (list sprite keys falls moves gone))))
					kinds)
				(each (lambda (sprite) (each (# (bake-frame wad names frames pictures %0)) (bake-letters names sprite)))
					extras)))
		+bake_spawns)
	(list out frames shot spawns))

(defun bake-frames (frames pictures places)
	; (bake-frames frames pictures places) -> Fmap
	;each frame's 9 rotations as an instance has them, each a
	;+frame_pic, or :nil
	(defq out (Fmap 31))
	(. frames :each (lambda (key rots)
		(. out :insert key (map (lambda (rot)
				(when rot
					(bind '(name & flip) rot)
					(bind '(w h left top &ignore) (. pictures :find (defq pname (cat "S:" name))))
					(bind '(bx by bw bh) (. places :find pname))
					(doubles (n2d left) (n2d top) (n2d w) (n2d h)
						(n2d bx) (n2d by) (n2d bw) (n2d bh) (if flip +double_1 +double_0))))
			rots))))
	out)

(defun bake-sky-row (picture row)
	; (bake-sky-row picture row) -> num
	;the index of the palette a row of the sky's picture has most
	(enum-bind +picdef picture cols masks)
	(defq counts (fill (nums) 256 0) best 0)
	(each (lambda (col mask)
			(when (> (code mask 1 row) 0)
				(defq i (code col 1 row))
				(elem-set counts i (inc (elem-get counts i)))))
		cols masks)
	(each! (lambda (n) (if (> n (elem-get counts best)) (setq best (!)))) (list counts))
	best)

(defun bake-level (wad name &optional skill)
	; (bake-level wad name [skill]) -> :nil | Fmap
	;a level baked: :verts a doubles of every vertex, +bake_vert, three
	;a triangle, :atlas (width height pixels), :colormap its pixels, 256
	;by 34, :start as (bake-start), :things and :frames as (bake-things)
	;and (bake-frames), :puff :blood and :fog the frames of each, :sprites
	;those of each of +bake_shot_sprites by its name, :hud the status bar's
	;pictures, (bake-hud),
	;:sky_top and :sky_bottom the colours over the sky and under it, those
	;its top and bottom rows have most, (bake-sky-row),
	;:level and :leaf_sectors for what moves in it, and :moving, :cells,
	;:places and :sky_place for (bake-moving); :verts are of the sectors
	;that never move.
	;:nil if there is no level of that name
	(when (defq level (wad-level wad name))
		(. level :insert :looks (bake-looks level))
		(defq sky (bake-sky-name name) anims (bake-anims wad) pictures (bake-pictures wad level sky anims)
			pack :nil places :nil sky_place :nil
			leaf_sectors (bake-leaf-sectors level) out (doubles))
		(bind '(things frames shot spawns) (bake-things wad level leaf_sectors pictures (ifn skill +thingflag_normal)))
		(defq sprites (reduce (lambda (m (s k)) (. m :insert s k)) (map (const list) +bake_shot_sprites shot) (Fmap 17)))
		(bake-hud-pictures wad pictures)
		(setq pack (bake-pack pictures))
		(bind '(atlas_w atlas_h boxes) pack)
		(setq places (bake-alias boxes anims) sky_place (. places :find sky))
		(defq moving (movers-sectors level) cells (bake-weld (bake-cells level)) flats (bake-sector-flats level cells leaf_sectors))
		(bake-walls out level places sky_place moving :still)
		(bake-flats out level cells leaf_sectors flats places sky_place moving :still)
		(.-> (Fmap 17)
			(:insert :verts out)
			(:insert :atlas (list atlas_w atlas_h (bake-atlas pictures pack)))
			(:insert :colormap (bake-colormap (wad-palette wad) (wad-colormap wad)))
			(:insert :start (bake-start level leaf_sectors))
			(:insert :things things)
			(:insert :spawns spawns)
			(:insert :frames (bake-frames frames pictures places))
			(:insert :hud (bake-hud pictures places))
			(:insert :puff (. sprites :find "PUFF"))
			(:insert :blood (. sprites :find "BLUD"))
			(:insert :fog (. sprites :find "TFOG"))
			(:insert :sprites sprites)
			(:insert :level level)
			(:insert :leaf_sectors leaf_sectors)
			(:insert :moving moving)
			(:insert :cells cells)
			(:insert :flats flats)
			(:insert :places places)
			(:insert :sky_place sky_place)
			(:insert :sky_top (if (defq sky_picture (. pictures :find sky)) (bake-sky-row sky_picture 0) 0))
			(:insert :sky_bottom (if sky_picture (bake-sky-row sky_picture (dec (elem-get sky_picture +picdef_h))) 0)))))

(defun bake-moving (baked)
	; (bake-moving baked) -> doubles
	;the walls, floors and ceilings of the sectors that may move, as they
	;are now, as the rest are in :verts
	(bind '(level leaf_sectors moving cells flats places sky_place)
		(gather baked :level :leaf_sectors :moving :cells :flats :places :sky_place))
	(defq out (doubles))
	(bake-walls out level places sky_place moving :moving)
	(bake-flats out level cells leaf_sectors flats places sky_place moving :moving))

;module
(export-symbols '(bake-level bake-moving bake-switch bake-sky-name bake-cells bake-leaf-sectors bake-pictures))
(env-pop)
