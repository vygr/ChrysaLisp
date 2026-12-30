;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the castle: what of it is loose, over what stands still, ./scenes.inc. The
; teeth of its towers are blocks of stone stood on them, the
; walls between those are courses of stones, a tower in its yard is
; rings of them with a roof set on it, and its hall's windows are panes of
; coloured glass that break, ./glass.inc. All are asleep till they are hit, and a while
; after all of a wall is down it goes back up, ./stander.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./works.inc")

;the shapes of it, on from those of the works, the glass's last, from its first pane on
(enums +castle +works_size
	(enum stone stone_half stone_dark wedge wedge_dark roof tooth tooth_dark tooth_small tooth_small_dark)
	(enum pane))

(defq
	;a wall: how far out, half a stone, how many to a course and courses, and
	;how far along from the middle of a side a front one's middle is; and how round
	;the edges of all that is of stone are
	+stone_worn 0.4 +rampart_out 200 *stone_half* '(18 10 10) +rampart_stones 9 +rampart_courses 5 +rampart_front 124 +rampart_front_stones 2
	;the loose tower: where, how far out its stones are, half a stone, that meets
	;the next at its inner corners, how many
	;round and how many high, and how high its roof is, a cone, and how big round
	+tower_x -92 +tower_z 86 +tower_out (n2d 30) *wedge_half* '(8.4 8 4) +tower_round 10 +tower_high 8 +tower_roof_half 26 +tower_roof_big 40
	;the teeth of the towers, how many round one: of the four, how far out from the yard's
	;middle, how high their tops are, how far out the teeth are and half of one; and the
	;same of the gate's two, and how far those are to each side
	+teeth_round 8 +keep_wall 200 +keep_top 160 +keep_teeth 39 *tooth_half* '(7.5 6 4) +gate_side 54 +gate_top 136 +gate_teeth 33 *tooth_small* '(6.2 6 4)
	;the hall's windows: how far back its middle is, how far to each side of that
	;they are, the middles of them, how high the middles of the two panes of one
	;are, and where they are leaded, across and up; and of the glass in its round head,
	;whose corners are in the stone
	+hall_back -64 +hall_side 52 *hall_lights* '(-72 -24 24 72) *hall_deeps* (list (- +hall_back +hall_side) (+ +hall_back +hall_side)) *hall_ups* '(32 64) *leads_across* (map (const n2d) '(-9.9 0 9.9)) *leads_up* (map (const n2d) '(-15.9 -8 0 8 15.9))
	+hall_head 85 *leads_head* (map (const n2d) '(-4.9 4.9))
	;the round window of each end, half to a pane: how far along and how high its middle,
	;that of a half from it, and where one is leaded
	+rose_end 108 +rose_high 112 +rose_half 10 *leads_rose* (map (const n2d) '(-19.9 -10 0 10 19.9))
	;half how thick its glass is
	+leaded_thick (n2d 0.8)
	*castle_kits* (map (# (glass-kit %0 +leaded_thick *leads_across* *leads_up*)) (list
		(list +vox_mat_ruby +vox_mat_sapphire +vox_mat_amber +vox_mat_ruby +vox_mat_violet +vox_mat_amber +vox_mat_sapphire +vox_mat_emerald)
		(list +vox_mat_emerald +vox_mat_amber +vox_mat_violet +vox_mat_emerald +vox_mat_opal +vox_mat_violet +vox_mat_amber +vox_mat_sapphire)))
	*castle_kits* (cat *castle_kits* (list
		(glass-kit (list +vox_mat_amber +vox_mat_sapphire) +leaded_thick *leads_across* *leads_head*)
		(glass-kit (list +vox_mat_emerald +vox_mat_violet +vox_mat_ruby +vox_mat_amber +vox_mat_amber +vox_mat_sapphire +vox_mat_violet +vox_mat_emerald) +leaded_thick *leads_across* *leads_rose*)))
	*castle_shapes* (cat
		(map (lambda ((stuff half round)) (list (nest-shape (nest-block stuff half round)) :thing))
			(list (list +vox_mat_loose_pale *stone_half* +stone_worn) (list +vox_mat_loose_pale (cat (list (/ (first *stone_half*) 2)) (rest *stone_half*)) +stone_worn)
				(list +vox_mat_loose_dun *stone_half* +stone_worn) (list +vox_mat_loose_pale *wedge_half* +stone_worn) (list +vox_mat_loose_dun *wedge_half* +stone_worn)))
		(list (list (nest-shape (nest-part +nest_kind_cone +vox_mat_slate (list +tower_roof_big +tower_roof_half 1))) :solid))
		(map (lambda ((stuff half)) (list (nest-shape (nest-block stuff half +stone_worn)) :thing))
			(list (list +vox_mat_loose_pale *tooth_half*) (list +vox_mat_loose_dun *tooth_half*) (list +vox_mat_loose_pale *tooth_small*) (list +vox_mat_loose_dun *tooth_small*)))
		(map (# (list %0 :thing)) (apply (const cat) (map (const second) *castle_kits*))))
	;the first shape after those of it, the glass's among them
	+castle_shapes (+ +works_size (length *castle_shapes*)))

(defun castle-at (x y z)
	; (castle-at x y z) -> doubles
	;a place from the middle of its yard
	(doubles (n2d x) (n2d y) (n2d z)))

(defclass Castle (tumble) (Stander tumble)
	; (Castle tumble) -> castle
	;all of it that is loose put among the things of a world, new
	(each (# (. this :rampart %0 +rampart_stones)) (list (castle-at 0 0 (neg +rampart_out)) (castle-at (neg +rampart_out) 0 0) (castle-at +rampart_out 0 0)))
	(each (# (. this :rampart (castle-at %0 0 +rampart_out) +rampart_front_stones)) (list (neg +rampart_front) +rampart_front))
	(. this :tower)
	(each (lambda (x) (each (# (. this :teeth x %0 +keep_top +keep_teeth +castle_tooth)) (list (neg +keep_wall) +keep_wall))) (list (neg +keep_wall) +keep_wall))
	(each (# (. this :teeth %0 +keep_wall +gate_top +gate_teeth +castle_tooth_small)) (list (neg +gate_side) +gate_side))
	(. this :glass)

	(defmethod :rampart (at many)
		; (. castle :rampart at many)
		;a wall along a side of the yard, its middle on the ground, so many stones to
		;a course, every other course with half of one at each end, and teeth on it
		(bind '(sx sy sz) (map (const n2d) *stone_half*))
		(defq tumble (get :tumble this) things (list) up_to (second at) across (= (first at) +double_0)
			;the front two are to a side of the middle, and face as the back does
			across (or across (> (third at) (const (n2d (- +rampart_out 1)))))
			turn (if across :nil (quat-axis-angle (doubles +double_0 +double_1 +double_0) (const (/ +double_pi +double_2))))
			put (lambda (which along up)
				(defq off (if across (doubles along up +double_0) (doubles +double_0 up along)))
				(push things (. tumble :put which (nums-add at off) turn :nil :t)))
			row (lambda (n up from)
				(times n (put (if (= (% (+ (!) up) 3) 0) +castle_stone_dark +castle_stone) (+ from (* (n2d (- (* 2 (!)) n -1)) sx)) (* sy (n2d (inc (* 2 up)))))))
			far_end (* sx (- (n2d many) +double_1/2)))
		(times +rampart_courses
			(defq up (!))
			(cond
				((= (logand up 1) 0) (row many up +double_0))
				(:t (row (dec many) up +double_0)
					(each (# (put +castle_stone_half %0 (* sy (n2d (inc (* 2 up)))))) (list (neg far_end) far_end)))))
		(times many (put +castle_stone_half (* (n2d (- (* 2 (!)) many -1)) sx) (* sy (const (n2d (inc (* 2 +rampart_courses)))))))
		(. this :set_of things))

	(defmethod :tower ()
		; (. castle :tower)
		;rings of stones, each turned half a stone from the one under it, and its roof
		(defq tumble (get :tumble this) things (list) high (n2d (second *wedge_half*)))
		(times +tower_high
			(defq up (!))
			(times +tower_round
				(defq a (* (/ (+ (n2d (!)) (if (= (logand up 1) 0) +double_0 +double_1/2)) (const (n2d +tower_round))) +double_2pi))
				(push things (. tumble :put (if (= (% (+ (!) up) 4) 0) +castle_wedge_dark +castle_wedge)
					(nums-add (castle-at +tower_x 0 +tower_z) (doubles (* +tower_out (cos a)) (* high (n2d (inc (* 2 up)))) (* +tower_out (sin a))))
					(works-facing (doubles (neg (sin a)) +double_0 (cos a))) :nil :t))))
		(push things (. tumble :put +castle_roof (castle-at +tower_x (+ (* 2 +tower_high (second *wedge_half*)) +tower_roof_half) +tower_z) :nil :nil :t))
		(. this :set_of things))

	(defmethod :teeth (x z top out which)
		; (. castle :teeth x z top out which)
		;blocks of stone round the head of a tower, so far out, of a shape or the darker
		;one after it
		(defq tumble (get :tumble this) far (n2d out))
		(. this :set_of (map! (lambda ()
				(defq a (* (/ (n2d (!)) (const (n2d +teeth_round))) +double_2pi))
				(. tumble :put (if (= (% (+ (!) out) 5) 2) (inc which) which)
					(nums-add (castle-at x (+ top (second *tooth_half*)) z) (doubles (* far (cos a)) +double_0 (* far (sin a))))
					(works-facing (doubles (neg (sin a)) +double_0 (cos a))) :nil :t)) '() 0 +teeth_round)))

	(defmethod :glass ()
		; (. castle :glass)
		;the hall's windows, two panes to each, the upper the lower the other way up, and
		;one in its head; and the round one of each end, a pane to each side of its middle
		(defq from +castle_pane kits (map (lambda (kit)
				(defq which from)
				(setq from (+ from (length (second kit))))
				(list (. (get :tumble this) :glaze kit which) which))
			*castle_kits*) over (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) +double_pi)
			along (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (const (/ +double_pi +double_2)))
			pane (lambda ((d which) x y z turn) (. this :pane_of d which (castle-at x y z) turn)))
		(each (lambda (x)
				(each (lambda (z)
						(defq kit (elem-get kits (if (eql (> x 0) (> z +hall_back)) 0 1)))
						(each (# (pane kit x %0 z %1)) *hall_ups* (list (quat-unity) over))
						(pane (third kits) x +hall_head z (quat-unity)))
					*hall_deeps*))
			*hall_lights*)
		(each (lambda (x) (each (# (pane (last kits) x +rose_high (+ +hall_back %0) along)) (list (neg +rose_half) +rose_half)))
			(list (neg +rose_end) +rose_end))))
