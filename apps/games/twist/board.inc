;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Twist, a puzzle as it is seen: it hangs in the air over a round stand on
; the table, and is turned in the hand, so that all of it may be looked at. Each
; of its pieces is a block of plastic, its edges rounded, with a raised tile on
; each side that is seen. They are their own, each where its turns have put it,
; and there is nothing of one layer that holds to the next, so as it turns what
; is inside is there to be seen.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/board.inc")
(import "./kinds.inc")
(import "./cut.inc")

(defq
	;half how big a cube is, and how high its middle is over the top of the stand
	+cube_half 84d +cube_up 168d
	;of half a piece: how much less a block is, for the gap to the next, how round its edges are; half how wide a
	;tile is, how round, half how thick, and how much of that is out of the block
	+block_gap 0.012d +block_round 0.13d +tile_half 0.86d +tile_round 0.07d +tile_thick_half 0.07d +tile_out 0.035d
	;the stand: how big round it is and its foot, how round its edge, and the lines of inlay in its top
	+stand_big 118d +stand_round 5d +stand_line 1.2d +stand_lines ''(104d 84d)
	;the strip light that hangs over it by night, how far on the side of the eye and how high it is, and the tube in
	;it, how thick and half how long, and the half round it is let into
	+strip_near 190d +strip_high 480d +strip_tube 7 +strip_half 190 +strip_case 15
	;how far in from the sides of a puzzle what casts its shade is, of half a piece, so that no round edge is in it;
	;and where one layer is against the next, as little as leaves the side of a block out of it, or the sun is seen
	;through between them
	+shade_in 0.14d +shade_join 0.02d
	;how many sizes there are of the one down the middle of all its layers, for how far round one of them is
	+shade_cores 32
	;of a puzzle that is not cut along the sides of a cube: how far in the sides of what casts its shade are, and how far
	;to each side of a cut is what does by the two sides of that, or the sun would be seen along it, as a shade's edge is soft; how big a pyraminx is, from its
	;middle to a corner; and the dark ball in the middle of each, of how far its sides are
	+shade_cut_in 4d +shade_over 18d +pyraminx_big 142d +cut_ball 0.85d
	;the ball of a place of it that is in the frame whichever way it is turned, of half a side
	+cube_reach 1.66d)

(defun twist-shape (half stickers)
	; (twist-shape half (sticker ...)) -> shape
	;a piece, by half how big it is and the ways its tiles face
	(defq round (* half +block_round) big (- (* half (- 1d +block_gap)) round) tile_round (* half +tile_round)
		wide (- (* half +tile_half) tile_round) thick (max 0.01d (- (* half +tile_thick_half) tile_round)))
	(apply (const nest-shape) (cat
		(list (nest-part +nest_kind_box +part_dark (list big big big) :nil :nil :nil :nil round))
		(map (lambda ((way colour))
				(defq way (nums-convert way (doubles)))
				(nest-part +nest_kind_box (+ +part_white_body colour) (map (# (if (/= %0 0d) thick wide)) way)
					(nums-scale way (* half (+ 1d (- +tile_out +tile_thick_half)))) :nil :nil :nil tile_round))
			stickers))))

(defun twist-slab (axis thick across)
	; (twist-slab axis half half) -> shape
	;a plain box, half so thick along an axis and half so wide across it
	(defq half (fill (list) 3 across))
	(elem-set half axis thick)
	(nest-shape (nest-part +nest_kind_box +part_dark half)))

(defun twist-unit (kind)
	; (twist-unit kind) -> double
	;how big a length of a puzzle's is at the table
	(cond
		((= (twist-puzzle kind) +puzzle_pyraminx) (const (/ +pyraminx_big (* 3d (sqrt 3d)))))
		((/ +cube_half (n2d (second (first (twist-sides kind))))))))

(defclass Twist-board (match) (Table-desk '() :t)
	; (Twist-board match) -> board
	(defq kit (get :kit this) kind (get :kind match) side (elem-get (elem-get *twist_kinds* kind) +kind_side) unit (twist-unit kind) tall (/ (n2d +table_top_down) 2d))
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_frame (list (- +stand_big +stand_round) (- tall +stand_round)) :nil :nil :nil :nil +stand_round)))
		(doubles 0d (neg tall) 0d) :own +own_board)
	(each (# (. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_ring +part_inlay (list %0 +stand_line)))) (const (doubles 0d (* +stand_line -0.4d) 0d)) :own +own_inlay)) +stand_lines)
	;across the sight of the eye, all of it a shape laid along x
	(def this :strip (map (# (. kit :shape %0)) (list
			(nest-shape (nest-part +nest_kind_rod +part_lamp_light (list +strip_tube +strip_half) :nil :nil :nil +along_x))
			(nest-shape (nest-part +nest_kind_box +part_lamp_brass (list (+ +strip_half 6) 4 +strip_case) '(0 13 0) :nil :nil :nil 3)))))
	(def this :round :t :unit unit :kind kind :pieces (get :pieces match) :layers (twist-layers kind) :sides (twist-sides kind))
	(if (= (twist-puzzle kind) +puzzle_cube) (. this :cube_shapes side) (. this :cut_shapes))
	(. this :built)

	(defmethod :cube_shapes (side)
		; (. board :cube_shapes num)
		(raise :kit :unit :pieces)
		(defq shade_half (- +cube_half (* unit +shade_in)))
		;a dark ball in the middle, so that nothing is seen through between the pieces
		(def this :middle (if (> side 2) (. kit :shape (nest-shape (nest-part +nest_kind_ball +part_dark (list (* unit (n2d (- side 2)) 1.25d))))))
			;what casts the shade of so many layers together, by the axis they are along, how many, and how many of their two
			;ends are a side of the puzzle
			:slabs (map (lambda (axis) (map! (lambda ()
				(defq layers (n2d (inc (!))))
				(map (# (. kit :shape (twist-slab axis (* unit (- layers (/ (+ (* +shade_in (n2d %0)) (* +shade_join (n2d (- 2 %0)))) 2d))) shade_half))) '(0 1 2))) '() 0 side)) '(0 1 2))
			;and what does of the middle of them all, as wide as is in a layer that is part of the way round and in the rest,
			;from half a quarter round to none. Where two layers meet is no edge of it, so the shade of them all is whole
			:cores (map (lambda (axis) (map! (# (. kit :shape (twist-slab axis shade_half
					(/ shade_half (+ (cos (defq a (* (const (* 0.5d +double_hpi)) (- 1d (/ (n2d (!)) (const (n2d (dec +shade_cores)))))))) (sin a)))))) '() 0 +shade_cores)) '(0 1 2))
			:blocks (map (lambda ((& stickers)) (. kit :shape (twist-shape unit stickers))) pieces)))

	(defmethod :cut_shapes ()
		; (. board :cut_shapes)
		(raise :kit :unit :pieces :kind :layers :sides)
		(bind '(way far) (first sides))
		(defq in +shade_cut_in puzzle (twist-puzzle kind) cuts (if (= puzzle +puzzle_pyraminx) '(1 5) '(0)) first_way (elem-get (first layers) +layer_way)
			long_first (vec-length (nums-convert first_way (doubles))) first_out (nums-scale (nums-convert first_way (doubles)) (/ 1d long_first)))
		(def this :middle (. kit :shape (nest-shape (nest-part +nest_kind_ball +part_dark (list (/ (* unit (n2d far) +cut_ball) (vec-length (nums-convert way (doubles))))))))
			:hull (. kit :shape (cut-hull kind unit in))
			;what casts the shade of a layer, and of all that is not in it
			:hulls (map (lambda ((& way & & from to &ignore))
				(defq long_way (vec-length (nums-convert way (doubles))) out (nums-scale (nums-convert way (doubles)) (/ 1d long_way)) under (= from (neg +twist_far))
					at (/ (* unit (n2d (if under to from))) long_way) low (. kit :shape (cut-hull kind unit in out at))
					high (. kit :shape (cut-hull kind unit in (nums-scale out -1d) (neg at))))
				(if under (list low high) (list high low))) layers)
			;what does by where they meet, for how far round the layer is from a step of it, none to half of one: those of
			;each cut of the first way, and for a layer which cut it has and what takes that way to its own
			:joins (map (lambda (at) (map! (# (. kit :shape (cut-join kind unit in first_out (/ (* unit (n2d at)) long_first) +shade_over
				(quat-axis-angle first_out (* (n2d (!)) (const (/ +double_pi (* 3d (n2d (dec +shade_cores)))))))))) '() 0 +shade_cores)) cuts)
			:turned_to (map (lambda ((& way & & from to &ignore))
				(list (find (if (= from (neg +twist_far)) to from) cuts) (elem-get *turning_quats* (some (# (if (eql (turned %0 first_way) way) (!))) *turnings*)))) layers)
			:blocks (map (# (. kit :shape (cut-piece puzzle unit %0))) pieces)))

	(defmethod :ends (round)
		; (. board :ends round) -> (places places)
		;round the ball the puzzle is in as it is turned, and the stand's edge, which go round with the eye, so that
		;neither is bigger or smaller as that turns
		(defq reach (* +cube_half +cube_reach) ends (reduce (lambda (out i)
				(defq a (+ round (* (n2d i) (const (/ +double_pi 8d)))) c (cos a) s (sin a) low (* reach (const (sqrt 0.5d))))
				(push out (doubles (* c +stand_big) (const (n2d (neg +table_top_down))) (* s +stand_big)) (doubles (* c reach) +cube_up (* s reach))
					(doubles (* c low) (+ +cube_up low) (* s low)) (doubles (* c low) (- +cube_up low) (* s low))))
			'(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15) (list (doubles 0d (+ +cube_up reach) 0d))))
		(list ends ends))

	(defmethod :pieces_at (position spin part)
		; (. board :pieces_at nums quat :nil|(layer angle)) -> board
		;all of the puzzle where a position has it, turned in the hand, with a layer part of the way round
		(raise :unit :blocks :pieces :layers :kind)
		(defq men (get :men this) middle (const (doubles 0d +cube_up 0d)) way :nil low 0 high 0 part_spin spin)
		(when part
			(bind '(layer angle) part)
			(defq turned_one (elem-get layers layer))
			(setq way (elem-get turned_one +layer_way) low (elem-get turned_one +layer_low) high (elem-get turned_one +layer_high) part_spin (quat-mul spin (quat-axis-angle (vec-norm (nums-convert way (doubles))) angle))))
		(if (get :middle this) (. men :put (get :middle this) middle :turn spin :own +own_middle))
		(each (lambda ((home &ignore) block which)
				(defq at (turned (elem-get *turnings* which) home) by (if (and way (<= low (nums-dot way at) high)) part_spin spin))
				(. men :put block (nums-add middle (quat-vec3-rot by (nums-scale (nums-convert at (doubles)) unit)))
					:turn (quat-mul by (elem-get *turning_quats* which)) :own (+ 11 (!))))
			pieces blocks position)
		(defq side (elem-get (elem-get *twist_kinds* kind) +kind_side))
		(cond
			((/= (twist-puzzle kind) +puzzle_cube)
				(defq shades (get :shades this))
				(if way
					(progn
						(each (# (. shades :put %0 middle :turn %1 :own +own_shade)) (elem-get (get :hulls this) (first part)) (list part_spin spin))
						;round from the nearest step under it, or back from the one over it, which is the other side of the cut on by that
						(bind '(cut to_way) (elem-get (get :turned_to this) (first part)))
						(defq step (const (/ +double_2pi 3d)) round (/ (last part) step) round (- round (floor round)) over (> round 0.5d))
						(. shades :put (elem-get (elem-get (get :joins this) cut) (n2i (floor (* (if over (- 1d round) round) (const (* 2d (n2d (dec +shade_cores)))))))) middle
							:turn (quat-mul (if over part_spin spin) to_way) :own +own_shade))
					(. shades :put (get :hull this) middle :turn spin :own +own_shade)))
			(way
				;so far round from the nearest quarter, and the biggest that is in all of them
				(defq off (/ (last part) +double_hpi) off (* 2d (abs (- off (floor (+ off 0.5d))))) size (n2i (floor (* (- 1d off) (const (n2d (dec +shade_cores)))))))
				(. (get :shades this) :put (elem-get (elem-get (get :cores this) (some (# (if (/= %0 0) (!))) way)) size) middle :turn spin :own +own_shade)
				(. (. (. this :shade_of way (neg side) (dec low) spin) :shade_of way (dec low) (inc high) part_spin) :shade_of way (inc high) side spin))
			((. this :shade_of (const (nums 0 1 0)) (neg side) side spin)))
		this)

	(defmethod :shade_of (way from to by)
		; (. board :shade_of way num num quat) -> board
		;the shade of the layers from so far along a way to so far, turned in the hand so: one plain box, as its edge
		;is as soft as the light is wide, where that of a round edged block is hard
		(when (< from to)
			(raise :unit :slabs :shades :kind)
			(defq side (elem-get (elem-get *twist_kinds* kind) +kind_side) low (= from (neg side)) high (= to side) in (# (if %0 +shade_in +shade_join))
				middle (* unit (/ (+ (n2d (+ from to)) (- (in low) (in high))) 2d)))
			(. shades :put (elem-get (elem-get (elem-get slabs (some (# (if (/= %0 0) (!))) way)) (dec (/ (- to from) 2))) (+ (if low 1 0) (if high 1 0)))
				(nums-add (const (doubles 0d +cube_up 0d)) (quat-vec3-rot by (nums-scale (nums-convert way (doubles)) middle)))
				:turn by :own +own_shade))
		this)

	(defmethod :strip_on (at round)
		; (. board :strip_on at round) -> board
		;the strip light hung there, across the way of an eye so far round
		(each (# (. (get :men this) :put %0 at :turn (quat-axis-angle (const (doubles 0d 1d 0d)) (neg round)) :own +own_strip)) (get :strip this))
		this)

	(defmethod :in_hand (from way spin)
		; (. board :in_hand from way quat) -> (from way)
		;a line of sight as it is of the puzzle when that is not turned in the hand, by its lengths
		(defq back (quat-conj spin) by (/ 1d (get :unit this)))
		(list (nums-scale (quat-vec3-rot back (nums-sub from (const (doubles 0d +cube_up 0d)))) by) (nums-scale (quat-vec3-rot back way) by)))

	(defmethod :met (from way spin)
		; (. board :met from way quat) -> :nil | (place side)
		;where a line of sight comes to the puzzle, a place by its lengths, and the side it comes to, by its number
		(bind '(from way) (. this :in_hand from way spin))
		(defq near 0d far 100000d side :nil)
		(each (lambda ((out off))
				(defq out (nums-convert out (doubles)) before (- (n2d off) (nums-dot out from)) speed (nums-dot out way))
				(cond
					((< (abs speed) 0.000001d) (if (< before 0d) (setq far -1d)))
					((< speed 0d) (if (> (defq at (/ before speed)) near) (setq near at side (!))))
					((setq far (min far (/ before speed))))))
			(get :sides this))
		(and side (<= near far) (list (nums-add from (nums-scale way near)) side)))

	(defmethod :on_side (from way spin side)
		; (. board :on_side from way quat num) -> :nil | place
		;where a line of sight comes to the plane of a side, on past its edges too
		(bind '(from way) (. this :in_hand from way spin))
		(bind '(out off) (elem-get (get :sides this) side))
		(defq out (nums-convert out (doubles)) speed (nums-dot out way))
		(when (> (abs speed) (* 0.02d (vec-length way)))
			(defq t (/ (- (n2d off) (nums-dot out from)) speed))
			(if (> t 0d) (nums-add from (nums-scale way t)))))

	(defmethod :layer_by (place side gone)
		; (. board :layer_by place side gone) -> :nil | num
		;of the layers with a place of a side in them, not those that turn all of that side as it lies, the one that takes it
		;the most the way it has gone. Of two alike the one it is further out of the middle of
		(defq best :nil most 0d)
		(each (lambda (layer)
				(enum-bind +layer layer way from to)
				(when (and (<= (n2d from) (nums-dot (nums-convert way (doubles)) place)) (< (nums-dot (nums-convert way (doubles)) place) (n2d to)) (defq goes (. this :layer_goes (!) place side)))
					(defq arm (vec-length goes) along (* (/ (abs (nums-dot goes gone)) arm) (+ 1d (* 0.05d arm))))
					(if (> along most) (setq most along best (!)))))
			(get :layers this))
		best)

	(defmethod :layer_goes (layer place side)
		; (. board :layer_goes num place side) -> :nil | vec3
		;how a place goes along its side as a layer begins to turn, by the right hand, so far to each radian. :nil if the
		;layer turns about the way out of that side
		(defq way (vec-norm (nums-convert (elem-get (elem-get (get :layers this) layer) +layer_way) (doubles))) out (vec-norm (nums-convert (first (elem-get (get :sides this) side)) (doubles))))
		(when (< (abs (nums-dot way out)) 0.999d)
			(defq goes (vec-cross-3d way place))
			(nums-sub goes (nums-scale out (nums-dot goes out)))))

	(defmethod :reach ()
		; (. board :reach) -> double
		;half a side of it, or so, by its lengths
		(/ +cube_half (get :unit this))))
