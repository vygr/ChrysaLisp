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

(defclass Twist-board (match) (Table-desk '() :t)
	; (Twist-board match) -> board
	(defq kit (get :kit this) side (elem-get (elem-get *twist_kinds* (get :kind match)) +kind_side) unit (/ +cube_half (n2d side)) tall (/ (n2d +table_top_down) 2d))
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_frame (list (- +stand_big +stand_round) (- tall +stand_round)) :nil :nil :nil :nil +stand_round)))
		(doubles 0d (neg tall) 0d) :own 3)
	(each (# (. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_ring +part_inlay (list %0 +stand_line)))) (const (doubles 0d (* +stand_line -0.4d) 0d)) :own 9)) +stand_lines)
	;a dark ball in the middle, so that nothing is seen through between the pieces
	;across the sight of the eye, all of it a shape laid along x
	(def this :strip (map (# (. kit :shape %0)) (list
			(nest-shape (nest-part +nest_kind_rod +part_lamp_light (list +strip_tube +strip_half) :nil :nil :nil +along_x))
			(nest-shape (nest-part +nest_kind_box +part_lamp_brass (list (+ +strip_half 6) 4 +strip_case) '(0 13 0) :nil :nil :nil 3)))))
	(defq shade_half (- +cube_half (* unit +shade_in)))
	(def this :round :t :unit unit :kind (get :kind match) :pieces (get :pieces match)
		:middle (if (> side 2) (. kit :shape (nest-shape (nest-part +nest_kind_ball +part_dark (list (* unit (n2d (- side 2)) 1.25d))))))
		;what casts the shade of so many layers together, by the axis they are along, how many, and how many of their two
		;ends are a side of the puzzle
		:slabs (map (lambda (axis) (map! (lambda ()
			(defq layers (n2d (inc (!))))
			(map (# (. kit :shape (twist-slab axis (* unit (- layers (/ (+ (* +shade_in (n2d %0)) (* +shade_join (n2d (- 2 %0)))) 2d))) shade_half))) '(0 1 2))) '() 0 side)) '(0 1 2))
		;and what does of the middle of them all, as wide as is in a layer that is part of the way round and in the rest,
		;from half a quarter round to none. Where two layers meet is no edge of it, so the shade of them all is whole
		:cores (map (lambda (axis) (map! (# (. kit :shape (twist-slab axis shade_half
				(/ shade_half (+ (cos (defq a (* (const (* 0.5d +double_hpi)) (- 1d (/ (n2d (!)) (const (n2d (dec +shade_cores)))))))) (sin a)))))) '() 0 +shade_cores)) '(0 1 2))
		:blocks (map (lambda ((& stickers)) (. kit :shape (twist-shape unit stickers))) (get :pieces match)))
	(. this :built)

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
		; (. board :pieces_at nums quat :nil|(way low high angle)) -> board
		;all of the puzzle where a position has it, turned in the hand, with a layer part of the way round
		(raise :unit :blocks :pieces)
		(defq men (get :men this) middle (const (doubles 0d +cube_up 0d)) way :nil part_spin spin)
		(when part
			(bind '(way_out low high angle) part)
			(setq way way_out part_spin (quat-mul spin (quat-axis-angle (vec-norm (nums-convert way (doubles))) angle))))
		(if (get :middle this) (. men :put (get :middle this) middle :turn spin :own 100))
		(each (lambda ((home &ignore) block which)
				(defq at (turned (elem-get *turnings* which) home) by (if (and way (<= low (nums-dot way at) high)) part_spin spin))
				(. men :put block (nums-add middle (quat-vec3-rot by (nums-scale (nums-convert at (doubles)) unit)))
					:turn (quat-mul by (elem-get *turning_quats* which)) :own (+ 11 (!))))
			pieces blocks position)
		(defq side (elem-get (elem-get *twist_kinds* (get :kind this)) +kind_side))
		(when way
			;so far round from the nearest quarter, and the biggest that is in all of them
			(defq off (/ (last part) +double_hpi) off (* 2d (abs (- off (floor (+ off 0.5d))))) size (n2i (floor (* (- 1d off) (const (n2d (dec +shade_cores)))))))
			(. (get :shades this) :put (elem-get (elem-get (get :cores this) (some (# (if (/= %0 0) (!))) way)) size) middle :turn spin :own 102))
		(if way
			(. (. (. this :shade_of way (neg side) (dec low) spin) :shade_of way (dec low) (inc high) part_spin) :shade_of way (inc high) side spin)
			(. this :shade_of (const (nums 0 1 0)) (neg side) side spin)))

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
				:turn by :own 102))
		this)

	(defmethod :strip_on (at round)
		; (. board :strip_on at round) -> board
		;the strip light hung there, across the way of an eye so far round
		(each (# (. (get :men this) :put %0 at :turn (quat-axis-angle (const (doubles 0d 1d 0d)) (neg round)) :own 101)) (get :strip this))
		this)

	(defmethod :met (from way spin)
		; (. board :met from way quat) -> :nil | (place axis)
		;where a line of sight comes to the puzzle, as it is when it is not turned in the hand, and the axis of the
		;side it comes to, a place's x, y or z
		(defq back (quat-conj spin) from (quat-vec3-rot back (nums-sub from (const (doubles 0d +cube_up 0d)))) way (quat-vec3-rot back way) near 0d far 100000d axis :nil)
		(each (lambda (f w)
				(cond
					((< (abs w) 0.00001d) (if (> (abs f) +cube_half) (setq far -1d)))
					(:t (defq a (/ (- (neg +cube_half) f) w) b (/ (- +cube_half f) w))
						(if (> (min a b) near) (setq near (min a b) axis (!)))
						(setq far (min far (max a b))))))
			from way)
		(and axis (<= near far) (list (nums-add from (nums-scale way near)) axis)))

	(defmethod :on_side (from way spin axis off)
		; (. board :on_side from way quat axis double) -> :nil | place
		;where a line of sight comes to the plane of a side, on past its edges too
		(defq back (quat-conj spin) from (quat-vec3-rot back (nums-sub from (const (doubles 0d +cube_up 0d)))) way (quat-vec3-rot back way) w (elem-get way axis))
		(when (> (abs w) 0.02d)
			(defq t (/ (- off (elem-get from axis)) w))
			(if (> t 0d) (nums-add from (nums-scale way t))))))
