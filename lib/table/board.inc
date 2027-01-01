;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; All that is on a table as the GPU has it: the table, its lamp, its clock and
; the board, that stand still, and the men and what is shown of their moves,
; that are put afresh for each frame anything of them is another way. What is
; asked of it is where each is, it knows nothing of the game.
;
; A (Table-desk) is a table with its lamp and no board: a class of one puts a
; board on it, ends with (:built), and has where its squares are, (:place at),
; (:at place) and (:aside black slot), and what of it is to be in the frame,
; (:ends). (Table) is the one of 64 squares, with a chess clock.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/scalar.inc")
(import "././nest/scenery.inc")
(import "././nest/turned.inc")
(import "././nest/shape.inc")
(import "class/buf/lisp.inc")
(import "./names.inc")
(import "./squares.inc")
(import "./framing.inc")

(defq
	;the most things there may be of what moves: the men are some three each
	+board_things 256
	;how far up off the board a man is, as felt under him would have him, so that light goes out of a clear one's foot
	+board_felt 0.12d
	;a mark on a square, a flat round of enamel: how big one is that says a man may go there, and one
	;that is about a man, and half how high
	+mark_small (* 0.16 (n2q +table_square)) +mark_big (* 0.46 (n2q +table_square)) +mark_high 0.2
	;how far down from the top of the squares the inlay is, and the frame, how thick a square is and
	;how round the frame's edges are
	+inlay_down 0.3 +frame_down 0.6 +tile_thick 1.5 +frame_round 1.5
	+half_turn (quat-axis-angle (doubles 0d 1d 0d) +double_pi)
	;a length of wood is turned so that its grain, that goes up y, is along x
	+along_x (quat-axis-angle (doubles 0d 0d 1d) +double_hpi)
	;the clock leans well back, its face to the board, so both chairs see it and so does one over the board; and a
	;dial's own up is out of it, with 12 along its x
	+clock_lean (quat-axis-angle (doubles 0d 0d 1d) -0.95d)
	+clock_dial (quat-mul +clock_lean +along_x)
	;what a dial shows, seconds to a turn of each hand, the hour's, the minute's and the red one
	+clock_hour 43200d +clock_minute 3600d +clock_second 60d)

(defun table-square (file rank &optional up)
	; (table-square num num [num]) -> doubles
	;the middle of a square, a1 0 0, so far up. White sits at the low z, with a on the left of
	;one that looks to z, that is the high x
	(doubles (* (- 3.5d (n2d file)) (const (n2d +table_square))) (n2d (ifn up 0)) (* (- (n2d rank) 3.5d) (const (n2d +table_square)))))

(defun table-aside (black slot)
	; (table-aside :t|:nil num) -> doubles
	;where a side's man who is taken stands, on the table behind his own edge of the board: 0 to 7 the rank
	;further off, the a file first, and 8 to 15 the one next to the board, as the ranks they began in are
	(defq z (n2d (+ +table_aside (if (< slot 8) +table_aside_next 0))))
	(doubles (first (table-square (logand slot +square_file) 0)) (const (n2d (neg +table_top_down))) (if black z (neg z))))

(defun table-lamp-made (kit)
	; (table-lamp-made scenery)
	;the lamp on the table: its foot and its stem, and its shade over what shines
	(defq at (doubles (n2d +table_lamp_x) (n2d (neg +table_top_down)) 0d))
	(. kit :put (. kit :shape (nest-turned +part_lamp_brass 36
			(list '(:to 2 36) '(:bead 3 1.5) '(:step 31) '(:ease 9 4 -0.6 -0.1) '(:bead 3 2) (list :to (+ +table_top_down +table_lamp_high -17 1) 3)
				(list :stuff +part_lamp_shade) '(:step 54) '(:bead 3 1) '(:ease 30 14 -0.2 -2.5) (list :stuff +part_lamp_brass) '(:bead 4 2) '(:dome 7))))
		at :own 75)
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_lamp_light '(44 1.5d)))) (nums-add at (doubles 0d (n2d (+ +table_top_down +table_lamp_high)) 0d)) :own 76))

(defun table-clock-at (in up along)
	; (table-clock-at in up along) -> doubles
	;a place of the clock, so far in from its face, up that from its foot, and along it
	(nums-add (const (doubles (n2d +table_clock_x) (n2d (- +table_clock_up +table_top_down)) 0d))
		(quat-vec3-rot +clock_lean (doubles (n2d in) (n2d up) (n2d along)))))

(defun table-clock-side (black in up)
	; (table-clock-side :t|:nil in up) -> doubles
	;the same, in the middle of a side's half, that is the one nearer its chair
	(table-clock-at in up (if black +table_clock_dial (neg +table_clock_dial))))

(defun table-clock-made (kit)
	; (table-clock-made scenery)
	;the clock, all that stands still of it: its case, a wedge, as the rest of it is in the table, and each side's
	;dial, with a mark to an hour, every third a big one
	(. kit :put (. kit :shape (nest-shape (nest-block +part_frame (list +table_clock_thick +table_clock_high +table_clock_long) 3)))
		(table-clock-at +table_clock_thick +table_clock_high 0) :turn +clock_lean :own 77)
	(defq face (. kit :shape (nest-turned +part_lamp_brass 32 (list '(:bead 3 1.5) '(:step 29) (list :stuff +part_clock_face) '(:dome 1))))
		marks (map (lambda (from)
				(. kit :shape (apply (const nest-shape) (map! (lambda ()
					(defq hour (+ from (!)) big (= (% hour 3) 0) turn (* (n2d hour) (const (/ +double_pi 6d))) out (if big 23.5 25.0))
					(nest-part +nest_kind_box +part_clock_hand (if big '(3.5 0.6 1.0) '(1.8 0.6 0.5))
						(list (* (n2q (cos turn)) out) 3.7d (* (n2q (sin turn)) out)) :nil :nil (quat-axis-angle (const (doubles 0d 1d 0d)) (neg turn))))
					(list) 0 6)))) '(0 6)))
	(each (lambda (black)
			(each (# (. kit :put %0 (table-clock-side black 0 +table_clock_high) :turn +clock_dial :own 78)) (cat (list face) marks)))
		'(:nil :t)))

(defun table-board-made (kit light_a1)
	; (table-board-made scenery :t|:nil)
	;the board: one slab, whose edge is the frame, so that there is no join in it, a slab of the
	;inlay over the middle of that, that shows as a line in it, and a square of its own to each square, no two
	;cut from the same of it, a1 a light one or a dark
	(defq put (lambda (shape x y z turn own) (. kit :put (. kit :shape shape) (doubles (n2d x) (n2d y) (n2d z)) :turn turn :own own))
		half_high (/ (- (n2q +table_top_down) +frame_down) 2.0) tile (/ (n2q +table_square) 2.0) deep (neg +tile_thick))
	(put (nest-shape (nest-part +nest_kind_box +part_frame (map (# (- (n2q %0) +frame_round)) (list half_high +table_frame +table_frame)) :nil :nil :nil :nil +frame_round))
		0 (- (neg half_high) +frame_down) 0 +along_x 3)
	(put (nest-shape (nest-part +nest_kind_box +part_inlay (list +table_inlay half_high +table_inlay))) 0 (- (neg half_high) +inlay_down) 0 (quat-unity) 9)
	;the grain of light ones one way, and of dark ones the other
	(defq light (nest-shape (nest-part +nest_kind_box +part_light (list +tile_thick tile tile))) dark (nest-shape (nest-part +nest_kind_box +part_dark (list +tile_thick tile tile))))
	(times 64
		(defq file (logand (!) 7) rank (>> (!) 3) pale (= (logand (+ file rank) 1) (if light_a1 0 1)))
		(. kit :put (. kit :shape (if pale light dark)) (table-square file rank deep) :turn +along_x :own (+ (!) 11))))

(defclass Table-desk (sides &optional no_lamp) :nil
	; (Table-desk (men men) [:t]) -> board
	;a table and its lamp, if the game has none of its own, and the men to come, white's and black's, each kind of man the shapes he is
	;built of, ((shape rise) ...), the first what stands on the board and each other so far up from the top of it
	(defq kit (Scenery) kinds (list))
	;each kind of man, white's and then black's, the shapes it is of and how far up each is
	(each (lambda (side)
			(defq men (list))
			(each (lambda (shapes)
					(defq up 0d)
					(push men (map (lambda ((shape rise))
							(bind '(mid half) (nest-shape-box shape))
							(defq id (. kit :shape shape))
							;the first is what the others stand on
							(if (= (!) 0) (setq up (+ (second mid) (second half))))
							(list id (+ +board_felt (if (= (!) 0) 0d (+ up (n2d rise))))))
						shapes)))
				side)
			(push kinds men))
		sides)
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_table (list +table_big +table_thick)))) (const (doubles 0d (n2d (- (neg +table_top_down) +table_thick)) 0d)) :own 5)
	(unless no_lamp (table-lamp-made kit))
	(def this :mark (map (# (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_may (list %0 +mark_high))))) (list +mark_small +mark_big))
		;how long after what took him a man who is taken goes, us
		:late 0
		;is it round, with no corners to keep in the frame as it turns
		:round :nil :kit kit :kinds kinds :gen 0 :men (Scenery) :shades (Scenery))

	(defmethod :built ()
		; (. board :built) -> board
		;all that stands still is there
		(. this :clear)
		(. this :room))

	(defmethod :ends (round)
		; (. board :ends round) -> (places places)
		;what is to be in the frame, and the same as it is turned all the way round, (table-fit-round), by an eye
		;that is so far round it
		(list *fit_places* *fit_round*))

	(defmethod :over (from to part high)
		; (. board :over from to part high) -> place
		;where one is who goes over the others, off the board or back onto it, so much of the way: up at once and
		;down at the last
		(defq k (ease-unit part) off (- (* 2d k) 1d) off (* off off))
		(nums-add (nums-add (nums-scale from (- 1d k)) (nums-scale to k)) (doubles 0d (* high (- 1d (* off off))) 0d)))

	(defmethod :room ()
		; (. board :room) -> board
		;the shared memory its shapes and its things are in
		(defq shapes (get :shapes (get :kit this)) room (+ (length (. (get :kit this) :sent)) (* +board_things (+ +nest_thing_size (* 2 (+ +nest_size +nest_link_size)))))
			bufs (map (# (buf (* %0 +int_size))) (list (length shapes) room room)))
		(unless (every (const identity) bufs) (throw "No shared memory for a table !" room))
		(buf-set (first bufs) 0 (* (length shapes) +int_size) shapes)
		(def this :shapes_buf (first bufs) :sent (rest bufs))
		this)

	(defmethod :clear ()
		; (. board :clear) -> board
		;nothing on it, nor what casts the shade of that, if it is not to itself, :shades
		(defq men (Scenery) shades (Scenery) kit (get :kit this))
		(each (# (def %0 :kinds (get :kinds kit))) (list men shades))
		(def this :men men :shades shades)
		this)

	(defmethod :man (kind black at own)
		; (. board :man kind :t|:nil at own) -> board
		;a man put at a place, his kind from 0, as one of his side stands, and his own number, that what he is cut
		;from goes by
		(defq men (get :men this) by (if black +half_turn (quat-unity)))
		(each (lambda ((id up)) (. men :put id (nums-add at (doubles 0d up 0d)) :turn by :own own))
			(elem-get (elem-get (get :kinds this) (if black 1 0)) kind))
		this)

	(defmethod :show (part at big)
		; (. board :show +part at :t|:nil) -> board
		;a mark on a square, of what a part is, small or about a man
		(. (get :men this) :put (elem-get (get :mark this) (if big 1 0)) (nums-add at (const (doubles 0d (n2d +mark_high) 0d))) :stuff part :own 1)
		this)

	(defmethod :clock (used moved black)
		; (. board :clock (secs secs) (secs secs) :t|:nil) -> board
		;what each side has used shown, if there is a clock
		this)

	(defmethod :send ()
		; (. board :send) -> board
		;all there is on it now is what the next frame has
		(def this :gen (inc (get :gen this)))
		(defq run (# (scenery-run (get :spans %0) (get :things %0)))
			sent (nest-sent (list (run (get :kit this)) (scenery-run '() '()) (run (get :men this)) (run (get :shades this)))))
		(buf-set (elem-get (get :sent this) (logand (get :gen this) 1)) 0 (* (length sent) +int_size) sent)
		this)

	(defmethod :reads ()
		; (. board :reads) -> ((buf gen) ...)
		;what a frame reads of it
		(list (list (get :shapes_buf this) 1) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this)))))

(defclass Table (sides &optional light_a1) (Table-desk sides)
	; (Table (men men) [:t]) -> board
	;a board of 64 squares on its table, with a chess clock, and no men on it; is its a1 a light square, where it is
	;a dark one in Chess
	(defq kit (get :kit this))
	(table-board-made kit light_a1)
	(table-clock-made kit)
	;the clock's hands, the hour's, the minute's and the red one, each from the middle of its dial to 12, and a button
	(def this :hands (map (# (. kit :shape (nest-shape %0))) (list (nest-part +nest_kind_box +part_clock_hand '(8.5d 0.4d 1.3d) '(6.5d 5.2d 0))
			(nest-part +nest_kind_box +part_clock_hand '(13 0.4d 0.8d) '(10 6.2d 0))
			(nest-part +nest_kind_box +part_clock_second '(15 0.3d 0.4d) '(8.5d 7.1d 0))))
		:button (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_lamp_brass '(7 6)))))
	(. this :built)

	(defmethod :place (at)
		; (. board :place at) -> doubles
		;the middle of a square
		(table-square (logand at +square_file) (>> at +square_rank_bit)))

	(defmethod :at (place)
		; (. board :at place) -> :nil | at
		;the square a place of the top of the board is on
		(defq file (n2i (floor (- 4d (/ (first place) (const (n2d +table_square))))))
			rank (n2i (floor (+ 4d (/ (third place) (const (n2d +table_square)))))))
		(and (<= 0 file 7) (<= 0 rank 7) (+ file (* rank +rank))))

	(defmethod :aside (black slot)
		; (. board :aside :t|:nil slot) -> doubles
		;where a man who is taken stands
		(table-aside black slot))

	(defmethod :clock (used moved black)
		; (. board :clock (secs secs) (secs secs) :t|:nil) -> board
		;the clock as it is when white and then black have used so long, and had as the last move was made, that the
		;red hands show, and one of them is to move, whose button is up, and the other's down
		(defq men (get :men this) up (const (doubles 0d 1d 0d)))
		(each (lambda (secs then mine)
				(each (lambda (hand turn secs)
						(. men :put hand (table-clock-side mine 0 +table_clock_high) :own 78
							:turn (quat-mul +clock_dial (quat-axis-angle up (/ (* (n2d secs) (const (neg +double_2pi))) turn)))))
					(get :hands this) (list +clock_hour +clock_minute +clock_second) (list secs secs then))
				(. men :put (get :button this) (table-clock-side mine 12 (+ (* 2 +table_clock_high) (if (eql mine black) 4 -2))) :turn +clock_lean :own 79))
			used moved '(:nil :t))
		this))
