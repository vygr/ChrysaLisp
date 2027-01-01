;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; All that is on a table as the GPU has it: the table, its lamp, its clock and
; the board, that stand still, and the men and what is shown of their moves,
; that are put afresh for each frame anything of them is another way. What is
; asked of it is where each is, it knows nothing of the game.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././nest/scenery.inc")
(import "././nest/turned.inc")
(import "././nest/shape.inc")
(import "class/buf/lisp.inc")
(import "./names.inc")

(defq
	;the most things there may be of what moves: the men are some three each
	+board_things 256
	;how far up off the board a man is, as felt under him would have him, so that light goes out of a clear one's foot
	+board_felt (n2d 0.12)
	;a mark on a square, a flat round of enamel: how big one is that says a man may go there, and one
	;that is about a man, and half how high
	+mark_small (* 0.16 (n2q +table_square)) +mark_big (* 0.46 (n2q +table_square)) +mark_high 0.2
	;how far down from the top of the squares the inlay is, and the frame, how thick a square is and
	;how round the frame's edges are
	+inlay_down 0.3 +frame_down 0.6 +tile_thick 1.5 +frame_round 1.5
	+half_turn (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_pi)
	;a length of wood is turned so that its grain, that goes up y, is along x
	+along_x (quat-axis-angle (doubles +double_0 +double_0 +double_1) +double_hpi)
	;the clock leans well back, its face to the board, so both chairs see it and so does one over the board; and a
	;dial's own up is out of it, with 12 along its x
	+clock_lean (quat-axis-angle (doubles +double_0 +double_0 +double_1) (n2d -0.95))
	+clock_dial (quat-mul +clock_lean +along_x)
	;what a dial shows, seconds to a turn of each hand, the hour's, the minute's and the red one
	+clock_hour (n2d 43200) +clock_minute (n2d 3600) +clock_second (n2d 60))

(defun table-square (file rank &optional up)
	; (table-square num num [num]) -> doubles
	;the middle of a square, a1 0 0, so far up. White sits at the low z, with a on the left of
	;one that looks to z, that is the high x
	(doubles (* (- (const (n2d 3.5)) (n2d file)) (const (n2d +table_square))) (n2d (ifn up 0)) (* (- (n2d rank) (const (n2d 3.5))) (const (n2d +table_square)))))

(defun table-aside (black slot)
	; (table-aside :t|:nil num) -> doubles
	;where a side's man who is taken stands, on the table behind his own edge of the board: 0 to 7 the rank
	;further off, the a file first, and 8 to 15 the one next to the board, as the ranks they began in are
	(defq z (n2d (+ +table_aside (if (< slot 8) +table_aside_next 0))))
	(doubles (first (table-square (logand slot 7) 0)) (const (n2d (neg +table_top_down))) (if black z (neg z))))

(defun table-lamp-made (kit)
	; (table-lamp-made scenery)
	;the lamp on the table: its foot and its stem, and its shade over what shines
	(defq at (doubles (n2d +table_lamp_x) (n2d (neg +table_top_down)) +double_0))
	(. kit :put (. kit :shape (nest-turned +part_lamp_brass 36
			(list '(:to 2 36) '(:bead 3 1.5) '(:step 31) '(:ease 9 4 -0.6 -0.1) '(:bead 3 2) (list :to (+ +table_top_down +table_lamp_high -17 1) 3)
				(list :stuff +part_lamp_shade) '(:step 54) '(:bead 3 1) '(:ease 30 14 -0.2 -2.5) (list :stuff +part_lamp_brass) '(:bead 4 2) '(:dome 7))))
		at :own 75)
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_lamp_light '(44 1.5)))) (nums-add at (doubles +double_0 (n2d (+ +table_top_down +table_lamp_high)) +double_0)) :own 76))

(defun table-clock-at (in up along)
	; (table-clock-at in up along) -> doubles
	;a place of the clock, so far in from its face, up that from its foot, and along it
	(nums-add (const (doubles (n2d +table_clock_x) (n2d (- +table_clock_up +table_top_down)) +double_0))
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
					(defq hour (+ from (!)) big (= (% hour 3) 0) turn (* (n2d hour) (const (/ +double_pi (n2d 6)))) out (if big 23.5 25.0))
					(nest-part +nest_kind_box +part_clock_hand (if big '(3.5 0.6 1.0) '(1.8 0.6 0.5))
						(list (* (n2q (cos turn)) out) 3.7 (* (n2q (sin turn)) out)) :nil :nil (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (neg turn))))
					(list) 0 6)))) '(0 6)))
	(each (lambda (black)
			(each (# (. kit :put %0 (table-clock-side black 0 +table_clock_high) :turn +clock_dial :own 78)) (cat (list face) marks)))
		'(:nil :t)))

(defun table-board-made (kit light_a1)
	; (table-board-made scenery :t|:nil)
	;the table, and the board: one slab, whose edge is the frame, so that there is no join in it, a slab of the
	;inlay over the middle of that, that shows as a line in it, and a square of its own to each square, no two
	;cut from the same of it, a1 a light one or a dark
	(defq put (lambda (shape x y z turn own) (. kit :put (. kit :shape shape) (doubles (n2d x) (n2d y) (n2d z)) :turn turn :own own))
		half_high (/ (- (n2q +table_top_down) +frame_down) 2.0) tile (/ (n2q +table_square) 2.0) deep (neg +tile_thick))
	(put (nest-shape (nest-part +nest_kind_rod +part_table (list +table_big +table_thick))) 0 (- (neg +table_top_down) +table_thick) 0 (quat-unity) 5)
	(put (nest-shape (nest-part +nest_kind_box +part_frame (map (# (- (n2q %0) +frame_round)) (list half_high +table_frame +table_frame)) :nil :nil :nil :nil +frame_round))
		0 (- (neg half_high) +frame_down) 0 +along_x 3)
	(put (nest-shape (nest-part +nest_kind_box +part_inlay (list +table_inlay half_high +table_inlay))) 0 (- (neg half_high) +inlay_down) 0 (quat-unity) 9)
	;the grain of light ones one way, and of dark ones the other
	(defq light (nest-shape (nest-part +nest_kind_box +part_light (list +tile_thick tile tile))) dark (nest-shape (nest-part +nest_kind_box +part_dark (list +tile_thick tile tile))))
	(times 64
		(defq file (logand (!) 7) rank (>> (!) 3) pale (= (logand (+ file rank) 1) (if light_a1 0 1)))
		(. kit :put (. kit :shape (if pale light dark)) (table-square file rank deep) :turn +along_x :own (+ (!) 11)))
	(table-lamp-made kit)
	(table-clock-made kit))

(defclass Table (sides &optional light_a1) :nil
	; (Table (men men) [:t]) -> board
	;a board on its table with no men on it, those to come, white's and black's, each kind of man the shapes he is
	;built of, ((shape rise) ...), the first what stands on the board and each other so far up from the top of it;
	;and is its a1 a light square, where it is a dark one in Chess
	(defq kit (Scenery) kinds (list))
	;each kind of man, white's and then black's, the shapes it is of and how far up each is
	(each (lambda (side)
			(defq men (list))
			(each (lambda (shapes)
					(defq up +double_0)
					(push men (map (lambda ((shape rise))
							(bind '(mid half) (nest-shape-box shape))
							(defq id (. kit :shape shape))
							;the first is what the others stand on
							(if (= (!) 0) (setq up (+ (second mid) (second half))))
							(list id (+ +board_felt (if (= (!) 0) +double_0 (+ up (n2d rise))))))
						shapes)))
				side)
			(push kinds men))
		sides)
	(table-board-made kit light_a1)
	(def this :mark (map (# (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_may (list %0 +mark_high))))) (list +mark_small +mark_big))
		;the clock's hands, the hour's, the minute's and the red one, each from the middle of its dial to 12, and a button
		:hands (map (# (. kit :shape (nest-shape %0))) (list (nest-part +nest_kind_box +part_clock_hand '(8.5 0.4 1.3) '(6.5 5.2 0))
			(nest-part +nest_kind_box +part_clock_hand '(13 0.4 0.8) '(10 6.2 0))
			(nest-part +nest_kind_box +part_clock_second '(15 0.3 0.4) '(8.5 7.1 0))))
		:button (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_lamp_brass '(7 6))))
		:kit kit :kinds kinds :gen 0 :men (Scenery))
	(. this :clear)
	(. this :room)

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
		;nothing on it
		(defq men (Scenery) kit (get :kit this))
		(def men :kinds (get :kinds kit))
		(def this :men men)
		this)

	(defmethod :man (kind black at own)
		; (. board :man kind :t|:nil at own) -> board
		;a man put at a place, his kind from 0, as one of his side stands, and his own number, that what he is cut
		;from goes by
		(defq men (get :men this) by (if black +half_turn (quat-unity)))
		(each (lambda ((id up)) (. men :put id (nums-add at (doubles +double_0 up +double_0)) :turn by :own own))
			(elem-get (elem-get (get :kinds this) (if black 1 0)) kind))
		this)

	(defmethod :show (part at big)
		; (. board :show +part at :t|:nil) -> board
		;a mark on a square, of what a part is, small or about a man
		(. (get :men this) :put (elem-get (get :mark this) (if big 1 0)) (nums-add at (const (doubles +double_0 (n2d +mark_high) +double_0))) :stuff part :own 1)
		this)

	(defmethod :clock (used moved black)
		; (. board :clock (secs secs) (secs secs) :t|:nil) -> board
		;the clock as it is when white and then black have used so long, and had as the last move was made, that the
		;red hands show, and one of them is to move, whose button is up, and the other's down
		(defq men (get :men this) up (const (doubles +double_0 +double_1 +double_0)))
		(each (lambda (secs then mine)
				(each (lambda (hand turn secs)
						(. men :put hand (table-clock-side mine 0 +table_clock_high) :own 78
							:turn (quat-mul +clock_dial (quat-axis-angle up (/ (* (n2d secs) (const (neg +double_2pi))) turn)))))
					(get :hands this) (list +clock_hour +clock_minute +clock_second) (list secs secs then))
				(. men :put (get :button this) (table-clock-side mine 12 (+ (* 2 +table_clock_high) (if (eql mine black) 4 -2))) :turn +clock_lean :own 79))
			used moved '(:nil :t))
		this)

	(defmethod :send ()
		; (. board :send) -> board
		;all there is on it now is what the next frame has
		(def this :gen (inc (get :gen this)))
		(defq kit (get :kit this) men (get :men this)
			sent (nest-sent (list (scenery-run (get :spans kit) (get :things kit)) (scenery-run '() '()) (scenery-run (get :spans men) (get :things men)))))
		(buf-set (elem-get (get :sent this) (logand (get :gen this) 1)) 0 (* (length sent) +int_size) sent)
		this)

	(defmethod :reads ()
		; (. board :reads) -> ((buf gen) ...)
		;what a frame reads of it
		(list (list (get :shapes_buf this) 1) (list (elem-get (get :sent this) (logand (get :gen this) 1)) (get :gen this))))
	)
