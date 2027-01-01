;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Chess, all that is on the table as the GPU has it: the table and the
; board, that stand still, and the men and what is shown of their moves,
; that are put afresh for each frame anything of them is another way. What
; is asked of it is where each is, it knows nothing of the game.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nest/scenery.inc")
(import "class/buf/lisp.inc")
(import "./pieces.inc")

(defq
	;the most things there may be of what moves: the men are some three each
	+board_things 256
	;how far up off the board a man is, as felt under him would have him, so that light goes out of a clear one's foot
	+board_felt (n2d 0.12)
	;a mark on a square, a flat round of enamel: how big one is that says a man may go there, and one
	;that is about a man, and half how high
	+mark_small (* 0.16 (n2q +set_square)) +mark_big (* 0.46 (n2q +set_square)) +mark_high 0.2
	;how far down from the top of the squares the inlay is, and the frame, how thick a square is and
	;how round the frame's edges are
	+inlay_down 0.3 +frame_down 0.6 +tile_thick 1.5 +frame_round 1.5
	+half_turn (quat-axis-angle (doubles +double_0 +double_1 +double_0) +double_pi)
	;a length of wood is turned so that its grain, that goes up y, is along x
	+along_x (quat-axis-angle (doubles +double_0 +double_0 +double_1) +double_hpi))

(defun square-at (file rank &optional up)
	; (square-at num num [num]) -> doubles
	;the middle of a square, a1 0 0, so far up. White sits at the low z, with a on the left of
	;one that looks to z, that is the high x
	(doubles (* (- (const (n2d 3.5)) (n2d file)) (const (n2d +set_square))) (n2d (ifn up 0)) (* (- (n2d rank) (const (n2d 3.5))) (const (n2d +set_square)))))

(defun lamp-made (kit)
	; (lamp-made scenery)
	;the lamp on the table: its foot and its stem, and its shade over what shines
	(defq at (doubles (n2d +set_lamp_x) (n2d (neg +set_table_down)) +double_0))
	(. kit :put (. kit :shape (nest-turned +part_lamp_brass 36
			(list '(:to 2 36) '(:bead 3 1.5) '(:step 31) '(:ease 9 4 -0.6 -0.1) '(:bead 3 2) (list :to (+ +set_table_down +set_lamp_high -17 1) 3)
				(list :stuff +part_lamp_shade) '(:step 54) '(:bead 3 1) '(:ease 30 14 -0.2 -2.5) (list :stuff +part_lamp_brass) '(:bead 4 2) '(:dome 7))))
		at :own 75)
	(. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_lamp_light '(44 1.5)))) (nums-add at (doubles +double_0 (n2d (+ +set_table_down +set_lamp_high)) +double_0)) :own 76))

(defun board-made (kit)
	; (board-made scenery)
	;the table, and the board: one slab, whose edge is the frame, so that there is no join in it, a slab of the
	;inlay over the middle of that, that shows as a line in it, and a square of its own to each square, no two
	;cut from the same of it
	(defq put (lambda (shape x y z turn own) (. kit :put (. kit :shape shape) (doubles (n2d x) (n2d y) (n2d z)) :turn turn :own own))
		half_high (/ (- (n2q +set_table_down) +frame_down) 2.0) tile (/ (n2q +set_square) 2.0) deep (neg +tile_thick))
	(put (nest-shape (nest-part +nest_kind_rod +part_table (list +set_table_big +set_table_thick))) 0 (- (neg +set_table_down) +set_table_thick) 0 (quat-unity) 5)
	(put (nest-shape (nest-part +nest_kind_box +part_frame (map (# (- (n2q %0) +frame_round)) (list half_high +set_frame +set_frame)) :nil :nil :nil :nil +frame_round))
		0 (- (neg half_high) +frame_down) 0 +along_x 3)
	(put (nest-shape (nest-part +nest_kind_box +part_inlay (list +set_inlay half_high +set_inlay))) 0 (- (neg half_high) +inlay_down) 0 (quat-unity) 9)
	;the grain of light ones one way, and of dark ones the other
	(defq light (nest-shape (nest-part +nest_kind_box +part_light (list +tile_thick tile tile))) dark (nest-shape (nest-part +nest_kind_box +part_dark (list +tile_thick tile tile))))
	(times 64
		(defq file (logand (!) 7) rank (>> (!) 3) pale (= (logand (+ file rank) 1) 1))
		(. kit :put (. kit :shape (if pale light dark)) (square-at file rank deep) :turn +along_x :own (+ (!) 11)))
	(lamp-made kit))

(defclass Board (design) :nil
	; (Board design) -> board
	;a board on its table with no men on it, those to come of a design, ./pieces.inc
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
		(piece-sides design))
	(board-made kit)
	(def this :mark (map (# (. kit :shape (nest-shape (nest-part +nest_kind_rod +part_may (list %0 +mark_high))))) (list +mark_small +mark_big))
		:kit kit :kinds kinds :gen 0 :men (Scenery))
	(. this :clear)
	(. this :room)

	(defmethod :room ()
		; (. board :room) -> board
		;the shared memory its shapes and its things are in
		(defq shapes (get :shapes (get :kit this)) room (+ (length (. (get :kit this) :sent)) (* +board_things (+ +nest_thing_size (* 2 (+ +nest_size +nest_link_size)))))
			bufs (map (# (buf (* %0 +int_size))) (list (length shapes) room room)))
		(unless (every (const identity) bufs) (throw "Chess, no shared memory for its board !" room))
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
		;a man put at a place, a +piece, as one of its side stands, and its own number, that what it is cut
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
