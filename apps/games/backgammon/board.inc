;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon's board on its table, lib/table/board.inc: a case cut out of one
; block, its two halves with the points let in, the bar between them, and a tray
; down each side: white's men and black's go off into the one on the right, stood on
; their edges, and the dice wait in the other. And the men.
;
; The top of what is played on is at 0. White sits at the low z, and his home is the
; quarter on his right, the low x, his first point the furthest out.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/table/board.inc")
(import "lib/table/play_match.inc")
(import "./match.inc")
(import "./dice.inc")

(defq
	;how far apart the points are, half the bar, how far out the halves go, and how deep the quarters are
	+point_wide 30 +bar_half 16 +half_out 196 +quarter_deep 160
	;the trays, from and to how far out, and how far down the floor of one is
	+tray_in 204 +tray_out 238 +tray_down 15
	;half the case, how high its edge is, and how round
	+case_x 246 +case_z 170 +case_high 10 +case_round 2
	;a point: half how wide it is at its foot, and how long; how much wider the line of inlay about it is, and how far
	;up each of them is off the field, half how thick they are and how round
	+point_half 13.2d +point_long 136d +point_line 1.1d +point_up 0.14d +point_line_up 0.06d +point_thick 0.5d
	;how many men go in a row on a point, and on the bar, before the next are on top of those; how far out the first
	;of them is from the edge, how far on the next, and where the first on the bar is and how far on the next
	+men_row 5 +men_bar_row 4 +men_first 14.4d +men_next 28.4d +bar_first 30d +bar_next 29d
	;a man: how many times as big as he is drawn, half how wide he then is, and how high
	+man_scale 3.65d +man_half 13.6d +man_high 6.1d
	;how much of its height a man off the board is stood in of the tray, where the first of them is, and how far on the next
	+off_up 0.4d +off_first 152d +off_next 6.4d
	;how high one is carried who goes over others, of what he would be at another board
	+carry 0.5d)

;of the board's own: the field under the points, the dice and their pips
(enums +part +part_size
	(enum field die pip))

(defun man-made ()
	; (man-made) -> shape
	;turned, in the sizes of a square of 10: an edge with a line of trim about it, a ring of that on his top round what
	;is let in
	(nest-turned +part_white_body 3.55 (list '(:to 0.14 3.7) '(:to 0.46 3.7) (list :stuff +part_white_trim) '(:bead 0.3 0.12) (list :stuff +part_white_body)
		'(:to 0.46 3.7) '(:to 0.14 3.55) '(:step 2.5) (list :stuff +part_white_trim) '(:bead 0.16 0.08) (list :stuff +part_white_jewel) '(:step 2.42) '(:dome 0.14))))

(defun point-made (stuff wide high)
	; (point-made stuff wide high) -> shape
	;a wedge let into the field, its foot at the low z: so much wider each way, its top so high
	(defq half (+ +point_half wide) long (+ (* +point_long 0.5d) (* wide 2d)))
	(bind '(x & z) (vec-norm (doubles (* long 2d) 0d half)))
	(nest-shape (nest-planes stuff (doubles 0d (- high +point_thick) 0d) (list half +point_thick long) 0
		(list (list (doubles x 0d z) (* z long)) (list (doubles (neg x) 0d z) (* z long))
			(list (const (doubles 0d 1d 0d)) +point_thick) (list (const (doubles 0d 0d -1d)) long)))))

(defun case-made ()
	; (case-made) -> shape
	;the block, and what is cut out of it: the two halves and the trays, each side's its own
	(defq cut (lambda (x0 x1 z0 z1 down)
		(nest-shape (nest-part +nest_kind_box +part_frame (list (* (n2d (- x1 x0)) 0.5d) (* (n2d (+ down +case_high +case_high)) 0.5d) (* (n2d (- z1 z0)) 0.5d))
			(list (* (n2d (+ x0 x1)) 0.5d) (- (* (n2d (+ down +case_high +case_high)) 0.5d) (n2d down)) (* (n2d (+ z0 z1)) 0.5d)))))
		half_high (* (n2d (+ +case_high +table_top_down)) 0.5d) round (n2d +case_round))
	(nest-solid
		(list (nest-shape (nest-part +nest_kind_box +part_frame (map (# (- (n2d %0) round)) (list +case_x half_high +case_z))
			(list 0 (- (n2d +case_high) half_high) 0) :nil :nil :nil round)))
		(list (cut +bar_half +half_out (neg +quarter_deep) +quarter_deep 1) (cut (neg +half_out) (neg +bar_half) (neg +quarter_deep) +quarter_deep 1)
			(cut +tray_in +tray_out (neg +quarter_deep) -4 +tray_down) (cut +tray_in +tray_out 4 +quarter_deep +tray_down)
			(cut (neg +tray_out) (neg +tray_in) (neg +quarter_deep) -4 +tray_down) (cut (neg +tray_out) (neg +tray_in) 4 +quarter_deep +tray_down))))

(defun point-x (point)
	; (point-x point) -> double
	;how far across a point of white's count is
	(defq in (if (<= 7 point 18) (if (<= point 12) (- point 7) (- 18 point)) (if (<= point 6) (- 6 point) (- point 19)))
		x (+ (const (+ (n2d +bar_half) (* (n2d +point_wide) 0.5d))) (* (n2d in) (const (n2d +point_wide)))))
	(if (<= 7 point 18) x (neg x)))

(defun on-edge (z)
	; (on-edge z) -> quat
	;a man on his edge in a tray
	(quat-axis-angle (const (doubles 1d 0d 0d)) z))

(defq *bg_ends* (apply (const cat) (map (lambda (up)
		(map (lambda ((x z)) (doubles (n2d (* x +case_x)) (n2d up) (n2d (* z +case_z)))) '((-1 -1) (1 -1) (-1 1) (1 1))))
		(list (neg +table_top_down) (* +case_high 2))))
	*bg_ends_round* (table-fit-round *bg_ends*))

(defclass Board () (Table-desk '())
	; (Board) -> board
	(defq kit (get :kit this) field (n2d (/ (- +half_out +bar_half) 2)) scaled (nest-scaled (man-made) +man_scale (# %0)))
	(. kit :put (. kit :shape (case-made)) (const (doubles 0d 0d 0d)) :own 3)
	(each (# (. kit :put (. kit :shape (nest-shape (nest-part +nest_kind_box +part_field (list field 0.6d +quarter_deep)))) (doubles (* %0 (+ field (const (n2d +bar_half)))) -0.6d 0d) :own 21)) '(-1d 1d))
	(defq line (. kit :shape (point-made +part_inlay +point_line +point_line_up)) light (. kit :shape (point-made +part_light 0d +point_up)) dark (. kit :shape (point-made +part_dark 0d +point_up)) mid (- (n2d +quarter_deep) (* +point_long 0.5d) 0.5d))
	(each! (lambda ()
			(defq point (!) near (<= point 12))
			(each (# (. kit :put %0 (doubles (point-x point) 0d (if near (neg mid) mid)) :turn (if near (quat-unity) +half_turn) :own (+ point 30)))
				(list line (if (= (logand point 1) 0) light dark))))
		'() 1 (inc +at_points))
	(def this :round :nil :dice (list) :cube (. kit :shape (die-made +part_die +part_pip))
		:discs (list (. kit :shape scaled) (. kit :shape (nest-scaled (man-made) +man_scale (# (+ %0 (const (- +part_black_body +part_white_body))))))))
	(. this :built)

	(defmethod :ends (round)
		; (. board :ends round) -> (places places)
		(list *bg_ends* *bg_ends_round*))

	(defmethod :place (spot)
		; (. board :place at) -> doubles
		;where a man on a square is, so many up in the pile there, +at_up
		(defq at (logand spot +at_mask) up (>> spot +at_up))
		(cond
			((<= 1 at +at_points)
				(defq z (- (const (- (n2d +quarter_deep) +men_first)) (* (n2d (% up +men_row)) +men_next)))
				(doubles (point-x at) (* (n2d (/ up +men_row)) +man_high) (if (<= at 12) (neg z) z)))
			((<= +at_bar_white at +at_bar_black)
				(defq z (+ +bar_first (* (n2d (% up +men_bar_row)) +bar_next)))
				(doubles 0d (+ (const (n2d +case_high)) (* (n2d (/ up +men_bar_row)) +man_high)) (if (= at +at_bar_white) (neg z) z)))
			((= at +at_dice) (const (doubles 0d 0d 0d)))
			(:t (defq z (- +off_first (* (n2d up) +off_next)))
				(doubles (const (* -0.5d (n2d (+ +tray_in +tray_out)))) 0d (if (= at +at_off_white) (neg z) z)))))

	(defmethod :at (place)
		; (. board :at place) -> :nil | at
		(bind '(x & z) place)
		(defq out (abs x))
		(cond
			((or (> out (const (n2d +case_x))) (> (abs z) (const (n2d +case_z)))) :nil)
			((<= out (const (n2d +bar_half))) (if (< z 0d) +at_bar_white +at_bar_black))
			((> out (const (n2d +half_out))) (cond ((> x 0d) +at_dice) ((< z 0d) +at_off_white) (+at_off_black)))
			(:t (defq in (min 5 (n2i (/ (- out (const (n2d +bar_half))) (const (n2d +point_wide))))))
				(if (< z 0d) (if (< x 0d) (- 6 in) (+ 7 in)) (if (> x 0d) (- 18 in) (+ 19 in))))))

	(defmethod :over (from to part high)
		; (. board :over from to part high) -> place
		(.super this :over from to part (* high +carry)))

	(defmethod :man (kind black at own)
		; (. board :man kind :t|:nil at own) -> board
		;one on his way to a tray, or from it, is on his edge by how near it he is
		(defq on (max 0d (min 1d (/ (- (neg (first at)) (const (n2d +half_out))) (const (n2d (- +tray_in +half_out)))))))
		(. (get :men this) :put (elem-get (get :discs this) (if black 1 0)) (nums-add at (doubles 0d +board_felt (* +man_high -0.5d on))) :turn (on-edge (* on +double_hpi)) :own own)
		this)

	(defmethod :show (part at big)
		; (. board :show +part at :t|:nil) -> board
		;a mark about the one on top who is picked, about one of the other side's who would be hit, or where a man would
		;be next, on his own side's as well
		(defq square (. this :at at) many (. match :many square) hit (and (= part +part_take) (nql (< many 0) (. match :black?))) picked_up (= part +part_picked) many (abs many))
		(unless (or (= square +at_off_white) (= square +at_off_black))
			(.super this :show (if (or hit picked_up) part +part_may) (. this :place (+ square (<< (cond (hit 0) (picked_up (dec many)) (many)) +at_up))) (or hit picked_up)))
		this)

	(defmethod :send ()
		; (. board :send) -> board
		;and the dice
		(each (lambda ((place turn)) (. (get :men this) :put (get :cube this) place :turn turn :own 20)) (get :dice this))
		(.super this :send)))
