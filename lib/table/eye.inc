;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where a table is seen from: its two chairs and the place straight over it, the
; way from one to another, the eye as it is dragged, and what square is under the
; pointer. All of it is of the app's vars, ./vars.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/scalar.inc")
(import "././math/vector.inc")
(import "././math/view.inc")
(import "././gpu/app_view.inc")
(import "./framing.inc")
(import "./board.inc")
(import "./vars.inc")

(defun table-ways (round up_to flat)
	; (table-ways round up flat) -> (out forward right up lens spread)
	;the ways of an eye in a view, and how far it sees each side of straight on. As it comes to where its lines
	;are side by side its lens is less, and so it is further off
	(bind '(w h) size)
	(defq out (doubles (* (sin round) (cos up_to)) (sin up_to) (neg (* (cos round) (cos up_to)))) forward (nums-scale out -1d)
		right (vec-norm (vec-cross-3d forward (doubles 0d 1d 0d))) lens (* +lens (- 1d (* flat (- 1d +lens_left)))))
	(list out forward right (vec-cross-3d right forward) lens (view-spread lens w h)))

(defun table-fit-eased (lens)
	; (table-fit-eased lens) -> (across high off)
	;on the way from what was seen as a swing began to what will be at its end, straight, with no look at what is
	;in the frame between: for a board with no corners to come out of it
	(enum-bind +swing swing began was to had)
	(bind '(out forward right up lens_to spread) (apply (const table-ways) to))
	(bind '(across high off) (table-fit right up forward spread lens_to (first (. board :ends (first to)))))
	(defq on (map (# (+ %0 (* swing_by (- %1 %0)))) had (list across high (* off lens_to))))
	(list (first on) (second on) (/ (third on) lens)))

(defun table-eye ()
	; (table-eye) -> (eye forward right up high flat)
	;where the eye is, its ways, how high what it sees is, and are its lines side by side. All of the board is
	;in the frame, (table-fit), and then as much nearer or further as the wheel has it. When its lines are side by
	;side it sees as much as it did at the last before, so nothing jumps
	(bind '(out forward right up lens spread) (table-ways round_by up_by flat_by))
	(defq flat (= flat_by 1d) is (doubles round_by up_by flat_by spread round_off))
	(unless (eql is fit_of)
		(setq fit_of is)
		(cond
			((and swing (get :round board)) (setq fit (table-fit-eased lens)))
			(:t (bind '(places places_round) (. board :ends round_by))
				(setq fit (table-fit right up forward spread lens places))
				(if (> round_off 0d)
					(setq fit (map (# (+ %0 (* round_off (- %1 %0)))) fit (table-fit right up forward spread lens places_round)))))))
	(bind '(across high off) fit)
	(defq off (* off near_by) middle (nums-add (nums-scale right across) (nums-scale up high)))
	(list (nums-add middle (nums-scale out (if flat +flat_off off))) forward right up (if flat (* off lens) lens) flat))

(defun table-stir ()
	; (table-stir)
	;the picture is another from now, and drawn as one that moves for a while
	(setq stir_till (+ (pii-time) +stir_time)))

(defun table-settle ()
	; (table-settle)
	;the picture is another from now, and nothing in it goes on moving: all of it, smooth, at once
	(setq stir_till 0 still_time 0))

(defun table-square-place (at)
	; (table-square-place at) -> doubles
	(. board :place at))

(defun table-ray (msg)
	; (table-ray msg) -> (from way)
	;the line of sight a mouse event of the picture is on
	(bind '(x y) (app-stick msg)) (bind '(w h) size) (bind '(eye forward right up high flat) (table-eye))
	(defq to (nums-add (nums-scale right (* x (view-spread high w h))) (nums-scale up (* y high))))
	(if flat (list (nums-add eye to) forward) (list eye (nums-add forward to))))

(defun table-box-span (from way lo hi)
	; (table-box-span from way lo hi) -> :nil | t
	;how far on a line goes into a box
	(defq in 0d out 100000d)
	(each (lambda (f w l h)
			(cond
				((< (abs w) (const (/ 1d 100000d))) (unless (<= l f h) (setq out -1d)))
				(:t (defq a (/ (- l f) w) b (/ (- h f) w))
					(setq in (max in (min a b)) out (min out (max a b))))))
		from way lo hi)
	(if (<= in out) in))

(defun table-met (from way)
	; (table-met from way) -> :nil | place
	;where a ray that goes down comes to the top of the board, or to that on and on past its edges
	(if (< (second way) 0d) (nums-add from (nums-scale way (/ (second from) (neg (second way)))))))

(defun table-drag-way (msg)
	; (table-drag-way msg) -> 1d | -1d
	;which way the board turns as it is dragged to the right by where a mouse event is, so that what is held
	;goes with the hand: the half of it beyond its middle one way, and the half this side of that the other
	(bind '(from way) (table-ray msg))
	(defq p (table-met from way))
	(if (and p (< (- (* (third p) (cos round_by)) (* (first p) (sin round_by))) 0d)) 1d -1d))

(defun table-square-seen (msg &optional drop)
	; (table-square-seen msg [:t]) -> :nil | at
	;the square a mouse event is on: that of the man who is seen there, or that of the board. A man of the side
	;to move is always himself, but where one is let go of, drop; of any other it is the board behind him, if the
	;man that is picked may go there and may not to that of this one
	(bind '(from way) (table-ray msg))
	(defq half (get :man_half game) near 100000d man_at :nil board_at :nil)
	(each! (lambda ()
			(defq at (!) man (if (bits? at +off_board) 0 (. match :man at)))
			(when (/= man 0)
				(defq place (table-square-place at) foot (doubles half 0d half)
					t (table-box-span from way (nums-sub place foot) (nums-add place (doubles half (n2d (elem-get (get :man_highs game) (dec (logand man +man_kind)))) half))))
				(and t (< t near) (setq near t man_at at))))
		'() 0 +squares)
	(if (defq p (table-met from way)) (setq board_at (. board :at p)))
	(defq may (# (and picked %0 (nempty? (. match :to picked %0)))))
	(cond
		((may man_at) man_at)
		((and man_at (not drop) (eql (bits? (. match :man man_at) +man_black) (. match :black?))) man_at)
		((may board_at) board_at)
		(man_at)
		(board_at)))

(defun table-dragged? (at)
	; (table-dragged? (x y)) -> :t | :nil
	;has the pointer gone so far since it was pressed that a man is taken along by it, and it is no press alone
	(> (vec-length (apply (const doubles) (map (const -) at pressed_at))) +drag_least))

(defun table-seat-of-sides ()
	; (table-seat-of-sides) -> +seat
	;the chair to sit in by who plays: white's, unless only black is a person
	(if (and (= (first sides) +by_machine) (= (second sides) +by_person)) +seat_black +seat_white))

(defun table-turn-near (turn)
	; (table-turn-near turn) -> turn
	;the same way round, no more than half of one from none
	(- turn (* (floor (+ (/ turn +double_2pi) 0.5d)) +double_2pi)))

(defun table-seat-round (to)
	; (table-seat-round +seat) -> turn
	(if (= to +seat_black) +double_pi 0d))

(defun table-seat-keep ()
	; (table-seat-keep)
	;the eye has been dragged: how it is turned from its chair, if it is in one, is kept
	(when (<= from +seat_black)
		(setq seat from sat_round (table-turn-near (- round_by (table-seat-round from))) sat_up up_by)))

(defun table-seat-view (to)
	; (table-seat-view +seat) -> (round up flat)
	;where the eye is in a chair, turned as it was left. One that was dragged round to the other's side is there
	;already as the other is sat in
	(and (/= to seat) (> (abs sat_round) +double_hpi) (setq sat_round (table-turn-near (+ sat_round +double_pi))))
	(setq seat to)
	(list (+ (table-seat-round to) sat_round) sat_up 0d))

(defun table-view (to &optional slow)
	; (table-view +seat [:t])
	;the eye gone to one of the views, or on its way there, the shorter way round, or, half way round, by the side
	;the lamp is not on
	(bind '(round up flat) (if (= to +seat_over) (list 0d +over_up 1d) (table-seat-view to)))
	(defq by (table-turn-near (- round round_by))
		by (if (and (> (abs by) +swing_half) (< (sin (+ round_by (* by 0.5d))) 0d)) (- by (if (> by 0d) +double_2pi (neg +double_2pi))) by)
		round (+ round_by by))
	;when it began, where it was and where it goes, and what was seen then, (+swing)
	(defq had (if fit (list (first fit) (second fit) (* (third fit) (elem-get (table-ways round_by up_by flat_by) 4)))))
	(setq from to unflat :nil swing_by 0d swing (if slow (list (pii-time) (list round_by up_by flat_by) (list round up flat) had)))
	(unless slow (setq round_by round up_by up flat_by flat round_off 0d))
	(. *view* :set_selected (find to (get :seats game)))
	(if swing (table-stir) (table-settle)))

(defun table-swing ()
	; (table-swing)
	;the eye on its way to a view, begun and ended gently
	(enum-bind +swing swing began was to)
	(defq part (min 1d (/ (n2d (- (pii-time) began)) (const (n2d +swing_time)))) k (* part part (- 3d (* 2d part))))
	(bind '(round up flat) (map (# (+ %0 (* k (- %1 %0)))) was to))
	(setq round_by round up_by up flat_by flat swing_by k
		round_off (if (> (abs (- (first to) (first was))) +double_hpi) (ease-unit (/ (min part (- 1d part)) +swing_out)) 0d))
	(if (= part 1d) (setq round_by (first to) up_by (second to) flat_by (third to) swing :nil))
	(if swing (table-stir) (table-settle)))

(defun table-unflat ()
	; (table-unflat)
	;the lines of sight that were side by side, straight over the board, on their way to those of an eye
	(enum-bind +unflat unflat began was)
	(defq part (min 1d (/ (n2d (- (pii-time) began)) (const (n2d +unflat_time)))))
	(setq flat_by (* was (- 1d (ease-unit part))))
	(if (= part 1d) (setq unflat :nil flat_by 0d))
	(table-stir))
