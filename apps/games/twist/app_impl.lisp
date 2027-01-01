(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/table/play.inc")
(import "lib/task/away.inc")
(import "service/audio/app.inc")
(import "./match.inc")
(import "./board.inc")
(import "./sets.inc")

(enums +event +event_size
	(enum kind solve))

;the mailbox of its own: what a solver says
(enums +select +select_size
	(enum solver))

;a turn that is seen: the layer, (way low high), from what angle to what, the turn it is or :nil for one that goes
;back, when it began and how long it takes
(enums +spun 0
	(enum way low high from to turn began takes))

;a layer that is held: where on the puzzle it was pressed and the axis of that side, and once it is dragged the axis it
;turns about, its place along that, how far round the hand has gone and how far the layer has, and which quarter it is by
(enums +held 0
	(enum place side axis at hand angle quarter))

(defq +square ''((640 640) (840 840) (1040 1040)) +square_small ''(640 640)
	;how long a quarter of a turn takes: one made by hand, one of a game that plays itself, one let go of, and one of many that are gone through; and a
	;half takes so much more. And how many are gone through before it is come to at once
	+turn_time 230000 +turn_slow 700000 +turn_pulled 190000 +turn_quick 75000 +turn_half 1.5d +turn_many 70
	;a layer is held to each quarter by its magnets: how hard it clings to one, and runs on to the next once past the
	;middle; how much of a quarter it is dragged before they take it on to the next as it is let go of; how much of
	;its time it takes to come to rest against them, and how far it bounces from there, an angle
	+magnet 1.9d +magnet_on 0.3d +magnet_rest 0.72d +magnet_bounce 0.03d
	;how far a tile is dragged, of half a side, before it is known which way
	+drag_known 0.1d
	;how far the puzzle is turned in the hand by a drag over half the picture, and how it is held to begin with
	+spin_by 2.6d *spin_first* (quat-mul (quat-axis-angle (doubles 1d 0d 0d) 0.12d) (quat-axis-angle (doubles 0d 1d 0d) 0.3d))
	;which way round the sun is, by the eye, and how far it goes to each side of that
	+sun_by (+ (- +chair_round +double_hpi) 0.28d) +sun_sway 0.35d *room_more* (doubles 0.2d 0.2d 0.22d)
	;where the strip light is, which way it shines, and how big it is as its shadows have it
	*strip_at* (doubles (* (sin +chair_round) +strip_near) +strip_high (neg (* (cos +chair_round) +strip_near)))
	*strip_way* (vec-norm (nums-sub (doubles 0d +cube_up 0d) *strip_at*)) +strip_big 60d
	;how long after it begins a sound clicks, us
	+click_in 100000
	+recordings ''((:turn "clicks/turn_1" "clicks/turn_2" "clicks/turn_3" "clicks/turn_4" "clicks/turn_5" "clicks/turn_6"))
	;how long a game that plays itself is to take, and the least there is from one turn of it to the next, as a big cube
	;has many; and how much of that a turn takes
	+auto_all (* 50 +second) +auto_least 350000 +auto_turning 0.7d
	;how long a solver is waited for
	+solve_patience (* 30 +second)
	;the keys of the faces, by their numbers, a turn back with a shift held
	*face_keys* (list +sc_u +sc_d +sc_f +sc_b +sc_r +sc_l))

(defun magnet-angle (hand)
	; (magnet-angle angle) -> angle
	;where a layer is as the hand has it so far round: it hangs back by a quarter, and is ahead by the next
	(defq quarter (* (floor (+ (/ hand +double_hpi) 0.5d)) +double_hpi) off (/ (- hand quarter) (const (* 0.5d +double_hpi))) on (pow (abs off) +magnet))
	(+ quarter (* (if (< off 0d) (neg on) on) (const (* 0.5d +double_hpi)))))

(defun magnet-pulled (from to part)
	; (magnet-pulled from to part) -> angle
	;a layer on its way, drawn on quicker and quicker till it comes up against the magnets, and the bounce of that
	(if (< part +magnet_rest)
		(+ from (* (- to from) (pow (/ part +magnet_rest) 1.8d)))
		(defq k (/ (- part +magnet_rest) (- 1d +magnet_rest)))
		(- to (* (if (> to from) 1d -1d) (min +magnet_bounce (* 0.12d (abs (- to from)))) (sin (* k +double_pi)) (- 1d k)))))

(table-window "Twist" :nil
	((ui-label _ (:text "Kind" :font :font_body))
		(. (ui-spinner *kind* (:value (inc +kind_first) :minimum 1 :maximum (length *twist_kinds*))) :connect +event_kind)
		(ui-tool-bar *solve* () (ui-buttons (+sym_full_auto) +event_solve)))
	+square_small (length *twist_sets*))
(ui-tool-tips *game* '("scramble" "take back" "make again"))
(ui-tool-tips *solve* '("solve"))

(setq size +square_small want size)

(defclass Twist () (Table-game "Twist" 101)
	; (Twist) -> game
	;a game of one. What is seen is the puzzle as it was mixed and the turns made of it since, :from and :shown, with
	;the one on its way, (+spun), and those after it, :queue
	(def this :mboxes (- +select_size +select_solver) :asked :nil :asked_till 0 :said "" :solve_bar *solve* :sides :nil :seats (list +seat_white +seat_over) :ended_texts '("" "" "" "Solved")
		:over_flat 0d :room_more *room_more* :sizes +square :sets (length *twist_sets*) :spin *spin_first* :from :nil :shown (list) :seen (nums) :queue (list) :spun :nil :held :nil :spinning :nil
		:sounds (Sounds +recordings) :last_sound 0)

	(defmethod :board ()
		; (. game :board) -> board
		(def *kind* :value (inc (get :kind match)))
		(.-> *kind* :layout :dirty_all)
		(def this :from :nil)
		(Twist-board match))

	(defmethod :materials (num lamp_on)
		; (. game :materials num :t|:nil) -> (name ...)
		;the strip light is there only while it is on, so that it is never between the sun and the puzzle
		(if board (table-lay))
		(table-materials num lamp_on :nil *twist_sets*))

	(defmethod :lamp ()
		; (. game :lamp) -> (at way big)
		;a strip light overhead, by the eye's side of the puzzle, that shines on the middle of that
		(list *strip_at* *strip_way* +strip_big))

	(defmethod :sun_way (way)
		; (. game :sun_way way) -> way
		;always over the shoulder of the one playing, to this side of it and that as the day goes, as what is held is
		;looked at by the side that is lit
		(bind '(x y z) way)
		(defq round (+ (atan2 z x) 0d) about (+ +sun_by (* +sun_sway (sin round))) wide (sqrt (+ (* x x) (* z z))))
		(doubles (* wide (cos about)) y (* wide (sin about))))

	(defmethod :open ()
		; (. game :open)
		(setq match (Match)))

	(defmethod :keep ()
		; (. game :keep) -> quat
		;how the puzzle is turned in the hand
		(get :spin this))

	(defmethod :keep_back (spin)
		; (. game :keep_back quat)
		(def this :spin spin))

	(defmethod :close ()
		; (. game :close)
		(. (get :sounds this) :close))

	(defmethod :stands (ended black)
		; (. game :stands +ended :t|:nil) -> str
		(defq made (get :at match))
		(cat (elem-get (elem-get *twist_kinds* (get :kind match)) +kind_name) "  |  " (str made) (if (= made 1) " turn" " turns")
			(if (= ended +ended_not) "" (cat "  |  " (elem-get (get :ended_texts this) ended)))
			(cond
				((nql (get :asked this) (. this :place)) "")
				((and (eql (get :said this) "Solving") (> (pii-time) (get :asked_till this))) "  |  No answer")
				((cat "  |  " (get :said this))))))

	(defmethod :auto_time ()
		; (. game :auto_time) -> us
		(max +auto_least (min +auto_time (/ +auto_all (max 1 (length (get :moves match)))))))

	(defmethod :place ()
		; (. game :place) -> str
		;the puzzle and how it is, where the game is looked at
		(str (get :kind match) " " (get :mind match)))

	(defmethod :solve ()
		; (. game :solve)
		;the turns that solve it from here looked for, by a task of its own and told to a new mailbox, so that what was
		;asked before is not heard. Or, if it plays itself or is at that already, it stops
		(defq busy (or auto (and (eql (get :asked this) (. this :place)) (eql (get :said this) "Solving"))) kind (get :kind match))
		(table-auto :nil)
		(elem-set select +select_solver (mail-mbox))
		(def this :asked :nil)
		(unless (or busy (twist-solved? (get :pieces match) (get :mind match)))
			(def this :asked (. this :place) :said (if (twist-solver? kind) "Solving" "No solver for this one yet") :asked_till (+ (pii-time) +solve_patience))
			(when (twist-solver? kind)
				(. this :solving :t)
				(task-away (cat *app_root* "solve.inc") `(twist-solve ,kind ',(get :mind match)) (elem-get select +select_solver)))))

	(defmethod :mail (idx msg)
		; (. game :mail idx msg)
		;what was found, if the puzzle is still as it was asked of: the turns are put in the game after this place, and it
		;plays itself from here, till the player turns it
		(. this :solving :nil)
		(when (eql (get :asked this) (. this :place))
			(defq way (away-value msg))
			(def this :asked (if way :nil (get :asked this)) :said "No answer")
			(when (nempty? (ifn way '()))
				(defq at (get :at match))
				(each (# (. match :play %0)) way)
				(. match :show at)
				(table-show at)
				(table-auto :t)
				(. this :solving :t))))

	(defmethod :turn (at)
		; (. game :turn num) -> turn
		(elem-get (get :turns match) at))

	(defmethod :go ()
		; (. game :go) -> :t
		;from what is seen to where the match is: what is the same in both stays, what is not is taken back from its
		;end, and what is to come is made, one after the other
		(raise :from :shown :held)
		(defq to (cat (second (get :from match)) (slice (get :moves match) 0 (get :at match))) same 0)
		(. this :settle)
		(unless (eql from (get :from match))
			;another puzzle, or another mixing of it
			(def this :from (get :from match) :shown (list) :seen (reduce (lambda (out &ignore) (push out 0)) (get :pieces match) (nums))))
		(raise :shown)
		(while (and (< same (min (length shown) (length to))) (= (elem-get shown same) (elem-get to same))) (++ same))
		(defq queue (cat (map! (# (. match :back_of %0)) (list shown) -1 same) (slice to same -1)))
		(cond
			((> (length queue) +turn_many)
				(def this :shown to :seen (get :mind match) :queue (list)))
			(:t (def this :shown to :queue queue)))
		(. this :next (if held (elem-get held +held_angle)))
		(def this :held :nil)
		:t)

	(defmethod :settle ()
		; (. game :settle)
		;what is on its way is there at once
		(raise :spun :queue)
		(and spun (defq turn (elem-get spun +spun_turn)) (setq queue (cat (list turn) queue)))
		(def this :seen (reduce (lambda (seen turn) (twist-turned (get :pieces match) (. this :turn turn) seen)) queue (get :seen this)) :queue (list) :spun :nil))

	(defmethod :next (&optional from)
		; (. game :next [angle])
		;the next of those that are to be made set going, one that was dragged from where it was let go of
		(raise :queue)
		(cond
			((empty? queue) (def this :spun :nil))
			(:t (enum-bind +turn (. this :turn (first queue)) way low high angle)
				(defq quick (> (length queue) 1) begin (ifn from 0d) part (/ (abs (- angle begin)) +double_hpi)
					takes (n2i (* (n2d (cond (quick +turn_quick) (from +turn_pulled) (auto (min +turn_slow (n2i (* (n2d (. this :auto_time)) +auto_turning)))) (+turn_time))) (if (> part 1d) +turn_half (max 0.6d (sqrt part))))))
				(def this :spun (list way low high begin angle (first queue) (pii-time) takes) :queue (rest queue))
				(. this :click takes quick)))
		(setq glide (if (get :spun this) (list 0))))

	(defmethod :click (takes quick)
		; (. game :click us :t|:nil)
		;a turn heard, one of those there are and not the last again, its click as the layer comes to rest
		(raise :sounds :last_sound)
		(defq many (. sounds :many :turn) which (if (> many 1) (% (+ last_sound 1 (random (dec many))) many) 0) secs (# (n2q (/ (n2d (max 0 %0)) +double_second))) cut (- (n2i (* (n2d takes) +magnet_rest)) +click_in))
		(def this :last_sound which)
		(sfx-play (. sounds :pick :turn which)
			:delay (secs cut) :offset (secs (neg cut)) :volume (if quick 0.55 0.9) :pitch (+ 0.95 (/ (n2q (random 100)) 1000.0))))

	(defmethod :put ()
		; (. game :put) -> :t
		;the turn on its way where it is now, and the next once it is there
		(raise :spun)
		(when spun
			(enum-bind +spun spun turn began takes)
			(when (>= (- (pii-time) began) takes)
				(if turn (def this :seen (twist-turned (get :pieces match) (. this :turn turn) (get :seen this))))
				(. this :next)))
		(table-lay)
		:t)

	(defmethod :lay ()
		; (. game :lay) -> :t
		(raise :spun :held)
		(defq part (cond
			((and held (elem-get held +held_axis))
				(enum-bind +held held axis at angle)
				(defq way (nums 0 0 0))
				(elem-set way axis 1)
				(list way at at angle))
			(spun (enum-bind +spun spun way low high from to began takes)
				(list way low high (magnet-pulled from to (min 1d (/ (n2d (- (pii-time) began)) (n2d takes))))))))
		(. board :clear)
		(if lamp_on (. board :strip_on *strip_at* +chair_round))
		(. (. board :pieces_at (get :seen this) (get :spin this) part) :send)
		(setq clock_shows (table-used))
		:t)

	(defmethod :pointer (msg buttons at)
		; (. game :pointer msg buttons (x y)) -> :t
		;a tile that is pressed is dragged with its layer, and anything else, or any other button, turns the puzzle in
		;the hand
		(raise :held :spinning :spun)
		(cond
			((and (/= buttons 0) (= pressed 0))
				(bind '(from way) (table-ray msg))
				(defq met (if (bits? buttons +button_left) (. board :met from way (get :spin this))))
				(cond
					(met (if spun (. this :settle))
						;it is the player's from here, whatever was playing
						(table-auto :nil)
						(def this :held (list (first met) (second met) :nil 0 0d 0d 0)))
					((def this :spinning :t))))
			((and (/= buttons 0) held) (. this :drag msg))
			((and (/= buttons 0) spinning)
				(bind '(eye forward right up &ignore) (table-eye))
				(defq across (* +spin_by (- (first at) (first pointer))) high (* +spin_by (- (second at) (second pointer))))
				(def this :spin (quat-unit (quat-mul (quat-mul (quat-axis-angle up across) (quat-axis-angle (nums-scale right -1d) high)) (get :spin this))))
				(table-lay)
				(table-stir))
			((and (= buttons 0) held) (. this :let_go))
			((= buttons 0) (def this :spinning :nil)))
		:t)

	(defmethod :drag (msg)
		; (. game :drag msg)
		;the layer with the tile that is held goes with the hand. Which it is, of the two that the tile is in, is by
		;the way it is first dragged
		(raise :held)
		(enum-bind +held held place side axis)
		(bind '(from way) (table-ray msg))
		(when (defq now (. board :on_side from way (get :spin this) side (elem-get place side)))
			(defq gone (nums-scale (nums-sub now place) (const (/ 1d +cube_half))) out (if (> (elem-get place side) 0d) 1d -1d) count (elem-get (elem-get *twist_kinds* (get :kind match)) +kind_side))
			(elem-set gone side 0d)
			(when (and (not axis) (> (vec-length gone) +drag_known))
				;it turns about the axis that is neither out of the side nor the way it is dragged
				(defq along (first (sort (filter (# (/= %0 side)) '(0 1 2)) (# (if (> (abs (elem-get gone %0)) (abs (elem-get gone %1))) -1 1)))))
				(setq axis (- 3 side along))
				(defq layer (max 0 (min (dec count) (n2i (floor (/ (* (+ (elem-get place axis) +cube_half) (n2d count)) (const (* 2d +cube_half))))))))
				(elem-set held +held_axis axis)
				(elem-set held +held_at (- (* 2 layer) (dec count))))
			(when axis
				;round the axis by the right hand, a side whose way out is the next axis goes the way of the one after that
				(defq along (- 3 side axis) hand (if (= (% (inc axis) 3) side) 1d -1d))
				(elem-set held +held_hand (defq round_by (* (elem-get gone along) hand out)))
				(elem-set held +held_angle (magnet-angle round_by))
				;on from one quarter to the next it clicks as it goes by
				(when (/= (defq now_at (n2i (floor (+ (/ round_by +double_hpi) 0.5d)))) (elem-get held +held_quarter))
					(elem-set held +held_quarter now_at)
					(. this :click 0 :t))
				(table-lay)
				(table-stir))))

	(defmethod :let_go ()
		; (. game :let_go)
		;to the nearest quarter, which is a turn of the game, or back to where it was
		(raise :held)
		(enum-bind +held held axis at angle)
		(cond
			((not axis) (def this :held :nil))
			(:t ;past so much of a quarter it is the next one's, from either side
				(defq hand (/ (elem-get held +held_hand) +double_hpi) far (floor (+ (abs hand) (- 1d +magnet_on))) quarters (n2i (if (< hand 0d) (neg far) far)) way (nums 0 0 0) which (logand quarters 3))
				(elem-set way axis 1)
				(cond
					((= which 0)
						(def this :held :nil :spun (list way at at (- angle (* (n2d quarters) +double_hpi)) 0d :nil (pii-time) +turn_pulled))
						(. this :click +turn_pulled :t)
						(setq glide (list 0))
						(table-put))
					(:t ;to where its turn ends by the way it is nearest
						(defq turn (. match :turn_about axis at which))
						(defq ends (elem-get (. this :turn turn) +turn_angle) same (if (= (elem-get (elem-get (. this :turn turn) +turn_way) axis) 1) 1d -1d))
						(elem-set held +held_angle (+ ends (* same (- angle (* (n2d quarters) +double_hpi)))))
						(table-move turn))))))

	(defmethod :event (id msg)
		; (. game :event id msg) -> :t | :nil
		(cond
			((= id +event_solve) (. this :solve) :t)
			((= id +event_kind)
				(table-auto :nil)
				(setq used (list 0 0))
				(. match :start (list (dec (get :value *kind*)) '()) '())
				(table-board-on)
				(table-go)
				:t)))

	(defmethod :key (key)
		; (. game :key scode) -> :t | :nil
		(when (defq face (find key *face_keys*))
			(defq back (app-held? +sc_lshift +sc_rshift))
			(if (defq turn (. match :turn_named (cat (elem-get *face_names* face) (if back "'" "")))) (table-move turn))
			:t)))

(defun main ()
	(table-main (Twist)))
