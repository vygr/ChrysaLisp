;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the black ball of Worlds, a ball with a will of its own that is against the
; player's, in the harder levels, one to a level, (foe-lair).
;
; It is a body in the same Physics as the ball, ./roll.inc's, and the board's
; tilt moves it as it does the ball, but not as much: it leans against it, and
; goes where it wants. That is to the ball, round the walls of its world,
; (foe-field), and to the side of it that has nothing deadly beyond, so that it
; shoves the ball at what is: it draws back, its eyes lit, goes at the ball,
; and then lets it be for a while. There are two kinds. One, its eyes purple, is
; of one world, and in the other the ball is rid of it: it goes on after it
; there, slower, in its own, and keeps a little off. The other, its eyes red,
; does so for a while, and then comes over to the ball, (foe-super?).
;
; Where pits and traps leave it no way to the ball, it goes as near as it can
; get, (foe-nearest), and waits. If it is there for long it sinks into the
; floor, in sight, and comes up again some cells from the ball, (. foe :sinks).
;
; It keeps off what would end it as it goes, but not as it goes at the ball,
; nor if it is shoved or tilted hard: a gap, a trap, a crusher, a laser and the
; hole all end it, and a magnet holds it. The solver, ./solve.inc, knows
; nothing of it: it can be got by, or be got rid of, always.
;
;	(defq at (foe-lair board grade))
;	(set try :foe (Foe try (first at) (second at) grade (foe-super? board grade)))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./roll.inc")
(import "lib/math/vector.inc")
(import "lib/math/random.inc")

;what it is about: the ball in the other world, or it at home; after the ball; drawn back
;to go at it, going at it, and letting it be
(enums +mood 0
	(enum lurk hunt wind charge back))

;module
(env-push)

(defq ;the least grade it is met in, that it is faster in, and how long the ball is in
	;the other world before one that may comes after it, seconds
	+foe_least 3 +foe_able 4 +foe_follow (n2d 7)
	;how many in a hundred of them may, for a player of each grade
	*foe_supers* '(0 0 0 25 50)
	;how big it is, as the ball is, and how big what meets the walls and the
	;ball is, a little less, or the two would fill a passage from wall to wall
	;and could not go by each other, and how heavy
	+foe_radius +ball_radius +foe_body (n2d 0.2) +foe_mass (n2d 1.25)
	;how many cells from the start its home is, as near as there is one to
	;that, and at the least, and how far it looks for a way to the ball
	+foe_far 10 +foe_far_least 6 +foe_reach 100
	;the share of a tilt it has to take, and how hard it can go against it, of
	;the pull of all of one, as it goes about and as it goes at the ball
	+foe_tilts (n2d 0.45) +foe_drive (n2d 0.7) +foe_charge (n2d 1.7)
	;how hard it holds to the speed it wants, and how much of the ball's most
	;speed that is, going home, after the ball in a level of the least grade
	;and one of the next, and drawing back
	+foe_holds (n2d 6) +foe_home (n2d 0.45) +foe_fast (n2d 0.5) +foe_faster (n2d 0.62) +foe_draws (n2d 0.2)
	;how many cells off it keeps from where the ball is in the other world, how
	;near it is to go at the ball, cells, and how long it is drawn back,
	;goes at it, and lets it be, seconds
	+foe_keeps 2 +foe_near (n2d 1.45) +foe_winds (n2d 0.55) +foe_goes (n2d 0.8) +foe_rests (n2d 2.6)
	;how long it has no way to the ball for before it sinks into the floor,
	;seconds, how long it takes to be under it, and up, and how many cells
	;off the ball it comes up, by its ways, at the least and the most
	+foe_strands +double_5 +foe_sinks (n2d 0.9) +foe_up_least 5 +foe_up_most 7
	;how far off the middle of its passage it goes on along it, and how hard
	;it goes back to that
	+foe_off (n2d 0.16) +foe_back +double_5
	;how far off the middle of its cell a gap has it, and what else ends it
	+foe_falls (n2d 0.36) +foe_ends (n2d 0.2)
	;how fast its eyes light up and turn, of the way there a second, and how
	;lit they are in each +mood
	+foe_eyes +double_6 *foe_lit* (list +double_1/5 +double_1/2 +double_1 +double_1 +double_1/4))

(defun foe-shuns? (board on cell world)
	; (foe-shuns? board on cell world) -> :t | :nil
	;does it keep off a cell: what would end it there, or hold it. It goes
	;by a crusher and a laser, as they let it
	(or (board-out? board cell world)
		(and (defq item (elem-get on cell))
			(or (= (first item) +trick_gap)
				(and (bits? (elem-get item +item_world) world)
					(or (item-is? item +trait_ends) (= (first item) +trick_magnet)))))))

(defun foe-field (board on world open to &optional from shut)
	; (foe-field board on world open to [from shut]) -> (num | :nil ...)
	;how many cells each is from one, by the ways it goes in a world, the
	;gates open, till it is come to from, if that is said, and not through
	;shut; :nil one it has not come to
	(defq w (first board) walls (elem-get board +board_walls) out (map! (const (lambda ())) '() 0 (* w (second board)))
		edge (list to) far 0 steps (way-steps w))
	(elem-set out to 0)
	(while (and (nempty? edge) (< far +foe_reach) (nand from (elem-get out from)))
		(++ far)
		(defq next (list))
		(each (lambda (cell)
				(each (lambda (step)
						(defq way (!) by (+ cell step))
						(unless (or (wall-stops? walls cell way world open) (elem-get out by) (eql by shut) (foe-shuns? board on by world))
							(elem-set out by far)
							(push next by)))
					steps))
			edge)
		(setq edge next))
	out)

(defun foe-nearest (board field to)
	; (foe-nearest board field to) -> cell
	;of the cells of a field, that nearest to one there is no way to
	(defq w (first board) x (% to w) z (/ to w) least +max_int out to)
	(each (lambda (far)
			(defq dx (- (% (!) w) x) dz (- (/ (!) w) z) by (+ (* dx dx) (* dz dz)))
			(and far (< by least) (setq least by out (!))))
		field)
	out)

(defun foe-lair (board grade)
	; (foe-lair board grade) -> :nil | (world cell)
	;the world it is of and its home, some way from the start, by the ways it
	;goes, on a cell that has nothing on it, in the world it has more room in: the same for a level each
	;time. None in a level too easy, one with no two worlds, or if there is
	;no such cell
	(defq start (elem-get board +board_start) hole (elem-get board +board_hole) on (board-on board) out :nil)
	(unless (or (< grade +foe_least) (board-alike? board))
		(defq most 0)
		(each (lambda (world)
				(defq least +max_int at :nil room 0)
				(each (lambda (far)
						(if far (++ room))
						(and far (>= far +foe_far_least) (< (abs (- far +foe_far)) least) (not (board-used? board (!))) (setq least (abs (- far +foe_far)) at (!))))
					(foe-field board on world 0 start))
				(and at (> room most) (setq most room out (list world at))))
			(list +side_light +side_dark)))
	out)

(defun foe-super? (board grade)
	; (foe-super? board grade) -> :t | :nil
	;is that of a level one that comes after the ball to the other world: the
	;same for a level each time
	(> (elem-get *foe_supers* (min grade (dec (length *foe_supers*))))
		;a hash's high bits, as its low ones go round and round
		(% (>> (rnd-hash (elem-get board +board_start) (elem-get board +board_hole) grade) 12) 100)))

(defclass Foe (try world home grade &optional super) :nil
	; (Foe try world home grade [super]) -> foe
	;the black ball of a try, (Roll), in a world, at its home, and may it go
	;to the other. The try holds it, so it does not hold the try, or neither
	;would ever be let go of: what it asks of the try it is given
	(defq board (get :board try) place (roll-at (first board) home) vel (doubles +double_0 +double_0 +double_0))
	(elem-set place 1 +foe_body)
	(def this :board board :on (get :on try) :world world :home home :place place :vel vel
		:fast (if (>= grade +foe_able) +foe_faster +foe_fast) :super super
		:mood +mood_lurk :since +double_0 :away +double_0 :held :nil
		;has it no way to the ball, for how long, is it sinking, and how much
		;of it is up out of the floor, 0 to 1
		:cut :nil :strand +double_0 :under :nil :up +double_1
		;what ended it, a +trick, and how long ago
		:gone :nil :gone_for +double_0
		;the cells by how far each is from where it is to go, and what that was
		;worked out for
		:field :nil :key ""
		;does it meet the ball, and what is to be told of it since it was asked
		:meets :nil :said (list)
		;the way its eyes look, east and south, and how lit they are, 0 to 1
		:look (list +double_0 +double_1) :lit +double_0
		:thing (. (get :physics try) :add :foe place (list :sphere +foe_body) :type +type_foe :mask (roll-meets world)
			:vel vel :bounce +double_1/2 :drag (get :drag try) :mass +foe_mass))

	(defmethod :place () (get :place this))
	(defmethod :vel () (get :vel this))
	(defmethod :world () (get :world this))
	(defmethod :gone () (get :gone this))
	(defmethod :stands ()
		; (. foe :stands) -> place
		;where it is seen, as high as what it is on, (slope-up)
		(defq at (get :place this))
		(slope-up at (slope-at (first (get :board this)) (get :on this) at (get :world this))))
	(defmethod :cell ()
		; (. foe :cell) -> cell
		(defq at (get :place this))
		(+ (* (n2i (third at)) (first (get :board this))) (n2i (first at))))

	(defmethod :said ()
		; (. foe :said) -> (sym ...)
		;what came to be since this was last asked: wind, it is about to go at
		;the ball, shove, it did, cross, it came to the other world, sink, it
		;went into the floor, rise, it came up out of it, and gone
		(defq out (get :said this))
		(if (nempty? out) (set this :said (list)))
		out)

	(defmethod :touches? (try)
		; (. foe :touches? try) -> :t | :nil
		;is it up against the ball
		(and (get :meets this) (< (roll-far (get :place this) (. try :place)) (const (+ +ball_radius +foe_body (n2d 0.05))))))

	(defmethod :shoved ()
		; (. foe :shoved)
		;the two of them have come together: if it went at the ball, it has done
		;what it was to
		(when (= (get :mood this) +mood_charge)
			(push (get :said this) 'shove)
			(. this :feels +mood_back)))

	(defmethod :feels (mood)
		; (. foe :feels mood)
		(set this :mood mood :since +double_0)
		(if (= mood +mood_wind) (push (get :said this) 'wind)))

	(defmethod :to_field (try to from)
		; (. foe :to_field try to from) -> field
		;the cells by how far each is from one, worked out again only as that,
		;the world or the gates are others, or it is where the last had not
		;come to. For the ball, from the side of it across from what is
		;deadly, if it can get there but by the ball. If it has no way to
		;it, to where it is the nearest to it that it can be
		(raise :board :on :world)
		(defq open (elem-get (get :play try) +play_open) key (str (list to world open)) field (get :field this))
		(unless (and (eql key (get :key this)) (elem-get field from))
			(defq w (first board) walls (elem-get board +board_walls) behind :nil)
			(and (= to (. try :cell)) (= world (. try :world)) (/= from to)
				(each (lambda (step)
						(defq way (!))
						(unless (or behind (wall-stops? walls to way world open) (wall-stops? walls to (way-back way) world open))
							(and (defq item (elem-get on (+ to step))) (or (= (first item) +trick_gap) (and (bits? (elem-get item +item_world) world) (item-is? item +trait_ends)))
								(not (foe-shuns? board on (- to step) world))
								(setq behind (- to step)))))
					(way-steps w)))
			(setq field :nil)
			(when behind
				(setq field (foe-field board on world open behind from to))
				;the ball is next to there
				(if (elem-get field from) (elem-set field to (inc (elem-get field from))) (setq field :nil)))
			(unless field (setq field (foe-field board on world open to from)))
			(set this :cut (not (elem-get field from)))
			(when (get :cut this)
				(setq field (foe-field board on world open (foe-nearest board (foe-field board on world open from) to)))
				;held where it would not go by itself, it stays
				(unless (elem-get field from) (elem-set field from 0)))
			(set this :field field :key key))
		field)

	(defmethod :along (try field speed &optional off)
		; (. foe :along try field speed [off]) -> (vx vz)
		;the speed it is to have to go on to the next cell nearer to where a
		;field is from, or with off further from it, held to the middle of the
		;passage; none if there is no such cell
		(raise :board :on :world :place)
		(defq w (first board) walls (elem-get board +board_walls) cell (. this :cell) here (elem-get field cell) best :nil open (elem-get (get :play try) +play_open))
		(if here (each (lambda (step)
				(defq far (if (wall-stops? walls cell (!) world open) :nil (elem-get field (+ cell step))))
				(and far (if off (> far here) (< far here)) (setq best (!))))
			(way-steps w)))
		;held till what is to be waited for lets it by
		(and best (play-timed? on (defq next (cell-by w best cell)) world) (> (max (. try :shut next) (. try :lit next)) +double_1/20) (setq best :nil))
		(bind '(x z) (if best (elem-get *roll_ways* best) '(0 0)))
		(defq mid (roll-at w cell) dx (- (first mid) (first place)) dz (- (third mid) (third place))
			;on along only as far as it is in the middle
			slow (lambda (by) (max +double_0 (- +double_1 (/ (max +double_0 (- (abs by) +foe_off)) +foe_off)))))
		(cond
			((/= x 0) (list (* speed (n2d x) (slow dz)) (* dz +foe_back)))
			((/= z 0) (list (* dx +foe_back) (* speed (n2d z) (slow dx))))
			((list (* dx +double_2) (* dz +double_2)))))

	(defmethod :near? (try)
		; (. foe :near? try) -> :t | :nil
		;is the ball so near, with no wall between, that it can go at it
		(raise :board :world :place)
		(defq w (first board) cell (. this :cell) to (. try :cell) step (way-to w cell to))
		(and (< (roll-far place (. try :place)) +foe_near)
			(or (= cell to) (and step (not (wall-stops? (elem-get board +board_walls) cell step world (elem-get (get :play try) +play_open)))))))

	(defmethod :up_at (try)
		; (. foe :up_at try) -> :nil | cell
		;where it may come up: with nothing on it, some cells from the ball
		(raise :board :on :world)
		(defq at :nil)
		(each (# (and %0 (not at) (<= +foe_up_least %0 +foe_up_most) (not (board-used? board (!))) (setq at (!))))
			(foe-field board on world (elem-get (get :play try) +play_open) (. try :cell)))
		at)

	(defmethod :sinks (try dt)
		; (. foe :sinks try dt) -> :t | :nil
		;dt more seconds: has it had no way to the ball for so long that it
		;sinks into the floor, to come up elsewhere, and is it on its way down
		;or up. It is no body to the ball then, and stays where it is
		(raise :under :up)
		(cond
			((not under)
				(set this :up (min +double_1 (+ up (/ dt +foe_sinks)))
					:strand (if (get :cut this) (+ (get :strand this) dt) +double_0))
				(when (> (get :strand this) +foe_strands)
					(set this :strand +double_0)
					(when (. this :up_at try)
						(set this :under :t)
						(. this :feels +mood_lurk)
						(push (get :said this) 'sink))))
			((> (setq up (- up (/ dt +foe_sinks))) +double_0) (set this :up up))
			(:t ;under: the ball may be elsewhere by now, and nowhere is near it
				(when (defq at (. this :up_at try))
					(defq to (roll-at (first (get :board this)) at) place (get :place this) vel (get :vel this))
					(each (# (elem-set place %0 (elem-get to %0)) (elem-set vel %0 +double_0)) '(0 2)))
				(set this :up +double_0 :under :nil :cut :nil :key "")
				(push (get :said this) 'rise)))
		(or (get :under this) (< (get :up this) +double_1)))

	(defmethod :wants (try dt)
		; (. foe :wants try dt) -> (vx vz drive)
		;what it is about now, the speed it is to have for that, and how hard it
		;may go for it, of the pull
		(raise :world :place :mood)
		(defq here (= world (. try :world)) since (+ (get :since this) dt) top (. try :top) at (. try :place)
			dx (- (first at) (first place)) dz (- (third at) (third place)) far (max (const (n2d 0.01)) (sqrt (+ (* dx dx) (* dz dz)))))
		(set this :since since)
		(cond
			((not here) (if (/= mood +mood_lurk) (. this :feels +mood_lurk)))
			((get :aloft try) (if (>= mood +mood_wind) (. this :feels +mood_hunt)))
			((= mood +mood_lurk) (if (> since +double_1) (. this :feels +mood_hunt)))
			((= mood +mood_hunt) (if (. this :near? try) (. this :feels +mood_wind)))
			((= mood +mood_wind) (if (> since +foe_winds) (. this :feels (if (. this :near? try) +mood_charge +mood_hunt))))
			((= mood +mood_charge) (if (> since +foe_goes) (. this :feels +mood_back)))
			((> since +foe_rests) (. this :feels +mood_hunt)))
		(setq mood (get :mood this))
		(cond
			((= mood +mood_lurk)
				(defq field (. this :to_field try (. try :cell) (. this :cell)) left (elem-get field (. this :cell)))
				(cat (. this :along try field (if (and left (<= left (if (get :cut this) 0 +foe_keeps))) +double_0 (* top +foe_home))) (list +foe_drive)))
			((= mood +mood_wind) (list (* (neg top) +foe_draws (/ dx far)) (* (neg top) +foe_draws (/ dz far)) +foe_drive))
			((= mood +mood_charge) (list (* top +double_2 (/ dx far)) (* top +double_2 (/ dz far)) +foe_charge))
			((= mood +mood_back) (cat (. this :along try (. this :to_field try (. try :cell) (. this :cell)) (* top +foe_home) :t) (list +foe_drive)))
			((cat (. this :along try (. this :to_field try (. try :cell) (. this :cell)) (* top (get :fast this))) (list +foe_drive)))))

	(defmethod :lean (try dt lean_x lean_z)
		; (. foe :lean try dt lean_x lean_z)
		;before the step of dt seconds of the Physics they are in: how it is
		;sent, by the tilt of the board and by itself
		(raise :world :place :vel :on :board)
		(defq physics (get :physics try) here (= world (. try :world)) cell (. this :cell) pull (get :pull try)
			far (max +double_1 (sqrt (+ (* lean_x lean_x) (* lean_z lean_z)))) drag (get :drag try))
		(set this :away (if here +double_0 (+ (get :away this) dt)))
		;after the ball, if there is nothing where it is in the other world
		(when (and (get :super this) (not here) (not (get :under this)) (> (get :away this) +foe_follow) (not (elem-get on cell)))
			(setq world (. try :world) here :t)
			(set this :world world :away +double_0 :meets :nil :key "")
			(. physics :mask (get :thing this) (roll-meets world))
			(. this :feels +mood_lurk)
			(push (get :said this) 'cross))
		;it meets the ball only in its world, up out of the floor, and once it
		;is clear of it
		(defq still (. this :sinks try dt) meets (and here (not still) (not (get :aloft try)) (or (get :meets this) (> (roll-far place (. try :place)) (const (+ +ball_radius +foe_body))))))
		(when (nql (not meets) (not (get :meets this)))
			(set this :meets meets)
			(. physics :mask (get :thing this) (+ (roll-meets world) (if meets +type_ball 0))))
		(bind '(want_x want_z drive) (if still (list +double_0 +double_0 +foe_drive) (. this :wants try dt)))
		(defq most (* pull drive) tilts (if still +double_0 +foe_tilts) held (and (trick-at? +trick_magnet on cell world) (< (roll-far place (defq mid (roll-at (first board) cell))) +roll_hold))
			go (lambda (want v) (max (neg most) (min most (+ (* drag want) (* +foe_holds (- want v)))))))
		(set this :held held)
		(. (. physics :mover) :set (get :thing this) :accel (if held
			(doubles (- (* (- (first mid) (first place)) +roll_draw) (* +roll_damp (first vel))) +double_0 (- (* (- (third mid) (third place)) +roll_draw) (* +roll_damp (third vel))))
			(doubles (+ (* pull tilts (/ lean_x far)) (go want_x (first vel))) +double_0 (+ (* pull tilts (/ lean_z far)) (go want_z (third vel))))))
		;its eyes on the ball, or the way it goes
		(defq look (get :look this) k (* dt +foe_eyes) at (. try :place)
			to (if here (list (- (first at) (first place)) (- (third at) (third place))) (list (first vel) (third vel))) long (sqrt (+ (* (first to) (first to)) (* (second to) (second to)))))
		(if (> long +double_1/20) (set this :look (map (# (+ %0 (* k (- (/ %1 long) %0)))) look to)))
		(set this :lit (+ (get :lit this) (* k (- (elem-get *foe_lit* (get :mood this)) (get :lit this))))))

	(defmethod :ended (try)
		; (. foe :ended try) -> :nil | trick
		;what has it, where it is now
		(raise :board :on :world :place)
		(defq cell (. this :cell) item (elem-get on cell) far (roll-far place (roll-at (first board) cell)))
		(cond
			((board-out? board cell world) (if (< far +foe_ends) +trick_gap))
			((not item) :nil)
			((= (defq trick (first item)) +trick_gap) (if (< far +foe_falls) trick))
			((not (bits? (elem-get item +item_world) world)) :nil)
			((item-is? item +trait_ends) (if (< far +foe_ends) trick))
			((= trick +trick_crusher) (and (> (. try :shut cell) +double_1/2) (< far +foe_falls) trick))
			((= trick +trick_laser) (and (> (. try :lit cell) +double_1/2) (< far +foe_falls) trick))))

	(defmethod :on (try dt)
		; (. foe :on try dt)
		;after the step: held to the floor, and gone if something has it
		(elem-set (get :place this) 1 +foe_body)
		(elem-set (get :vel this) 1 +double_0)
		(when (defq by (. this :ended try))
			(. (get :physics try) :remove (get :thing this))
			(set this :gone by :meets :nil)
			(if (= by +trick_trapdoor) (set try :dropped (. this :cell)))
			(push (get :said this) 'gone)))
	)

;module
(export-classes '(Foe))
(export-symbols '(foe-lair foe-super? foe-field foe-shuns? *foe_lit* *foe_supers* +foe_radius +foe_body +foe_least))
(env-pop)
