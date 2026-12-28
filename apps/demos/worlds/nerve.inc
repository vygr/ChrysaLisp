;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the bot of Worlds, ./bot.inc, has learnt of the black ball, ./foe.inc:
; a small network that has a hand in its tilt while that is near, and at no
; other time. The way through is the solver's still, and what it does along
; it the bot's; the network chooses, four times a second, to leave it be or to
; have a tilt of its own, on, back, to the side the black ball is on or the
; other, or to brake, which is best it learns by trying, lib/nn/rl.inc, in
; drills, (drill-made), and as it starts it mostly leaves it be.
;
; All it sees, (nerve-sight), is as from the ball, the way it is to go
; ahead, and the black ball always to the one side, so what it learns going
; east it knows going north, and what it learns of one side it knows of the
; other.
;
;	(defq nerve (nerve-load))	-> nerve, the best that ./train.lisp has made
;	(. nerve :lean bot)	-> (lean_x lean_z)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./bot.inc")
(import "./foe.inc")
(import "lib/nn/rl.inc")
(import "lib/collections/tree.inc")

;what it may choose: the bot's own tilt, or one of its own, on the way it is
;to go, or back, to the side the black ball is on, or the other, or to brake.
;The saved network gives them in this order
(enums +nerve_act 0
	(enum own along back side aside brake))

;module
(env-push)

(defq ;how near the black ball is for it to have a hand, cells, how many steps of
	;the ball each of its acts is for, how hard it brakes for how fast it goes
	+nerve_near (n2d 1.9) +nerve_holds 30 +nerve_brakes +double_2
	;how many numbers it sees, and gives, one for each tilt and what it
	;expects to earn; and how much likelier the bot's own is as it starts
	+nerve_size 43 +nerve_outs (inc +nerve_act_size) +nerve_heads `'((:choice ,+nerve_act_size)) +nerve_own +double_3
	;a drill: seconds, how many steps of the way past where it began it is
	;done, and how many of the next steps have in them what is to be met
	+drill_secs 25 +drill_steps 10 +drill_looks 5
	;what is earned: a step on, each act, the ball lost, off its way, and it
	;done
	+earn_step (n2d 0.15) +earn_act (n2d -0.05) +earn_lost (n2d -6) +earn_off (n2d -0.15) +earn_done (n2d 0.4))

(defun nerve-model (widths)
	; (nerve-model widths) -> model
	(nn-model (cat (list (list :input +nerve_size)) (map (# (list :dense %0 :tanh)) widths) (list (list :dense +nerve_outs :none) (list :loss :mse))) :doubles))

(defun nerve-start (model)
	; (nerve-start model) -> params
	;params as it begins, all but the same whatever it sees, the bot's own
	;tilt the likeliest
	(defq params (nn-init model) last_layer (last (nn-layers model)) from (elem-get last_layer +nn_layer_weights))
	(each! (# (elem-set params (!) (* %0 (const (n2d 0.01))))) (list params) from (length params))
	(elem-set params (elem-get last_layer +nn_layer_biases) +nerve_own)
	params)

(defun nerve-agent (model params &optional seed spreads rate)
	; (nerve-agent model params [seed spreads rate]) -> agent
	(rl-agent model params +nerve_heads (ifn seed 1) spreads :nil rate))

(defun nerve-hold (v most)
	; (nerve-hold v most) -> v
	(max (neg most) (min most v)))

(defun nerve-frame (bot)
	; (nerve-frame bot) -> (way (x z) (x z))
	;the way it is to go, and that and the side the black ball is on as
	;ways east and south
	(defq try (get :try bot) steps (get :steps bot) i (get :i bot) way (ifn (some! (# (if (< (first %0) +go_flip) (first %0))) (list steps) :nil i (min (length steps) (+ i 3))) +go_north))
	(bind '(x z) (map (const n2d) (elem-get *roll_ways* way)))
	(defq foe (get :foe try) at (. try :place) by (. foe :place)
		side (if (< (+ (* (neg z) (- (first by) (first at))) (* x (- (third by) (third at)))) +double_0) +double_-1 +double_1))
	(list way (list x z) (list (* side (neg z)) (* side x))))

(defun nerve-sight (bot frame lean)
	; (nerve-sight bot frame lean) -> doubles
	;what it sees, lean the bot's own tilt
	(bind '(way (ax az) (sx sz)) frame)
	(defq try (get :try bot) board (get :board bot) steps (get :steps bot) i (get :i bot) foe (get :foe try) at (. try :place) by (. foe :place) vel (. try :vel) foe_vel (. foe :vel) cell (. try :cell) w (first board) mid (roll-at w cell)
		on (get :on try) world (. try :world) walls (elem-get board +board_walls) open (elem-get (get :play try) +play_open) clock (get :clock try) out (cap +nerve_size (doubles))
		step (elem-get steps i) next (if (< (inc i) (length steps)) (first (elem-get steps (inc i))) (first step)) mood (get :mood foe)
		sees (lambda (x z by) (push out (nerve-hold (* by (+ (* ax x) (* az z))) +double_2) (nerve-hold (* by (+ (* sx x) (* sz z))) +double_2)))
		is (# (push out (if %0 +double_1 +double_0)))
		to_side (if (= (+ (* sx (neg az)) (* sz ax)) +double_1) (way-right way) (way-left way))
		ways (list way to_side (way-back way) (way-back to_side)))
	(sees (- (first at) (first mid)) (- (third at) (third mid)) +double_2)
	(sees (first vel) (third vel) (const (n2d 0.4)))
	(sees (- (first by) (first at)) (- (third by) (third at)) +double_1)
	(sees (first foe_vel) (third foe_vel) (const (n2d 0.4)))
	(is (get :meets foe)) (is (. foe :touches? try))
	(times +mood_size (is (= mood (!))))
	(each (# (is (wall-stops? walls cell %0 world open))) ways)
	(each (lambda (to)
			(defq far (cell-by w to cell) shut (or (wall-stops? walls cell to world open) (not (< -1 far (length on)))) item (if shut :nil (item-at on far world)) timed (if shut :nil (play-timed? on far world)))
			(is (and item (or (= (first item) +trick_gap) (item-is? item +trait_ends))))
			(is timed)
			(push out (if timed (nerve-hold (timed-left timed far clock) +double_2) +double_0)))
		ways)
	(defq timed (play-timed? on cell world))
	(is timed) (push out (if timed (nerve-hold (timed-left timed cell clock) +double_2) +double_0))
	(is (and (< -1 (defq ahead (cell-by w way cell)) (length on)) (trick-at? +trick_furnace on ahead world)))
	(push out (. try :heat) (n2d (. try :weight)))
	(is (= (first step) +go_flip)) (is (. bot :waits?))
	(sees (first lean) (second lean) +double_1)
	(bind '(x z) (map (const n2d) (if (< next +go_flip) (elem-get *roll_ways* next) '(0 0))))
	(sees x z +double_1)
	(push out (/ (. try :top) +double_3))
	out)

(defclass Nerve (agent &optional learns) :nil
	; (Nerve agent [learns]) -> nerve
	;the network's hand in a bot's tilt, an agent, (nerve-agent), at its
	;likeliest, or with learns trying things, and told what they earn
	(def this :agent agent :learns learns
		;the tilt it has now, :nil the bot's own, and for how many steps yet, and
		;the act that is of, what it saw and what that has earned so far
		:tilt :nil :held 0 :act :nil :saw :nil :earned +double_0)

	(defmethod :near? (try)
		; (. nerve :near? try) -> :t | :nil
		(and (defq foe (get :foe try)) (get :meets foe) (not (. foe :gone)) (not (get :aloft try))
			(< (roll-far (. foe :place) (. try :place)) +nerve_near)))

	(defmethod :earn (much)
		; (. nerve :earn much)
		(set this :earned (+ (get :earned this) much)))

	(defmethod :keep ()
		; (. nerve :keep)
		;its last act told what it earned
		(when (get :act this)
			(rl-keep (get :agent this) (get :saw this) (get :act this) (get :earned this))
			(set this :act :nil))
		(set this :earned +double_0))

	(defmethod :end (value)
		; (. nerve :end value)
		;a drill is over, value what was to come yet
		(when (get :act this)
			(. this :keep)
			(rl-end (get :agent this) value))
		(set this :held 0 :earned +double_0))

	(defmethod :lean (bot)
		; (. nerve :lean bot) -> (lean_x lean_z)
		;the bot's tilt, or its own if the black ball is near and it so chooses
		(bind '(x z) (. bot :lean))
		(defq try (get :try bot) far (max +double_1 (sqrt (+ (* x x) (* z z)))) x (/ x far) z (/ z far))
		(cond
			((not (. this :near? try)) (set this :held 0))
			(:t (when (<= (get :held this) 0)
					(defq frame (nerve-frame bot) saw (nerve-sight bot frame (list x z)) agent (get :agent this))
					(bind '(& (ax az) (sx sz)) frame)
					(defq pick (cond
						((get :learns this)
							(. this :keep)
							(. this :earn +earn_act)
							(defq act (rl-act agent saw))
							(set this :act act :saw saw)
							(first (first act)))
						((first (rl-best agent saw)))))
					(set this :held +nerve_holds :tilt (case pick
						(+nerve_act_own :nil)
						(+nerve_act_along (list ax az))
						(+nerve_act_back (list (neg ax) (neg az)))
						(+nerve_act_side (list sx sz))
						(+nerve_act_aside (list (neg sx) (neg sz)))
						(:t :brake))))
				(set this :held (dec (get :held this)))
				(case (defq tilt (get :tilt this))
					(:nil)
					(:brake (bind '(vx & vz) (. try :vel))
						(setq x (nerve-hold (* vx (const (neg +nerve_brakes))) +double_1) z (nerve-hold (* vz (const (neg +nerve_brakes))) +double_1)))
					(:t (setq x (first tilt) z (second tilt))))))
		(list x z))
	)

(defun nerve-load (&optional file)
	; (nerve-load [file]) -> :nil | nerve
	;the network of a file, (description params), else the best there is
	(when (defq f (file-stream (ifn file "apps/demos/worlds/nerve.tre")))
		(bind '(description params) (tree-load f))
		(Nerve (nerve-agent (nn-model description :doubles) params))))

(defun drill-meets (board way timed)
	; (drill-meets board way timed) -> num
	;how many of the next steps of a way are by what ends the ball, or with
	;timed into what is to be waited for or is hot
	(defq on (board-on board) world (last board) w (first board) walls (elem-get board +board_walls) out 0)
	(each! (lambda ((step aim & cell &ignore))
			(cond
				((= step +go_flip) (setq world (world-other world)))
				(timed (if (or (play-timed? on aim world) (trick-at? +trick_furnace on aim world)) (++ out)))
				((each (lambda (to) (defq far (cell-by w to cell))
							(and (< -1 far (length on)) (not (wall-stops? walls cell to world 0)) (defq item (item-at on far world))
								(or (= (first item) +trick_gap) (item-is? item +trait_ends)) (++ out)))
						(list +go_north +go_east +go_south +go_west)))))
		(list (bot-cells board (board-start board) way +double_0)) 0 (min +drill_looks (length way)))
	out)

(defun drill-made (boards grade seed)
	; (drill-made boards grade seed) -> (drill seed)
	;a drill, (board way feel home grade super), a level begun some way on
	;with the black ball near, where there is that to be met which it is hard
	;to have it by, and the next seed
	(defq out :nil pick (lambda (n) (bind '(v s) (rnd-next seed)) (setq seed s) (min (dec n) (n2i (* v (n2d n))))))
	(until out
		(defq board (cat (elem-get boards (pick (length boards)))) at (pick (* (first board) (second board))) timed (< (pick 4) 3))
		(unless (board-used? board at)
			(elem-set board +board_start at)
			(elem-set board +board_world (if (= (pick 2) 0) +side_light +side_dark))
			(defq way (first (board-solve board (board-start board))))
			(when (and way (> (length way) +drill_steps) (>= (drill-meets board way timed) (if timed 1 2)))
				(defq homes (list))
				(each (# (and %0 (<= 1 %0 4) (not (board-used? board (!))) (push homes (!)))) (foe-field board (board-on board) (last board) 0 at))
				(if (nempty? homes)
					(setq out (list board way (pick (length *feels*)) (elem-get homes (pick (length homes))) grade (= (pick 4) 0)))))))
	(list out seed))

(defun drill-play (drill nerve)
	; (drill-play drill nerve) -> (how secs)
	;a drill played by the bot, with a nerve if there is one: :done, :lost, or
	;:slow if it was neither in the time there is
	(bind '(board way feel home grade super) drill)
	(defq try (Roll board (elem-get *feels* feel)) rough (const (n2d 0.75)) bot (Bot board try way rough) n 0 how :nil least (length way) done (- least +drill_steps)
		earn (# (if nerve (. nerve :earn %0))))
	(set try :foe (Foe try (last board) home grade super))
	(until (or how (> (++ n) (const (* +roll_rate +drill_secs))))
		(bind '(x z) (cond ((not bot) (if (. try :lip?) (bot-off try) (list +double_0 +double_0))) (nerve (. nerve :lean bot)) ((. bot :lean))))
		(defq said (. try :step +roll_dt x z) out (if bot (. bot :on said +roll_dt)))
		(cond
			((find +said_lost said) (setq how :lost) (earn +earn_lost))
			((or (eql out :t) (find +said_won said)) (setq how :done) (earn +earn_done))
			((or out (not bot))
				(if bot (earn +earn_off))
				(setq bot :nil)
				(unless (or (. try :lip?) (. try :danger?))
					(cond
						((defq left (board-left (. try :board_left) (. try :play) (. try :had?)))
							(setq bot (Bot board try left rough) least (max least (length left))))
						((setq how :lost) (earn +earn_lost)))))
			(:t (defq left (- (length (get :steps bot)) (get :i bot)))
				(when (< left least)
					(earn (* +earn_step (n2d (- least left))))
					(setq least left)
					(when (<= left done) (setq how :done) (earn +earn_done))))))
	;cut short: what it thinks is to come yet
	(and nerve (get :learns nerve)
		(. nerve :end (if (or how (not (get :act nerve))) +double_0 (third (get :act nerve)))))
	(list (ifn how :slow) (/ n +roll_rate)))

;module
(export-classes '(Nerve))
(export-symbols '(nerve-model nerve-start nerve-agent nerve-frame nerve-sight nerve-load drill-made drill-play))
(env-pop)
