;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon, games played by its network, ./mind.inc, to learn from and to be
; measured by, for ./train.lisp and its children.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")
(import "./mind.inc")

;module
(env-push)

(defq
	;a game that has gone on for so many throws ends there, won by who is ahead, as those who know nothing may play for ever
	+game_longest 600
	;what the plain player, who has no network, makes of a point he holds and of a man alone, in pips
	+plain_held 6 +plain_alone 7)

(defun game-model (wide)
	; (game-model units) -> model
	(nn-model (list (list :input +sees) (list :dense wide :sigmoid) '(:dense 3 :sigmoid) '(:loss :mse)) :floats))

(defun game-net (mind)
	; (game-net (units params)) -> net
	(nn-batch-net (game-model (first mind)) (second mind)))

(defun plain-best (plays)
	; (plain-best (play ...)) -> (play worth)
	;who goes by how far each has to go, and holds points and leaves none alone where he can
	(defq best_worth -100000 best :nil)
	(each (lambda (play)
			(bind '(ours theirs &ignore) play)
			(defq worth (- (men-pips theirs) (men-pips ours)))
			(each! (lambda (many) (setq worth (+ worth (cond ((= many 1) (neg +plain_alone)) ((> many 1) +plain_held) (0))))) (list ours) 1 +men_bar)
			(if (> worth best_worth) (setq best_worth worth best play)))
		plays)
	(list best best_worth))

(defun game-played (net other seed &optional seen)
	; (game-played net other seed [(floats ...)]) -> points
	;a game of the dice of a seed, the first to throw played by one network and the second by the other, :nil the
	;plain player, and what it comes to for the first: 1 or 2, or less than 0. What each throw was made at is put in seen
	(defq ours (men-opens) theirs (men-opens) num 0 points 0 who net whose other sign 1)
	(while (and (= points 0) (< num +game_longest))
		(if seen (push seen (men-sees ours theirs)))
		(bind '(a b) (dice-thrown seed num))
		(when (nempty? (defq plays (men-plays ours theirs (dice-all (list (max a b) (min a b))))))
			(bind '(play &ignore) (if who (men-best who plays) (plain-best plays)))
			(setq ours (first play) theirs (second play)))
		(if (= (elem-get ours +men_off) +men_many)
			(setq points (* sign (if (= (elem-get theirs +men_off) 0) 2 1)))
			(if (= num (const (dec +game_longest))) (setq points (if (< (men-pips ours) (men-pips theirs)) sign (neg sign)))))
		(defq men ours side who)
		(setq ours theirs theirs men who whose whose side sign (neg sign) num (inc num)))
	points)

(defun game-learnt (model params rate later seed)
	; (game-learnt model params rate later seed) -> (params loss throws)
	;what comes of a game it plays itself: what it said as each throw was to be made is put nearer to what it said of
	;the next, or, later of it, to what came after that, on to how it ended, TD(later). The step is by the mean of its
	;throws: by all of them together one of 200 went four times as far as one of 50, past where it is steady
	(defq net (nn-batch-net model params) seen (list) points (game-played net net seed seen) many (length seen)
		xs (apply (const cat) seen) acts (nn-batch-forward net xs many) out (last acts) errors (cat out) loss 0f
		;the last throw was of who won, but where it was ended
		win (if (eql (> points 0) (= (logand many 1) 1)) 1f 0f) more (if (= (abs points) 2) 1f 0f) less 0f at many sooner (- 1f later))
	(while (>= (-- at) 0)
		(defq at_more (+ at many) at_less (+ at_more many) said (elem-get out at) said_more (elem-get out at_more) said_less (elem-get out at_less)
			off (- said win) off_more (- said_more more) off_less (- said_less less))
		(elem-set errors at off) (elem-set errors at_more off_more) (elem-set errors at_less off_less)
		(setq loss (+ loss (* off off)))
		;and what the one before, the other's, is to be nearer to
		(defq to_win (- 1f (+ (* sooner said) (* later win))) to_more (+ (* sooner said_less) (* later less)) to_less (+ (* sooner said_more) (* later more)))
		(setq win to_win more to_more less to_less))
	(defq grads (nn-batch-back net xs many acts errors))
	(list (nums-add params (nums-scale grads (/ (neg rate) (n2f many)) grads)) (/ loss (n2f many)) many))

(defun game-measure (net other seed games)
	; (game-measure net other seed games) -> (points wins)
	;twice so many games, each of the same dice from either side, so that luck is the same for both
	(defq points 0 wins 0)
	(each! (lambda ()
			(defq a (game-played net other (+ seed (!))) b (neg (game-played other net (+ seed (!)))))
			(setq points (+ points a b) wins (+ wins (if (> a 0) 1 0) (if (> b 0) 1 0))))
		'() 0 games)
	(list points wins))

;module
(export-symbols '(+game_longest game-model game-net game-played game-learnt game-measure))
(env-pop)
