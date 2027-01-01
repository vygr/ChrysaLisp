;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon, how well one stands: all there is to be done with a throw, and a
; network, lib/nn/, that is shown how the men are after it and says how it will end.
;
; It is shown them as who is to throw next has them, his first, so it is one network
; for both sides, and its three answers are his: how likely he is to win, and that it
; is a gammon, and how likely he is to lose by one. What he is worth is what he can
; look to win, a gammon twice a game, and the best of what one may do is what is
; worth the least to the other.
;
; How the men are is as Tesauro's TD-Gammon had it, four numbers a point for each
; side: is there one, two, three, and how many more, the bar, and those off; and how
; far each has to go, and whether the two have yet to pass each other. It learnt
; by playing itself, ./train.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/batch.inc")
(import "./rules.inc")

;one thing that may be done with a throw: the men after it, and the first man that goes, his point and his die
(enums +play 0
	(enum ours theirs at die))
;what the network says, of who is to throw
(enums +ends 0
	(enum win win_gammon lose_gammon))

;module
(env-push)

(defq +sees_point 4 +sees_side (+ (* +sees_point 24) 3) +sees (inc (* 2 +sees_side))
	;what is seen of so many men on a point
	*sees_many* (map! (lambda () (defq many (!))
			(floats (if (= many 1) 1f 0f) (if (>= many 2) 1f 0f) (if (>= many 3) 1f 0f) (/ (n2f (max 0 (- many 3))) 2f)))
		'() 0 (inc +men_many))
	;all there are to throw, and how likely each is, and how many of what may be done are looked into further
	*throws* (apply (const cat) (map (lambda (a) (map! (lambda (b) (list (list a b) (if (= a b) (/ 1f 36f) (/ 1f 18f)))) (list '(1 2 3 4 5 6)) 0 a)) '(1 2 3 4 5 6)))
	+look_few 3)

(defun men-plays-of (ours theirs dice)
	; (men-plays-of ours theirs (die ...)) -> (play ...)
	;what may be done with all of some dice, in that order, as far as they go: of those alike no man goes before one
	;who is further back, so no two come to the same. Of others they may
	(defq now (list (list ours theirs 0 0 +men_bar)) left dice alike (every (# (= %0 (first dice))) dice) used 0)
	(while (and (nempty? left) (nempty? (defq die (first left) next (reduce (lambda (out (ours theirs at first_die last_at))
				(reduce (lambda (out from)
						(when (or (not alike) (<= from last_at))
							(bind '(a b &ignore) (men-step ours theirs from die))
							(push out (list a b (if (= used 0) from at) (if (= used 0) die first_die) from)))
						out)
					(men-from ours theirs die) out)) now (list)))))
		(setq now next left (rest left) used (inc used)))
	(list used now))

(defun men-once (plays)
	; (men-once (play ...)) -> (play ...)
	;the first of those that leave the men the same
	(defq had (list))
	(filter (lambda ((ours theirs &ignore))
		(unless (find (defq men (cat ours theirs)) had) (push had men))) plays))

(defun men-plays (ours theirs dice)
	; (men-plays ours theirs (die ...)) -> (play ...)
	;all that may be done with what is left of a throw, each way the men may be after it the once. None if nothing can
	(defq ways (map (# (men-plays-of ours theirs %0)) (if (or (< (length dice) 2) (= (first dice) (second dice))) (list dice) (list dice (reverse dice))))
		most_used (reduce (const max) (map (const first) ways)) plays (if (= (first (first ways)) most_used) (second (first ways)) (list)))
	(cond
		((= most_used 0) (list))
		((= (length ways) 1) plays)
		;only the one, the higher if it can be
		((= most_used 1) (if (empty? plays) (second (second ways)) plays))
		((men-once (if (= (first (second ways)) most_used) (cat plays (second (second ways))) plays)))))

(defun men-sees (ours theirs)
	; (men-sees ours theirs) -> floats
	;what the network is shown, of who is to throw
	(defq side (lambda (men)
			(cat (apply (const cat) (map! (# (elem-get *sees_many* %0)) (list men) 1 +men_bar))
				(floats (/ (n2f (elem-get men +men_bar)) 2f) (/ (n2f (elem-get men +men_off)) 15f) (/ (n2f (men-pips men)) 167f)))))
	(cat (side ours) (side theirs) (if (> (+ (men-last ours) (men-last theirs)) +men_bar) (const (floats 1f)) (const (floats 0f)))))

(defun men-ends (ours theirs)
	; (men-ends ours theirs) -> :nil | floats
	;how it has ended for who is to throw, if the other has all his off
	(if (= (elem-get theirs +men_off) +men_many) (floats 0f 0f (if (= (elem-get ours +men_off) 0) 1f 0f))))

(defun men-judge (net places)
	; (men-judge net ((ours theirs) ...)) -> floats
	;what each is worth to who is to throw, from -2 to 2
	(defq many (length places) out (last (nn-batch-forward net (apply (const cat) (map (lambda ((ours theirs &ignore)) (men-sees ours theirs)) places)) many))
		row (# (slice out (* %0 many) (* (inc %0) many))) worths (nums-sub (row +ends_win_gammon) (row +ends_lose_gammon)))
	(nums-add worths (nums-scale (row +ends_win) 2f) worths)
	(defq worths (nums-sub worths (fill (floats) many 1f)))
	(each (lambda ((ours theirs &ignore)) (if (defq ends (men-ends ours theirs)) (elem-set worths (!) (- -1f (elem-get ends +ends_lose_gammon))))) places)
	worths)

(defun men-best (net plays)
	; (men-best net (play ...)) -> (play worth)
	;the one worth least to the other, and what it is worth to who makes it
	(defq worths (men-judge net (map (lambda ((ours theirs &ignore)) (list theirs ours)) plays)) low (reduce (const min) worths))
	(list (elem-get plays (find low worths)) (neg low)))

(defun men-ranked (net plays most_kept)
	; (men-ranked net (play ...) num) -> ((worth play) ...)
	;the best few, the best first, each by what it is worth to who makes it
	(defq worths (men-judge net (map (lambda ((ours theirs &ignore)) (list theirs ours)) plays)))
	(slice (sort (map (# (list (neg %0) %1)) worths plays) (# (if (> (first %0) (first %1)) -1 1))) 0 (min most_kept (length plays))))

(defun men-throws (mind ours theirs best)
	; (men-throws net ours theirs (lambda ((play ...)) worth)) -> float
	;what it is worth to who is to throw, by all he may throw, and the best of what may be done with each
	(if (defq ends (men-ends ours theirs))
		(- -1f (elem-get ends +ends_lose_gammon))
		(reduce (lambda (out (throw chance))
				(task-slice)
				(defq plays (men-plays ours theirs (dice-all throw)))
				(+ out (* chance (if (empty? plays) (neg (first (men-judge mind (list (list theirs ours))))) (best plays)))))
			*throws* 0f)))

(defun men-look-once (net ours theirs)
	; (men-look-once net ours theirs) -> float
	(men-throws net ours theirs (# (second (men-best net %0)))))

(defun men-look (net ours theirs further)
	; (men-look net ours theirs :t|:nil) -> float
	;by all who is to throw may throw, or, further, with the best of a few by what the other may then throw too
	(if further
		(men-throws net ours theirs (lambda (plays)
			(reduce (# (max %0 (neg (men-look-once net (second (second %1)) (first (second %1)))))) (men-ranked net plays +look_few) -3f)))
		(men-look-once net ours theirs)))

;module
(export-symbols '(*throws* +look_few men-ranked men-look +sees *sees_many* men-plays men-sees men-ends men-judge men-best))
(env-pop)
