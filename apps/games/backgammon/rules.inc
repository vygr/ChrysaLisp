;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Backgammon, its rules: where the men are, what the dice let one who has thrown
; them do, and the throws of a game, that are all there from its start.
;
; The men of a side are a nums by its own count of the points, how many on each: 1
; to 24, its home the first six, +men_off for those borne off and +men_bar for those
; on the bar. A point of the one is the other's (- +men_bar point).
;
; A throw is gone by a die at a time. One who can must use as many of his dice as he
; can, and if only the one of two, the higher.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq +men_off 0 +men_bar 25 +men_size 26 +men_home 6 +men_many 15
	;so many on a point and the other may not come to it
	+men_hold 2
	+die_sides 6)

;module
(env-push)

(defun men-opens ()
	; (men-opens) -> men
	;a side as a game begins
	(reduce (lambda (men (at many)) (elem-set men at many)) '((24 2) (13 5) (8 3) (6 5))
		(nums 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0)))

(defun men-pips (men)
	; (men-pips men) -> num
	;how far all of a side have to go
	(defq out 0)
	(each (# (setq out (+ out (* %0 (!))))) men)
	out)

(defun men-last (men)
	; (men-last men) -> point
	;how far back the last of a side is
	(defq at +men_bar)
	(while (and (> at 0) (= (elem-get men at) 0)) (-- at))
	at)

(defun men-from (ours theirs die)
	; (men-from ours theirs die) -> (point ...)
	;where there is a man that may go so far: one on the bar before any other, none to where two of theirs are,
	;and off only when all are home, by more than he has to go only if none is behind him
	(defq last_at (men-last ours) out (list))
	(each! (lambda (many)
			(when (> many 0)
				(defq at (!) to (- at die))
				(if (if (> to +men_off)
						(< (elem-get theirs (- +men_bar to)) +men_hold)
						(and (<= last_at +men_home) (or (= to +men_off) (= at last_at))))
					(push out at))))
		(list ours) (if (= last_at +men_bar) +men_bar 1) (inc last_at))
	out)

(defun men-step (ours theirs at die)
	; (men-step ours theirs point die) -> (ours theirs hit)
	;a man gone so far, and one of theirs who was alone there on the bar, hit :t if there was
	(defq to (max +men_off (- at die)) ours (cat ours) other (- +men_bar to) hit (and (> to +men_off) (> (elem-get theirs other) 0)))
	(elem-set ours at (dec (elem-get ours at)))
	(elem-set ours to (inc (elem-get ours to)))
	(when hit
		(setq theirs (cat theirs))
		(elem-set theirs other 0)
		(elem-set theirs +men_bar (inc (elem-get theirs +men_bar))))
	(list ours theirs hit))

(defun dice-orders (dice)
	; (dice-orders (die ...)) -> ((die ...) ...)
	;the ways round some dice may be used
	(if (or (< (length dice) 2) (= (first dice) (second dice))) (list dice) (list dice (reverse dice))))

(defun men-most (ours theirs dice)
	; (men-most ours theirs (die ...)) -> num
	;how many of some dice can be used
	(defq most_used 0 all (length dice) stack (map (# (list ours theirs %0)) (dice-orders dice)))
	(while (and (< most_used all) (defq this_one (pop stack)))
		(bind '(ours theirs dice) this_one)
		(setq most_used (max most_used (- all (length dice))))
		(when (nempty? dice)
			(defq die (first dice) left (rest dice))
			(each (lambda (at)
					(bind '(ours theirs &ignore) (men-step ours theirs at die))
					(push stack (list ours theirs left)))
				(men-from ours theirs die))))
	most_used)

(defun dice-less (dice die)
	; (dice-less (die ...) die) -> (die ...)
	;what is left as one is used
	(defq at (find die dice))
	(cat (slice dice 0 at) (slice dice (inc at) -1)))

(defun men-steps (ours theirs dice)
	; (men-steps ours theirs (die ...)) -> ((point die) ...)
	;what may be done next with the dice that are left
	(defq most_used (men-most ours theirs dice) out (list) kinds (if (= (length (dice-orders dice)) 1) (slice dice 0 (min 1 (length dice))) dice))
	(when (> most_used 0)
		(each (lambda (die)
				(defq left (dice-less dice die))
				(each (lambda (at)
						(bind '(ours theirs &ignore) (men-step ours theirs at die))
						(if (= (inc (men-most ours theirs left)) most_used) (push out (list at die))))
					(men-from ours theirs die)))
			kinds)
		;only one of the two can be used: the higher, if that can
		(and (= most_used 1) (> (length kinds) 1)
			(nempty? (defq high (filter (# (= (second %0) (max (first dice) (second dice)))) out)))
			(setq out high)))
	out)

(defun dice-mixed (num)
	; (dice-mixed num) -> num
	;another number, every bit of it by all of those of this one. Nought is not left as it is, for ever
	(setq num (* (+ num 0x632be59bd9b4e019) 0x9e3779b97f4a7c15) num (* (logxor num (>>> num 32)) 0xd6e8feb86659fd93))
	(logxor num (>>> num 32)))

(defun dice-thrown (seed num)
	; (dice-thrown seed num) -> (die die)
	;a throw of a game, by its seed and how many there were before it, so one that is taken back is the same again:
	;the higher first. The first is one die of each side, white's first, thrown till they differ
	(defq state (dice-mixed (+ (dice-mixed seed) num)) side (# (inc (% (logand (>>> state %0) 0xffffff) +die_sides))))
	(while (and (= num 0) (= (side 0) (side 32))) (setq state (dice-mixed state)))
	(defq a (side 0) b (side 32))
	(if (or (= num 0) (>= a b)) (list a b) (list b a)))

(defun dice-all (throw)
	; (dice-all (die die)) -> (die ...)
	;what there is to use of a throw, a double twice over
	(if (= (first throw) (second throw)) (cat throw throw) throw))

;module
(export-symbols '(men-opens men-pips men-last men-from men-step men-most men-steps dice-mixed dice-thrown dice-all dice-less))
(env-pop)
