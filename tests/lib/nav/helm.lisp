(report-header "Helm: the stick, the turn, the thrust and the way of a craft flown by hand")
(import "lib/consts/numbers.inc")
(import "lib/nav/helm.inc")

(defq hl_none (const (doubles 0d 0d 0d)) +hl_dead 0.1d +hl_tick 0.05d)
(defun hl-near? (a b)
	; (hl-near? a b) -> :t | :nil
	(every (# (< (abs (- %0 %1)) 0.001d)) a b))

(assert-true "the stick does nothing in its middle, and all it may at its edges"
	(and (= (helm-stick +hl_dead +hl_dead) (helm-stick (neg +hl_dead) +hl_dead) 0d)
		(= (helm-stick 1d +hl_dead) 1d) (= (helm-stick -1d +hl_dead) -1d)
		(hl-near? (doubles (helm-stick 0.55d +hl_dead)) (doubles 0.5d))))

;turned by what is asked, for as long as it takes to come right round to a
;quarter, eased to it at first
(defun hl-turned (asked)
	; (hl-turned asked) -> (right up back)
	;the axes of one that spins so already, a second on
	(bind '(turn spin) (helm-turn (quat-unity) asked asked +hl_tick 1d))
	(quat-axes turn))
(assert-list-eq "about its right the nose goes up, about its up the nose goes left, about its back it rolls to the left, its right side up" '(:t :t :t) (list
	(if (hl-near? (third (hl-turned (doubles +double_hpi 0d 0d))) (doubles 0d -1d 0d)) :t)
	(if (hl-near? (third (hl-turned (doubles 0d +double_hpi 0d))) (doubles 1d 0d 0d)) :t)
	(if (hl-near? (first (hl-turned (doubles 0d 0d +double_hpi))) (doubles 0d 1d 0d)) :t)))
(bind '(hl_turn hl_spin) (helm-turn (quat-unity) hl_none (doubles 1d 0d 0d) 0.5d 0.1d))
(assert-list-eq "a turn is come to, not begun at once, nothing asked and no spin, no turn" '(:t :t) (list
	(if (hl-near? hl_spin (doubles 0.2d 0d 0d)) :t)
	(eql (first (helm-turn hl_turn hl_none hl_none 1d 1d)) hl_turn)))

;thrust gets it up to speed and eases it off, no further than what is asked
(assert-list-eq "up to what is asked by so much, and off by so much, and off to a stop, not past it" '(:t :t) (list
	(if (hl-near? (helm-vel (doubles 0d 4d 4d) (doubles 8d 0d 4.5d) 2d 1d)
		(doubles 2d 3d 4.5d)) :t)
	(if (hl-near? (helm-vel (doubles 0.5d (neg 0.5d) 0d) hl_none 2d 1d) hl_none) :t)))

(assert-true "its ways are those of the world as it is turned"
	(hl-near? (helm-way (quat-unity) (doubles 1d 2d 3d)) (doubles 1d 2d (neg 3d))))
