(report-header "Helm: the stick, the turn, the thrust and the way of a craft flown by hand")
(import "lib/nav/helm.inc")

(defq hl_none (const (doubles +double_0 +double_0 +double_0)) +hl_dead +double_1/10 +hl_tick +double_1/20)
(defun hl-near? (a b)
	; (hl-near? a b) -> :t | :nil
	(every (# (< (abs (- %0 %1)) (const (n2d 0.001)))) a b))

(assert-true "the stick does nothing in its middle, and all it may at its edges"
	(and (= (helm-stick +hl_dead +hl_dead) (helm-stick (neg +hl_dead) +hl_dead) +double_0)
		(= (helm-stick +double_1 +hl_dead) +double_1) (= (helm-stick +double_-1 +hl_dead) +double_-1)
		(hl-near? (doubles (helm-stick (const (n2d 0.55)) +hl_dead)) (doubles +double_1/2))))

;turned by what is asked, for as long as it takes to come right round to a
;quarter, eased to it at first
(defun hl-turned (asked)
	; (hl-turned asked) -> (right up back)
	;the axes of one that spins so already, a second on
	(bind '(turn spin) (helm-turn (quat-unity) asked asked +hl_tick +double_1))
	(quat-axes turn))
(assert-list-eq "about its right the nose goes up, about its up the nose goes left, about its back it rolls to the left, its right side up" '(:t :t :t) (list
	(if (hl-near? (third (hl-turned (doubles +double_hpi +double_0 +double_0))) (doubles +double_0 +double_-1 +double_0)) :t)
	(if (hl-near? (third (hl-turned (doubles +double_0 +double_hpi +double_0))) (doubles +double_1 +double_0 +double_0)) :t)
	(if (hl-near? (first (hl-turned (doubles +double_0 +double_0 +double_hpi))) (doubles +double_0 +double_1 +double_0)) :t)))
(bind '(hl_turn hl_spin) (helm-turn (quat-unity) hl_none (doubles +double_1 +double_0 +double_0) +double_1/2 +double_1/10))
(assert-list-eq "a turn is come to, not begun at once, nothing asked and no spin, no turn" '(:t :t) (list
	(if (hl-near? hl_spin (doubles +double_1/5 +double_0 +double_0)) :t)
	(eql (first (helm-turn hl_turn hl_none hl_none +double_1 +double_1)) hl_turn)))

;thrust gets it up to speed and eases it off, no further than what is asked
(assert-list-eq "up to what is asked by so much, and off by so much, and off to a stop, not past it" '(:t :t) (list
	(if (hl-near? (helm-vel (doubles +double_0 +double_4 +double_4) (doubles +double_8 +double_0 (const (n2d 4.5))) +double_2 +double_1)
		(doubles +double_2 +double_3 (const (n2d 4.5)))) :t)
	(if (hl-near? (helm-vel (doubles +double_1/2 (neg +double_1/2) +double_0) hl_none +double_2 +double_1) hl_none) :t)))

(assert-true "its ways are those of the world as it is turned"
	(hl-near? (helm-way (quat-unity) (doubles +double_1 +double_2 +double_3)) (doubles +double_1 +double_2 (neg +double_3))))
