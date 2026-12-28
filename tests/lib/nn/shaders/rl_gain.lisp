(report-header "Reinforcement learning: the kernel of how much more an act earned than expected, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/rl_rows.inc")

;an act of one number, two actors, a run of three, their values 1 2 3 and
;then 4, half kept and half of that by lambda. The first earns 1 each time
;and goes on; the second earns 2, ends for good at the second act, and is
;cut short at the third, where its own value stands for what would come.
;By hand, from the last back
(defq rg_wide (+ 1 +rl_more_size) rg_actors 2 rg_run 3 rg_acts (* rg_actors rg_run)
	rg_told (nk-room (* rg_wide (+ rg_acts rg_actors))) rg_sums (nk-room (* rg_acts +rl_sums_size))
	rg_earned (cat rg_sums))
(defun rg-col (field)
	;a field of each act told, step by step, an actor at a time
	(map! (# (elem-get rg_told (+ (* (!) rg_wide) 1 field))) '() 0 rg_acts))
(defun rg-sum (which)
	(slice rg_sums (* rg_acts which) (* rg_acts (inc which))))
(each! (# (elem-set rg_told (+ (* (!) rg_wide) 1 +rl_more_worth) (n2f (inc (/ (!) rg_actors))))) '() 0 (+ rg_acts rg_actors))
(each (lambda (paid end)
		(elem-set rg_earned (+ (* (!) +rl_earned_size) +rl_earned_paid) (n2f paid))
		(elem-set rg_earned (+ (* (!) +rl_earned_size) +rl_earned_end) (n2f end)))
	'(1 2 1 2 1 2) (list +rl_end_on +rl_end_on +rl_end_on +rl_end_good +rl_end_on +rl_end_short))
(nk-run "lib/nn/shaders/rl_gain.shader" (list '(acts 1) (list 'run rg_run) (list 'actors rg_actors) '(keep 0.5) '(lambda 0.5))
	rg_actors (list rg_earned rg_told rg_sums))
(defq rg_gains (nk-floats '(1.125 2 0.5 0 0 0.5)))
(assert-list-eq "the gain of each act" rg_gains (rg-col +rl_more_gain))
(assert-list-eq "what it earned from there on, the gain and its value" (nk-floats '(2.125 3 2.5 2 3 3.5)) (rg-col +rl_more_earned))
(assert-list-eq "the value it was given left as it was" (nk-floats '(1 1 2 2 3 3)) (rg-col +rl_more_worth))
(assert-list-eq "the act before them too" +nk_unset (first rg_told))
(assert-list-eq "for the CPU, every gain" rg_gains (rg-sum +rl_sums_gain))
(assert-list-eq "every value" (nk-floats '(1 1 2 2 3 3)) (rg-sum +rl_sums_worth))
(assert-list-eq "and all that was earned" (nk-floats '(1 2 1 2 1 2)) (rg-sum +rl_sums_paid))
