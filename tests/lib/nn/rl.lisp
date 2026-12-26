;assures lib/nn/adam
(report-header "Neural networks: Adam, and an agent learnt by reinforcement")

(import "lib/nn/rl.inc")
(import "lib/consts/numbers.inc")

(defun rl-test-close? (a b close)
	; (rl-test-close? a b close) -> :t | :nil
	(< (abs (- a b)) close))

;Adam down a bowl, (x - c)^2, its slope 2 (x - c), to its foot
(defq rl_c (doubles +double_1 +double_-2 +double_3) rl_x (doubles +double_0 +double_0 +double_0)
	rl_adam (adam-make rl_x))
(times 2000
	(defq rl_g (nums-sub rl_x rl_c (cat rl_x)))
	(adam-step rl_x (nums-scale rl_g +double_2 rl_g) rl_adam (str-to-double "0.05")))
(assert-true "Adam to the foot of a bowl" (every (# (rl-test-close? %0 %1 (str-to-double "0.01"))) rl_x rl_c))
(assert-true "Adam's state of its params' kind" (floats? (first (adam-make (floats +float_1)))))

;a network of two heads, a bell of two and a choice of three, and its
;value; its params of a seed, so the same everywhere
(defq rl_heads '((:gauss 2) (:choice 3))
	rl_model (nn-model '((:input 4) (:dense 8 :tanh) (:dense 6 :none) (:loss :mse)))
	rl_obs (doubles +double_1/2 +double_-1/4 (const (n2d 0.75)) +double_1/10))
(defun rl-test-agent (seed)
	; (rl-test-agent seed) -> agent
	(defq params (rnd-normals seed (nn-params rl_model)))
	(rl-agent rl_model (nums-scale params (str-to-double "0.3") params) rl_heads (inc seed)))
(assert-error "outputs not the heads' and a value" (rl-agent rl_model (nn-init rl_model) '((:gauss 2)) 1)
	{Outputs not the heads' and a value !})

;its acts, of its seed the same each time
(defq rl_agent (rl-test-agent 11) rl_acted (rl-act rl_agent rl_obs))
(bind '(rl_action rl_logp rl_value) rl_acted)
(assert-eq "a bell's numbers, two" 2 (length (first rl_action)))
(assert-true "a choice of three" (<= 0 (second rl_action) 2))
(assert-true "the same of the same seed" (eql (first (first (rl-act (rl-test-agent 11) rl_obs))) (first rl_action)))
(assert-true "its log chance below 0 for a choice" (< (log (max (first (rl-chances (doubles +double_1 +double_2) 0 2)) +rl_least)) +double_0))
(bind '(rl_means rl_pick) (rl-best rl_agent rl_obs))
(assert-true "the likeliest, means within -1 to 1" (every (# (<= +double_-1 %0 +double_1)) rl_means))

;the slope of one act's loss, by each output and each spread, as a
;difference of the loss either side says it, inside the clip and out
(defq rl_h (str-to-double "1e-6") rl_return (str-to-double "0.3") rl_close (str-to-double "1e-5")
	rl_out (cat (nn-forward rl_model (elem-get rl_agent +rl_net) rl_obs (elem-get rl_agent +rl_scratch))))
(each (lambda ((was advantage))
		(bind '(& e spreads_e) (rl-sample-error rl_agent rl_out rl_action (+ rl_logp was) advantage rl_return))
		(assert-true "each output's slope as the loss says"
			(every (lambda (slope)
					(defq up (cat rl_out) down (cat rl_out) i (!))
					(elem-set up i (+ (elem-get up i) rl_h))
					(elem-set down i (- (elem-get down i) rl_h))
					(rl-test-close? slope (/ (- (first (rl-sample-error rl_agent up rl_action (+ rl_logp was) advantage rl_return))
							(first (rl-sample-error rl_agent down rl_action (+ rl_logp was) advantage rl_return)))
						(* +double_2 rl_h)) rl_close))
				e))
		(assert-true "each spread's slope as the loss says"
			(every (lambda (slope)
					(defq spreads (elem-get rl_agent +rl_spreads) i (!) at (elem-get spreads i))
					(elem-set spreads i (+ at rl_h))
					(defq up (first (rl-sample-error rl_agent rl_out rl_action (+ rl_logp was) advantage rl_return)))
					(elem-set spreads i (- at rl_h))
					(defq down (first (rl-sample-error rl_agent rl_out rl_action (+ rl_logp was) advantage rl_return)))
					(elem-set spreads i at)
					(rl-test-close? slope (/ (- up down) (* +double_2 rl_h)) rl_close))
				spreads_e)))
	(list (list +double_1/20 (const (n2d 0.7))) (list +double_-1/20 (const (n2d -0.7))) (list +double_1/2 (const (n2d 0.7))) (list +double_-1/2 (const (n2d -0.7)))))

;the advantages and returns, GAE: two acts earning 1 each, then a run cut
;short, its value on 2. Worked by hand from the discount g and the GAE's l,
;so they hold whichever the learner is given: the first act's advantage
;1/2 + g/2 + gl/2, its return 1/2 more, the last's of a run 1/2, one cut
;short 1 + 2g. Of 0.99 and 0.95, 1.46525 1.96525 and 2.98
(defq rl_told (list (list :o :a +double_0 +double_1/2 +double_1) (list :o :a +double_0 +double_1/2 +double_1) (list +double_0)
	(list :o :a +double_0 +double_0 +double_1) (list +double_2)))
(defq rl_adv (rl-advantages rl_told) rl_gl (* +rl_gamma +rl_lambda))
(assert-eq "an advantage each act" 3 (length rl_adv))
(assert-true "the first's advantage and return"
	(and (rl-test-close? (elem-get (first rl_adv) 3) (* +double_1/2 (+ +double_1 +rl_gamma rl_gl)) rl_close)
		(rl-test-close? (elem-get (first rl_adv) 4) (* +double_1/2 (+ +double_2 +rl_gamma rl_gl)) rl_close)))
(assert-true "the last of a run's" (rl-test-close? (elem-get (second rl_adv) 3) +double_1/2 rl_close))
(assert-true "a run cut short goes on at its value" (rl-test-close? (elem-get (third rl_adv) 3) (+ +double_1 (* +double_2 +rl_gamma)) rl_close))

;learnt: the choice of three that earns, and each bell's number that
;earns most, as near as it can, each act a run of its own
(defq rl_learner (rl-test-agent 23) rl_want (doubles +double_1/2 (str-to-double "-0.3")))
(times 120
	(times 128
		(defq rl_did (rl-act rl_learner rl_obs))
		(bind '((xs pick) &ignore) rl_did)
		(defq d (nums-sub xs rl_want (cat xs)))
		(rl-keep rl_learner rl_obs rl_did (- (if (= pick 2) +double_1 +double_0) (nums-dot d d)))
		(rl-end rl_learner +double_0))
	(rl-learn rl_learner))
(bind '(rl_means rl_pick) (rl-best rl_learner rl_obs))
(assert-eq "learnt the choice that earns" 2 rl_pick)
(assert-true "learnt the numbers that earn" (every (# (rl-test-close? %0 %1 (str-to-double "0.1"))) rl_means rl_want))
(assert-eq "told of none, learns nothing" 0 (second (rl-learn rl_learner)))

;an agent of choices alone, no spreads: of three the last is what earns,
;and it learns to take it
(defq rl_pick_model (nn-model '((:input 1) (:dense 4 :tanh) (:dense 4 :none) (:loss :mse)) :doubles)
	rl_picker (rl-agent rl_pick_model (nn-init rl_pick_model) '((:choice 3)) 5 :nil :nil (str-to-double "0.02"))
	rl_pick_saw (doubles +double_1))
(times 12
	(times 40
		(defq acted (rl-act rl_picker rl_pick_saw))
		(rl-keep rl_picker rl_pick_saw acted (if (= (first (first acted)) 2) +double_1 +double_0))
		(rl-end rl_picker +double_0))
	(rl-learn rl_picker))
(assert-eq "an agent of choices alone learns which earns" 2 (first (rl-best rl_picker rl_pick_saw)))
