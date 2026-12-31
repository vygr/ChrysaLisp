(report-header "Reinforcement learning: the kernel that draws what each actor does, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/rl_rows.inc")

;an act of two numbers, their spreads' logs 0 and -1, at the second step of
;a run of many actors, each of the same outputs
(defq ra_before :nil ra_acts 2 ra_actors 256 ra_step 1 ra_wide (+ ra_acts +rl_more_size) ra_spreads (nk-floats '(0 -1))
	ra_out (nk-floats (apply (const cat) (map! (# '(0.5 -0.25 7)) '() 0 ra_actors)))
	ra_half_log_2pi (* +double_1/2 (log +double_2pi)))
(defun ra-run (seed best)
	;the rows of the step, a list an actor
	(defq told (last (nk-run "lib/nn/shaders/rl_act.shader"
			(list (list 'acts ra_acts) (list 'step ra_step) (list 'actors ra_actors) (list 'seed seed) (list 'best best))
			ra_actors (list ra_out ra_spreads (nk-room (* 2 ra_actors ra_wide))))))
	(setq ra_before (elem-get told (dec (* ra_actors ra_wide))))
	(map! (# (slice told (* (+ ra_actors (!)) ra_wide) (* (+ ra_actors (!) 1) ra_wide))) '() 0 ra_actors))
(defun ra-noise (row)
	;how many spreads from its mean each number of an act is
	(doubles (- (n2d (first row)) (tanh +double_1/2))
		(* (- (n2d (second row)) (tanh +double_-1/4)) (exp +double_1))))

;the likeliest act is its means, and the log of the chance of it the bells' tops
(defq ra_best (first (ra-run 5 1)) ra_want (nk-floats (list (tanh +double_1/2) (tanh +double_-1/4)
	(- +double_1 (* +double_2 ra_half_log_2pi)) 7)))
(assert-list-eq "the likeliest, the log of its chance, and its value" ra_want
	(nk-near ra_want (slice ra_best 0 (+ ra_acts +rl_more_worth 1))))
(assert-eq "nothing written of the step before" +nk_unset ra_before)

(defq ra_rows (ra-run 5 0) ra_drawn (reduce (# (cat %0 (ra-noise %1))) ra_rows (doubles)) ra_n (n2d (length ra_drawn)))
(assert-true "the log of the chance of each, of how far it is from the means"
	(every (# (< (abs (- (n2d (elem-get %0 (+ ra_acts +rl_more_logp)))
			(- +double_1 (* +double_2 ra_half_log_2pi) (* +double_1/2 (nums-dot (ra-noise %0) (ra-noise %0)))))) (const (n2d 0.001)))) ra_rows))
(assert-list-eq "drawn about their means, and as far as their spreads" '(:t :t) (list
	(< (abs (/ (nums-sum ra_drawn) ra_n)) +double_1/5)
	(< (const (n2d 0.75)) (/ (nums-dot ra_drawn ra_drawn) ra_n) (const (n2d 1.25)))))
(assert-list-eq "of the same seed the same" ra_rows (ra-run 5 0))
(assert-true "of another, others" (notany (# (eql (first %0) (first %1))) ra_rows (ra-run 6 0)))
