(report-header "Reinforcement learning: the kernel of the error of an act, PPO, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/rl.inc")
(import "lib/nn/rl_rows.inc")

;acts of two numbers, each with how much likelier it was when acted, a log,
;and its gain: inside the clip and out of it, either way, and what the CPU
;says of each, (rl-sample-error)
(defq rs_acts 2 rs_outs (doubles +double_1/4 +double_-1/2 (const (n2d 0.75))) rs_did (doubles +double_1/2 (const (n2d -1.25))) rs_back +double_1/4
	rs_spreads (doubles +double_-1/2 +double_-1/4)
	rs_model (nn-model '((:input 1) (:dense 3 :none) (:loss :mse)))
	rs_agent (rl-agent rs_model (nn-init rs_model) '((:gauss 2)) 1 rs_spreads)
	;the log of the chance of it now
	rs_logp (neg (reduce (const +) (map (lambda (did out log_sd)
			(defq z (/ (- did (tanh out)) (exp log_sd)))
			(+ (* +double_1/2 z z) log_sd +rl_half_log_2pi)) rs_did rs_outs rs_spreads) +double_0))
	rs_cases '((0.0625 0.75) (-0.0625 -0.75) (0.5 0.75) (0.5 -0.75) (-0.5 0.75) (-0.5 -0.75)) rs_batch (length rs_cases)
	;the gains are given as they were before they were spread about their mean
	rs_mean +double_2 rs_scale +double_1/2
	rs_told (apply (const cat) (map (lambda ((was gain))
		(nk-floats (list (first rs_did) (second rs_did) (+ rs_logp (n2d was)) +double_0 (+ rs_mean (/ (n2d gain) rs_scale)) rs_back))) rs_cases))
	rs_out (apply (const cat) (map! (lambda () (nums-convert rs_outs (floats))) '() 0 rs_batch)))
(bind '(& & & rs_dz rs_ds rs_says) (nk-run "lib/nn/shaders/rl_loss.shader"
	(list (list 'acts rs_acts) (list 'batch rs_batch) (list 'gain_mean rs_mean) (list 'gain_scale rs_scale)
		(list 'clip +rl_clip) (list 'value_part +rl_value) (list 'entropy_part +rl_entropy)) rs_batch
	(list rs_out rs_told (nums-convert rs_spreads (floats)) (nk-room (* rs_batch 3)) (nk-room (* rs_batch rs_acts)) (nk-room (* rs_batch 2)))))
(each (lambda ((was gain))
		(bind '(loss e spreads_e) (rl-sample-error rs_agent rs_outs (list rs_did) (+ rs_logp (n2d was)) (n2d gain) rs_back))
		(defq i (!) of (cat " of an act likelier by " (str was) ", its gain " (str gain)) e (nums-convert e (floats)) spreads_e (nums-convert spreads_e (floats)))
		(assert-list-eq (cat "the error at each output" of) e (nk-near e (slice rs_dz (* i 3) (* (inc i) 3))))
		(assert-list-eq (cat "at each spread" of) spreads_e (nk-near spreads_e (slice rs_ds (* i rs_acts) (* (inc i) rs_acts))))
		(assert-list-eq (cat "the loss" of) (floats (n2f loss)) (nk-near (doubles loss) (slice rs_says i (inc i))))
		(assert-list-eq (cat "how much less likely it is" of) (nk-floats (list was)) (nk-near (nk-floats (list was)) (slice rs_says (+ rs_batch i) (+ rs_batch i 1)))))
	rs_cases)
;one gone as far as it may has only the value's error, 1/2 of 3/4 less 1/4
(defq rs_want (nk-floats '(0 0 0.25)))
(assert-list-eq "past the clip the act pushes nothing" rs_want (nk-near rs_want (slice rs_dz (* 4 3) (* 5 3))))
