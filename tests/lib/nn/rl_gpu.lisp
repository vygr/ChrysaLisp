;assures lib/nn/rl_gpu
(report-header "Neural networks: many actors learnt by reinforcement on the GPU")

(import "lib/nn/rl_gpu.inc")
(import "lib/consts/numbers.inc")

;a network that sees 3 numbers and does 2
(defq rg_model (nn-model '((:input 3) (:dense 16 :tanh) (:dense 3 :none) (:loss :mse)) :floats) rg_twin (nn-model '((:input 3) (:dense 16 :tanh) (:dense 3 :none) (:loss :mse)))
	rg_params (nums-scale (rnd-normals 5 (nn-params rg_twin)) (const (n2d 0.3))) rg_actors 64 rg_run 4 rg_many (* rg_actors rg_run)
	rg_obs (rnd-normals 9 (* (+ rg_many rg_actors) 3)) rg_near (const (n2d 0.0002)))

(defun rg-kept (buf n) (nums-convert (gpu-read buf 0 (fill (cap n (floats)) n +float_0)) (doubles)))
(defun rg-far (a b) (reduce (const max) (nums-abs (nums-sub a b)) +double_0))

(cond
	((= (gpu-format) +gpu_code_none) (test-skip "actors learnt on the GPU" "this node has no GPU"))
	(:t (defq rg_rl (rl-gpu rg_model rg_params rg_actors rg_run rg_many) rg_told (rl-gpu-buf rg_rl +rl_buf_told) rg_row (rl-gpu-row rg_rl))
		(gpu-write (rl-gpu-buf rg_rl +rl_buf_obs) 0 (nums-convert rg_obs (floats)))
		(times rg_run (rl-gpu-wait (rl-gpu-act rg_rl (!) (+ (!) 100))))
		(defq rg_kept (rg-kept rg_told (* rg_many rg_row)) rg_net (nn-net rg_twin rg_params) rg_work (nn-scratch rg_twin)
			rg_rows (map! (# (slice rg_kept (* (!) rg_row) (* (inc (!)) rg_row))) '() 0 rg_many)
			rg_outs (map! (# (cat (nn-forward rg_twin rg_net (slice rg_obs (* (!) 3) (* (inc (!)) 3)) rg_work))) '() 0 rg_many)
			rg_sd (exp +rl_spread) rg_zs (reduce (const cat) (map (lambda (row out) (nums-scale (nums-sub (slice row 0 2) (doubles (tanh (first out)) (tanh (second out)))) (recip rg_sd))) rg_rows rg_outs) (doubles))
			rg_mean (/ (nums-sum rg_zs) (n2d (length rg_zs))) rg_wide (/ (nums-dot rg_zs rg_zs) (n2d (length rg_zs))))
		(assert-true "its value is the network's" (every (lambda (row out) (< (abs (- (elem-get row 3) (third out))) rg_near)) rg_rows rg_outs))
		(assert-true "its acts are about their means, as far as their spread" (and (< (abs rg_mean) (const (n2d 0.15))) (< (const (n2d 0.75)) rg_wide (const (n2d 1.25)))))
		(assert-true "the log of the chance of each" (every (lambda (row)
			(defq i (!) z (slice rg_zs (* i 2) (* (inc i) 2)))
			(< (abs (- (third row) (neg (+ (* +double_1/2 (nums-dot z z)) (* +double_2 (+ +rl_spread +rl_half_log_2pi)))))) (const (n2d 0.001)))) rg_rows))
		;the same acts, told to the CPU's, with some runs that end and some cut
		;short, learnt from the once, all of them a batch, a step of Adam
		(defq rg_earned (map (# (list (if (< (first %0) +double_0) +double_1 +double_-1) (cond ((= (% (!) 29) 0) +double_1) ((= (% (!) 31) 0) +double_2) (+double_0)))) rg_rows)
			rg_agent (rl-agent rg_twin (cat rg_params) '((:gauss 2)) 3) rg_last (rg-kept rg_told (* (+ rg_many rg_actors) rg_row)))
		(gpu-write (rl-gpu-buf rg_rl +rl_buf_earned) 0 (nums-convert (reduce (# (push %0 (first %1) (second %1))) rg_earned (doubles)) (floats)))
		(times rg_actors
			(defq actor (!) ended :t)
			(times rg_run
				(defq at (+ (* (!) rg_actors) actor) row (elem-get rg_rows at)) (bind '(earned how) (elem-get rg_earned at))
				(rl-keep rg_agent (slice rg_obs (* at 3) (* (inc at) 3)) (list (list (slice row 0 2)) (third row) (elem-get row 3)) earned)
				(setq ended (> how +double_0))
				(if ended (push (elem-get rg_agent +rl_told) (list (if (> how +double_1) (elem-get row 3) +double_0)))))
			(unless ended (push (elem-get rg_agent +rl_told) (list (third (nn-forward rg_twin rg_net (slice rg_obs (* (+ rg_many actor) 3) (* (+ rg_many actor 1) 3)) rg_work))))))
		(defq rg_was (cat rg_params) rg_samples (rl-advantages (elem-get rg_agent +rl_told)))
		(rl-gpu-learn rg_rl 1 +rl_rate 1)
		(defq rg_after (rg-kept rg_told (* rg_many rg_row)))
		(assert-true "each act gained as much as the CPU says" (every (lambda (sample)
			(defq i (!) at (+ (* (% i rg_run) rg_actors) (/ i rg_run)))
			(and (< (abs (- (elem-get sample 3) (elem-get rg_after (+ (* at rg_row) 4)))) rg_near) (< (abs (- (elem-get sample 4) (elem-get rg_after (+ (* at rg_row) 5)))) rg_near)))
			rg_samples))
		(bind '(rg_new rg_spread) (rl-gpu-read rg_rl))
		;the same gradient: it is Adam's first mean over one less its beta
		(defq rg_mid (/ (reduce (lambda (s (& & & a &ignore)) (+ s a)) rg_samples +double_0) (n2d rg_many))
			rg_dev (sqrt (+ (/ (reduce (lambda (s (& & & a &ignore)) (+ s (* (- a rg_mid) (- a rg_mid)))) rg_samples +double_0) (n2d rg_many)) +rl_least))
			rg_grads (nn-zeros rg_twin) rg_ds (doubles +double_0 +double_0))
		(each (lambda ((obs action logp gain back))
			(bind '(& e ds) (rl-sample-error rg_agent (nn-forward rg_twin rg_net obs rg_work) action logp (/ (- gain rg_mid) rg_dev) back))
			(nn-backward-error rg_twin rg_net rg_grads obs rg_work e)
			(nums-add rg_ds ds rg_ds)) rg_samples)
		(defq rg_slope (nums-scale (nn-flat rg_grads) (recip (n2d rg_many)))
			rg_gpu (nums-scale (reduce (lambda (out ((& ins outs &ignore) layer)) (cat out (rg-kept (elem-get layer +rl_layer_means) (+ (* ins outs) outs))))
				(map (const list) (nn-layers rg_model) (elem-get rg_rl +rlg_layers)) (doubles)) +double_10))
		(assert-list-eq "its gradient is the CPU's, and its spreads'" '(:t :t) (list
			(< (rg-far rg_slope rg_gpu) rg_near)
			(< (rg-far (nums-scale rg_ds (recip (n2d rg_many))) (nums-scale (rg-kept (elem-get (elem-get rg_rl +rlg_spreads) +rl_layer_means) 2) +double_10)) rg_near)))
		(assert-true "it moved, each number no further than its rate" (< +double_0 (rg-far (nums-convert rg_new (doubles)) rg_was) (const (* +rl_rate (n2d 1.1)))))
		(rl-gpu-free rg_rl)

		;they learn: an act earns more the nearer it is to half of what is seen
		(defq rg_rl (rl-gpu rg_model rg_params 256 8 1024) rg_row (rl-gpu-row rg_rl) rg_first :nil rg_best :nil)
		(times 60
			(defq turn (!) seen (nums-convert (rnd-normals (+ turn 50) (* 256 9 3)) (floats)))
			(gpu-write (rl-gpu-buf rg_rl +rl_buf_obs) 0 seen)
			(times 8 (rl-gpu-wait (rl-gpu-act rg_rl (!) (+ (* turn 10) (!)))))
			(defq did (gpu-read (rl-gpu-buf rg_rl +rl_buf_told) 0 (fill (cap (* 2048 rg_row) (floats)) (* 2048 rg_row) +float_0)) paid (cap 4096 (floats)))
			(times 2048
				(defq x (- (n2d (elem-get did (* (!) rg_row))) (* +double_1/2 (max +double_-1 (min +double_1 (n2d (elem-get seen (* (!) 3))))))) )
				(push paid (n2f (neg (* x x))) +float_1))
			(gpu-write (rl-gpu-buf rg_rl +rl_buf_earned) 0 paid)
			(setq rg_best (third (rl-gpu-learn rg_rl (+ turn 7) (const (n2d 0.003)))))
			(unless rg_first (setq rg_first rg_best)))
		(assert-true (cat "they learn what is wanted, off by at first " (str rg_first) " and then " (str rg_best)) (> rg_best (/ rg_first +double_4)))
		(rl-gpu-free rg_rl)))
