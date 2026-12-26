;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the error of an act of a batch at each output of the network, PPO, as
; (rl-sample-error) of ../rl.inc has it, and at the log of each spread. An
; index for each act of the batch
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/rl_rows.inc")

(defbuffer out :float :read)
(defbuffer told :float :read)
(defbuffer spreads :float :read)
(defbuffer dz :float :write)
(defbuffer ds :float :write)
;the loss of each, then of each how much less likely it has got, the log
(defbuffer says :float :write)
(definput :int acts 1)
(definput :int batch 1)
(definput :float clip 0.2)
(definput :float value_part 0.5)
(definput :float entropy_part 0.01)
;the mean of the gains, and one over how far they are spread
(definput :float gain_mean 0.0)
(definput :float gain_scale 1.0)
(defconst half_log_2pi "0.918938533")

(defun main :void (:int i)
	(defq row (* i (+ acts +rl_more_size)) from (* i (+ acts 1)) logp 0.0 entropy 0.0
		gain (* (- (elem-get told (+ row acts +rl_more_gain)) gain_mean) gain_scale))
	(for (k 0 +rl_acts_most)
		(when (>= k acts) (break))
		(defq log_sd (elem-get spreads k) z (* (- (elem-get told (+ row k)) (tanh (elem-get out (+ from k)))) (exp (- log_sd))))
		(setq logp (- logp (* 0.5 z z) log_sd half_log_2pi) entropy (+ entropy log_sd half_log_2pi 0.5)))
	(defq ratio (exp (clamp (- logp (elem-get told (+ row acts +rl_more_logp))) -20.0 20.0)) free (* ratio gain) held (* (clamp ratio (- 1.0 clip) (+ 1.0 clip)) gain)
		;none where it has gone as far as it may
		push (if (< held free) 0.0 (- free)) off (- (elem-get out (+ from acts)) (elem-get told (+ row acts +rl_more_earned))))
	(for (k 0 +rl_acts_most)
		(when (>= k acts) (break))
		(defq mean (tanh (elem-get out (+ from k))) one_sd (exp (- (elem-get spreads k))) z (* (- (elem-get told (+ row k)) mean) one_sd))
		(elem-set dz (+ from k) (* push z one_sd (- 1.0 (* mean mean))))
		(elem-set ds (+ (* i acts) k) (- (* push (- (* z z) 1.0)) entropy_part)))
	(elem-set dz (+ from acts) (* value_part off))
	(elem-set says i (+ (- (min free held)) (* value_part 0.5 off off) (- (* entropy_part entropy))))
	(elem-set says (+ batch i) (- (elem-get told (+ row acts +rl_more_logp)) logp)))
