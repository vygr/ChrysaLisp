;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; how much more each act earned than its value expected, GAE, Schulman and
; others 2016, and what was earned from it on, ../rl_gpu.inc. An index for
; each actor, its run gone back over from the end. A run that ended for good
; earns no more; one cut short would have earned on as its value says
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/rl_rows.inc")

;of each act what it earned and how the run went on, an +rl_earned
(defbuffer earned :float :read)
(defbuffer told :float :write)
;for the CPU to sum, an +rl_sums
(defbuffer sums :float :write)
(definput :int acts 1)
(definput :int run 1)
(definput :int actors 1)
(definput :float keep 0.99)
(definput :float lambda 0.95)

(defun main :void (:int i)
	(defq wide (+ acts +rl_more_size) next (elem-get told (+ (* (+ (* run actors) i) wide) acts +rl_more_worth)) gain 0.0)
	(for (k 0 +rl_run_most)
		(when (>= k run) (break))
		(defq at (+ (* (- run k 1) actors) i) row (* at wide) got (* at +rl_earned_size) worth (elem-get told (+ row acts +rl_more_worth)) how (int (elem-get earned (+ got +rl_earned_end))) paid (elem-get earned (+ got +rl_earned_paid)))
		(when (/= how +rl_end_on) (setq next (if (= how +rl_end_short) worth 0.0) gain 0.0))
		(setq gain (+ (- (+ paid (* keep next)) worth) (* keep lambda gain)) next worth)
		(elem-set told (+ row acts +rl_more_gain) gain)
		(elem-set told (+ row acts +rl_more_earned) (+ gain worth))
		(elem-set sums (+ (* run actors +rl_sums_gain) at) gain)
		(elem-set sums (+ (* run actors +rl_sums_worth) at) worth)
		(elem-set sums (+ (* run actors +rl_sums_paid) at) paid)))
