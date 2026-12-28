(report-header "Reinforcement learning: the rows of the buffers, the same to Lisp and to a kernel")
(import "lib/nn/rl_rows.inc")
(import "lib/gpu/vp.inc")

;a kernel that writes what it takes each name for, as it imports the file
(defq rr_file "tests/scratch/rl_rows_test.shader" rr_names '(+rl_acts_most +rl_run_most
	+rl_more_logp +rl_more_worth +rl_more_gain +rl_more_earned +rl_more_size
	+rl_earned_paid +rl_earned_end +rl_earned_size +rl_end_on +rl_end_good +rl_end_short +rl_end_size
	+rl_sums_gain +rl_sums_worth +rl_sums_paid +rl_sums_size))
(save (cat {(import "lib/nn/rl_rows.inc")} "\n(defbuffer out :int :write)\n(defun main :void (:int i)\n"
	(apply (const cat) (map (# (cat "	(elem-set out " (str (!)) " " (str %0) ")\n")) rr_names)) ")\n") rr_file)
(defq rr_program (shader-load rr_file) rr_native (shader-vp-kernel rr_program) rr_out (str-alloc (* (length rr_names) +int_size)))
(shader-vp-run rr_program rr_native (shader-vp-frame rr_program rr_native) 0 1 (list rr_out))
(pii-remove rr_file)
(assert-list-eq "a name is the one number in a kernel and in Lisp" (map (const eval) rr_names)
	(map! (# (get-int rr_out (* (!) +int_size))) '() 0 (length rr_names)))
