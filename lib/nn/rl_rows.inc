;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the rows of the buffers of ./rl_gpu.inc, where each thing is in them,
; imported by its shaders, by it, and by an app's own kernels that act in
; its world and say what was earned there
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the most numbers an act may be, and steps a run
(defq +rl_acts_most 64 +rl_run_most 4096)

;:told, a row an actor: its act, as many numbers as that is, and then the log of
;the chance of it, its value, how much more it earned than that, and what was
;earned from it on
(enums +rl_more 0
	(enum logp worth gain earned))
;:earned, a row an actor: what an act earned, and how the run went on, an +rl_end
(enums +rl_earned 0
	(enum paid end))
;it goes on, it ended there for good, or it was cut short, and what is seen next
;is a new start
(enums +rl_end 0
	(enum on good short))
;:sums, one of each for every act of a run, all of the one and then all of the
;next: its gain, its value and what it earned
(enums +rl_sums 0
	(enum gain worth paid))
