(report-header "Reinforcement learning: the kernel that picks a batch of rows, on the CPU")
(import "./nn_kit.inc")

;five rows of two, from the third place by 3: 6 9 12 15 18 of 5 are 1 4 2 0
;3, each row the once
(defq rp_rows (nk-floats '(0 1 10 11 20 21 30 31 40 41)))
(assert-list-eq "each row once, by the number" (nk-floats '(10 11 40 41 20 21 0 1 30 31))
	(last (nk-run "lib/nn/shaders/rl_pick.shader" '((wide 2) (from 2) (many 5) (by 3)) 10 (list rp_rows (nk-room 10)))))
(assert-list-eq "a batch of fewer, the first of them" (nk-floats '(10 11 40 41))
	(last (nk-run "lib/nn/shaders/rl_pick.shader" '((wide 2) (from 2) (many 5) (by 3)) 4 (list rp_rows (nk-room 4)))))
;the most acts of a run there are, and the biggest number of ../rl_gpu.inc,
;from the last place: past what an int holds it would be under 0
(defq rp_most 131072 rp_by 14401 rp_big (cap rp_most (floats)))
(times rp_most (push rp_big (n2f (!))))
(assert-list-eq "the last place of the most there are" (floats (n2f (% (* (dec rp_most) rp_by) rp_most)))
	(last (nk-run "lib/nn/shaders/rl_pick.shader" (list '(wide 1) (list 'from (dec rp_most)) (list 'many rp_most) (list 'by rp_by)) 1
		(list rp_big (nk-room 1)))))
