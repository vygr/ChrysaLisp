(report-header "Neural networks: the kernel of a pool's error taken back, on the CPU")
(import "./nn_kit.inc")
(import "lib/nn/consts.inc")

;a plane of 5 by 5 in blocks of 2 by 2: each input has a quarter of its
;block's error, and the edge left over none
(defq pb_dz (nk-floats '(4 8 -4 0)) pb_vals '((planes 1) (rows 5) (cols 5) (q 2) (oh 2) (ow 2))
	pb_whole '(1 1 2 2 0 1 1 2 2 0 -1 -1 0 0 0 -1 -1 0 0 0 0 0 0 0 0))
(defun pb-all (num) (map (lambda (&ignore) num) pb_whole))
(defun pb-run (a &rest vals)
	(last (nk-run "lib/nn/shaders/pool_back.shader" (cat pb_vals vals) 25 (list pb_dz (nk-floats a) (nk-room 25)))))
(assert-list-eq "a share of its block's error, the edge none" (nk-floats pb_whole)
	(pb-run (pb-all 5) (list 'act +nn_act_none)))
(assert-list-eq "a ReLU before it, none where that gave 0" (nk-floats (cat '(0) (rest pb_whole)))
	(pb-run (cat '(0) (rest (pb-all 1))) (list 'act +nn_act_relu)))
(defq pb_want (map (# (/ (n2d %0) +double_4)) pb_whole))
(assert-list-eq "a sigmoid" (nk-floats pb_want) (pb-run (pb-all 0.5) (list 'act +nn_act_sigmoid)))
(defq pb_want (map (# (* (n2d %0) (const (n2d 0.75)))) pb_whole))
(assert-list-eq "a tanh, and if none is said" (nk-floats pb_want) (pb-run (pb-all -0.5)))

;it is the pool turned: what the pool gives of x by an error is x by what
;this gives of the error
(defq pb_x (nk-seeded 3 25) pb_ones (nk-floats (pb-all 1))
	pb_pooled (last (nk-run "lib/nn/shaders/pool.shader" pb_vals 4 (list pb_x (nk-room 4)))))
(assert-list-eq "the pool turned" (nk-dot pb_pooled pb_dz) (nk-dot pb_x (pb-run pb_ones (list 'act +nn_act_none))))
