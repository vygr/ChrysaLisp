(report-header "Wrecks' numbers: an instance is as its maker has it, and a rung is of the groups it is said to be")
(import "lib/wreck/consts.inc")
(import "lib/wreck/tree.inc")
(import "lib/consts/numbers.inc")

;an instance made with each of its numbers its own, w x y z of its turn
;the 5 to 8 of them
(defun wc-of (&rest xs) (apply (const doubles) (map (const n2d) xs)))
(defq wc_inst (wreck-inst (wc-of 1 2 3) (wc-of 5 6 7 8) (wc-of 9 10 11) (const (n2d 12)) +double_4 (wc-of 13 14 15)
	(const (n2d 17)) (const (n2d 18)) (const (n2d 19)) (const (n2d 20))))
(assert-eq "as many numbers as there are names" +inst_size (length wc_inst))
(assert-list-eq "each by its name" '(1 2 3 4 6 7 8 5 9 10 11 12 13 14 15 0 17 18 19 20)
	(map (# (n2i (elem-get wc_inst %0))) (list +inst_x +inst_y +inst_z +inst_id +inst_qx +inst_qy +inst_qz +inst_qw +inst_sx +inst_sy +inst_sz
		+inst_kind +inst_ux +inst_uy +inst_uz +inst_hide +inst_u0 +inst_v0 +inst_ci +inst_cj)))

(defq wc_rungs (list +rung_leaf +rung_wall +rung_floor +rung_mass +rung_storey +rung_patch +rung_size))
(assert-list-eq "the small are a leaf and the two sections" '(:t :t :t :nil :nil :nil :nil) (map (# (if (within %0 +rung_small) :t)) wc_rungs))
(assert-list-eq "a section is not a leaf" '(:nil :t :t :nil :nil :nil :nil) (map (# (if (within %0 +rung_section) :t)) wc_rungs))
(assert-list-eq "the wholes, and of them what a mass opens into" '((:nil :nil :nil :t :t :t :nil) (:nil :nil :nil :nil :t :t :nil))
	(list (map (# (if (within %0 +rung_whole) :t)) wc_rungs) (map (# (if (within %0 +rung_opened) :t)) wc_rungs)))
(assert-list-eq "all built but an app's own" '(:t :t :t :t :t :t :nil) (map (# (if (within %0 +rung_built) :t)) wc_rungs))
