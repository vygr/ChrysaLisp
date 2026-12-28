(report-header "Wrecks' trees: the box round some sections, an instance's turn, and two numbers in one")
(import "lib/wreck/format.inc")
(import "lib/math/quaternion.inc")

(defun wf-of (&rest xs) (apply (const doubles) (map (const n2d) xs)))
(defun wf-ints (box) (map (# (map (const n2i) %0)) box))
;three boxes, lo then hi
(defq wf_boxes (wf-of 0 0 0 1 1 1  -2 5 3 2 6 4  7 -1 0 8 9 1))
(assert-eq "round none there is none" :nil (wreck-box wf_boxes '()))
(assert-list-eq "round one, that" '((-2 5 3) (2 6 4)) (wf-ints (wreck-box wf_boxes '(1))))
(assert-list-eq "round two, the least and the most of each way" '((-2 -1 0) (8 9 4)) (wf-ints (wreck-box wf_boxes '(2 1))))
(assert-list-eq "and as they were, not one of them made the bigger" '(0 0 0 1 1 1 -2 5 3 2 6 4 7 -1 0 8 9 1) (map (const n2i) wf_boxes))

;an instance has its turn x y z w, what turns by it wants w first: half a
;turn about y
(defq wf_inst (fill (doubles) +inst_size +double_0))
(elem-set wf_inst +inst_qy +double_1)
(assert-list-eq "a half turn about y takes x and z the other way" '(-1 2 -3)
	(map (const n2i) (quat-vec3-rot (wreck-inst-turn wf_inst) (wf-of 1 2 3))))

;a leaf's place, its key's step over where it is in the buffer, and its
;name under its key
(assert-true "a million instances of a thousand shapes are each their own, and no place is under 0"
	(< 1000000 +parts_at (* 1001 +parts_at) +max_long))
(assert-list-eq "a node goes on where all of them end" '(:t :t) (list (= +built_leaf_link +built_size) (= +built_sec_bys +built_size)))
(assert-list-eq "a box is its two corners" (list +lohi_size (/ +lohi_size 2)) (list (* 2 3) +lohi_hi_first))
