(report-header "Placed instances: their numbers are where the records that are placed have them, and one is turned as is worked by hand")
;what makes the VP of (quat-place), it loads with no assembler
(import "lib/math/place.inc")
(import "lib/math/quaternion.inc")
(import "lib/wreck/consts.inc")
(import "lib/consts/numbers.inc")

(assert-list-eq "a wreck's instance has its place, its own and its turn where a placed one has"
	(list +placed_x +placed_y +placed_z +placed_own +placed_qx +placed_qy +placed_qz +placed_qw)
	(list +inst_x +inst_y +inst_z +inst_id +inst_qx +inst_qy +inst_qz +inst_qw))

;half a turn about y, w x y z 0 0 1 0: x and z the other way, then moved.
;Of no turn of its own, x y z w 0 0 0 1, an instance then has that turn
(defq pl_inst (map (const n2f) '(1 2 3 9 0 0 0 1)) pl_out (apply (const floats) pl_inst))
(quat-place pl_out +placed_size (doubles +double_10 +double_0 +double_0) (doubles +double_0 +double_0 +double_1 +double_0))
(assert-true "placed, its own left, and turned" (eql pl_out (apply (const floats) (map (const n2f) '(9 2 -3 9 0 1 0 0)))))
