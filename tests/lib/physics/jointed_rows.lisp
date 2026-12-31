(report-header "Jointed rows: each row as long as what is said to be in it")
(import "lib/physics/jointed_rows.inc")

;a place or a way three numbers, a turn four, worked by hand
(assert-list-eq "a part as it is, and as it is made" (list (+ 3 3 4 3 3 4 1) (+ 1 3 1 2 1)) (list +state_row_size +part_row_size))
(assert-list-eq "a joint, two parts, six ways and three more" (+ 2 (* 6 3) 3) +joint_row_size)
(assert-list-eq "a shape, a solid and a box looked at" (list (+ 1 3 4 3 2) (+ 3 3 4 3 3) (+ 3 4 3)) (list +shape_row_size +solid_row_size +box_row_size))
(assert-list-eq "a turn is four wherever it is" '(4 4 4 4 4) (list (- +state_row_vel +state_row_turn) (- +state_row_press +state_row_was)
	(- +shape_row_half +shape_row_turn) (- +solid_row_low +solid_row_turn) (- +box_row_half +box_row_turn)))
(assert-list-eq "a meet, and the room to work in, two boxes and twelve" (list (+ 3 (* 3 3) 3) (+ 20 4 8)) (list +meet_row_size +work_row_size))
;two banks of 96 meets of 15, the room, a motor for each of 48 joints; and
;its bank, two counts, a word, two banks of keys, the solids and how many
(assert-list-eq "what a thing meets, and what is near it" (list (+ (* 2 96 15) 32 48) (+ 1 2 1 (* 2 96) 65)) (list
	+meets_row_size
	+near_row_size))
;the shaders take the first of a row at its start with no name
(assert-list-eq "the first of each is at its start" '(0 0 0 0 0 0 0 0 0 0) (list +state_row_at +made_row_parts +part_row_light +joint_row_a
	+shape_row_part +pair_row_a +ground_row_first +near_row_bank +about_row_many +beside_row_many))
;which solid is kept as a single, whole only up to 2 to the 24
(assert-true "a solid's number is whole as a single, and as many near a part are near the thing"
	(and (<= +jointed_solids_most +crowd_solids_most (<< 1 24)) (<= +jointed_beside_most +jointed_about_most)))
