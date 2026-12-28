(report-header "The layout of an error: what it lets go of when it goes, side by side")
(import "class/error/struct.inc")

;its deinit lets go of each from the description on, a pointer at a time,
;and the numbers after must not be among them
(assert-list-eq "five pointers, in a row, and then the numbers" (map (# (+ +error_description (* %0 +ptr_size))) '(0 1 2 3 4 5))
	(list +error_description +error_object +error_script +error_file +error_frame +error_msg))
(assert-true "after what every object has" (>= +error_description +obj_size))
