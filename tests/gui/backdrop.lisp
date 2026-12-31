(report-header "Backdrop: where the lines of a ruling fall")

(import "gui/lisp.inc")

;about an origin in it, from the top, one off the left, and off the right
(assert-list-eq "a grid about the middle, one from the top, an origin off the left, and off the right" '((18 50 82) (0 32 64 96) (22 54 86) (8 40 72))
	(map (# (cat (backdrop-lines %0 32 100))) '(50 0 -10 200)))
;parts of a pixel: a line is on the pixel nearest where it falls, and they do not drift
(assert-list-eq "a gap of 12.5, and an origin of half a pixel" '((0 13 25 38 50 63 75 88) (1 11 21)) (list (cat (backdrop-lines 0.0 12.5 100)) (backdrop-lines 0.5 10.0 30)))
;too fine to see
(assert-list-eq "a ruling less than 2 apart is none, nor is there any across nothing" '(0 0) (list (length (backdrop-lines 0 1.5 100)) (length (backdrop-lines 5 10 0))))
;a backdrop is made, and takes what it is given
(defq bd (Backdrop))
(def bd :style :grid :origin_x 12.5 :origin_y 3 :rules (list (list 40.0 0xff000000) (list 20.0 0x80000000)) :turned :t)
(assert-eq "its rulings are kept" 2 (length (get :rules bd)))
