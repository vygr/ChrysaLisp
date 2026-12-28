(report-header "Neural networks: the kernel that picks a batch out of the bytes of a data set, on the CPU")
(import "./nn_kit.inc")

;four samples of three bytes from byte 5, no multiple of an int, and their
;labels after them, 17 to 20
(defq ga_data (cat "12345" (char 0) (char 51) (char 255) (char 102) (char 153) (char 204) (char 255) (char 0) (char 51)
		(char 128) (char 127) (char 1) (char 9) (char 0) (char 255) (char 3) (char 0 3))
	ga_vals '((ins 3) (inputs 5) (labels 17)))
(bind '(& & ga_x ga_y) (nk-run "lib/nn/shaders/gather.shader" ga_vals 9
	(list ga_data (nk-ints '(2 0 2)) (nk-room 9) (nk-ints '(-1 -1 -1)))))
(defq ga_want (nk-floats '(1 0 0.2 0 0.2 1 1 0 0.2)))
(assert-list-eq "each byte 0 to 1, by the index of its sample" ga_want (nk-near ga_want ga_x))
(assert-list-eq "and the label of each" '(255 9 255) (nk-list ga_y))
(bind '(& & ga_x ga_y) (nk-run "lib/nn/shaders/gather.shader" ga_vals 3
	(list ga_data (nk-ints '(3)) (nk-room 3) (nk-ints '(-1)))))
(defq ga_want (nk-floats (map (# (/ (n2d %0) (const (n2d 255)))) '(128 127 1))))
(assert-list-eq "the last of the set" ga_want (nk-near ga_want ga_x))
(assert-list-eq "and its label" '(3) (nk-list ga_y))
