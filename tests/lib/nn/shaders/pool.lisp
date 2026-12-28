(report-header "Neural networks: the kernel of average pooling, on the CPU")
(import "./nn_kit.inc")

;two samples of a plane of 5 by 5, 0 to 24 row by row, and as much and 100:
;the averages of the whole 2 by 2 blocks by hand, the edge left over in none
(defq po_x (map! (# (n2f (+ (% (!) 25) (* (/ (!) 25) 100)))) '() 0 50)
	po_vals '((planes 1) (rows 5) (cols 5) (oh 2) (ow 2)))
(assert-list-eq "the average of each block" (nk-floats '(3 5 13 15 103 105 113 115))
	(last (nk-run "lib/nn/shaders/pool.shader" (cat po_vals '((q 2))) 8 (list (nk-floats po_x) (nk-room 8)))))
(assert-list-eq "a block the plane, its middle" (nk-floats '(12 112))
	(last (nk-run "lib/nn/shaders/pool.shader" '((planes 1) (rows 5) (cols 5) (oh 1) (ow 1) (q 5)) 2 (list (nk-floats po_x) (nk-room 2)))))
(assert-list-eq "a block of one, as it was" (nk-floats po_x)
	(last (nk-run "lib/nn/shaders/pool.shader" '((planes 2) (rows 5) (cols 5) (oh 5) (ow 5) (q 1)) 50 (list (nk-floats po_x) (nk-room 50)))))
