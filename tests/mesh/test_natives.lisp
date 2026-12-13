(report-header "Mesh Natives: land-fit, land-spread-grid, reduce-ears, reduce-fits")

(import "lib/mesh/land.inc")
(import "lib/mesh/reduce.inc")

(defun tn-d (&rest xs) (apply (const doubles) (map (const n2d) xs)))
(defq +tn_lo +land_no_lo +tn_hi +land_no_hi +tn_11 (n2d 11) +tn_tiny (const (n2d 0.0001)) +tn_tol +double_1/2
	+tn_corner (+ (sqrt +double_2) +double_10) +tn_mid (+ (* (sqrt +double_2) +double_-1) +double_5))

;each height fitted to its bounds: held up to its floor, down to its
;ceiling, that crease eased over a shoulder of soft at most and share of
;how far apart they are, into^2 over 4 shoulders lower, none by a hard
;bound or a floor; then between the hard bounds. Each answer by hand
(defq tn_hs (tn-d 5.0 10.0 9.0 8.0 7.0 3.0 9.0 8.0 8.25)
	tn_los (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +double_6 +tn_lo +tn_lo +double_7)
	tn_his (doubles +tn_hi +double_8 +double_8 +double_8 +double_8 +tn_hi +double_8 +double_8 +double_8)
	tn_hlo (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo)
	tn_hhi (doubles +tn_hi +tn_hi +tn_hi +tn_hi +tn_hi +tn_hi (const (n2d 7.25)) +tn_hi +tn_hi)
	tn_floors (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +double_1 +tn_lo))
(land-fit tn_hs tn_los tn_his tn_hlo tn_hhi tn_floors +double_2 +double_1/2)
(assert-true "free, under a ceiling, eased by 1/8, by 1/2, below and eased, on a floor, a hard ceiling, a floor of floors, a narrow shoulder"
	(eql tn_hs (tn-d 5.0 8.0 7.875 7.5 6.875 6.0 7.25 8.0 7.96875)))
(assert-true "the soft floors as they were" (eql tn_los (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +double_6 +tn_lo +tn_lo +double_7)))
(assert-true "the soft ceilings within the hard"
	(eql tn_his (doubles +tn_hi +double_8 +double_8 +double_8 +double_8 +tn_hi (const (n2d 7.25)) +double_8 +double_8)))
(assert-error "bounds not as many as the heights" (land-fit tn_hs (tn-d 1.0) tn_his tn_hlo tn_hhi tn_floors +double_2 +double_1/2)
	{(land-fit hs los his hlo hhi floors soft share) wrong_types})

;a grid spread from its seeds: each place the lowest of every seed's
;value and so much a cell the true way from it, or with up the highest
(defq tn_vals (doubles +tn_hi +tn_hi +tn_hi +tn_hi +double_10 +tn_hi +tn_hi +tn_hi +tn_hi))
(land-spread tn_vals 3 +double_1 +double_1 :nil)
(assert-true "one seed, a cone up from it, the corners the root of two away"
	(eql tn_vals (doubles +tn_corner +tn_11 +tn_corner +tn_11 +double_10 +tn_11
		+tn_corner +tn_11 +tn_corner)))
(defq tn_vals (doubles +double_4 +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +double_5))
(land-spread tn_vals 3 +double_2 +double_1/2 :t)
(assert-true "two seeds, up, the highest of each less the way from it"
	(eql tn_vals (doubles +double_4 +double_3 +double_3 +double_3 +tn_mid +double_4 +double_3 +double_4 +double_5)))
(defq tn_grid_sig {(land-spread-grid vals base from w rise up) wrong_types} tn_four (tn-d 1.0 1.0 1.0 1.0))
(assert-error "a seed past the grid" (land-spread-grid (cat tn_four) tn_four (nums 0 4 -1 -1) 2 +double_1 :nil) tn_grid_sig)
(assert-error "a grid not w by w" (land-spread-grid (cat tn_four) tn_four (nums 0 -1 -1) 2 +double_1 :nil) tn_grid_sig)
(assert-error "a width of 0" (land-spread-grid (cat tn_four) tn_four (nums 0 -1 -1 -1) 0 +double_1 :nil) tn_grid_sig)

;a ring cut by its ears: a square, the first ear from its start, then the
;three left; one going round the other way will not cut
(defq tn_us (tn-d 0.0 1.0 1.0 0.0 0.5) tn_ws (tn-d 0.0 0.0 1.0 1.0 0.5) tn_out (fill (nums) 13 0)
	tn_ears_sig {(reduce-ears ring us ws s0 tiny out) wrong_types})
(reduce-ears (nums 0 1 2 3) tn_us tn_ws +double_1 +tn_tiny tn_out)
(assert-true "a square, two triangles" (eql tn_out (nums 2 3 0 1 1 2 3 0 0 0 0 0 0)))
(reduce-ears (nums 3 2 1 0) tn_us tn_ws +double_1 +tn_tiny tn_out)
(assert-eq "the other way round, not cut" -1 (first tn_out))
(assert-error "a vertex there is not" (reduce-ears (nums 0 1 2 5) tn_us tn_ws +double_1 +tn_tiny tn_out) tn_ears_sig)
(assert-error "nor one under 0" (reduce-ears (nums 0 1 2 -1) tn_us tn_ws +double_1 +tn_tiny tn_out) tn_ears_sig)
(assert-error "ws not as long as us" (reduce-ears (nums 0 1 2 3) tn_us (tn-d 0.0 0.0) +double_1 +tn_tiny tn_out) tn_ears_sig)
(assert-error "out too short for the ring" (reduce-ears (nums 0 1 2 3) tn_us tn_ws +double_1 +tn_tiny (nums 0 0 0)) tn_ears_sig)

;the triangle holding each place, if its held values are within tol of
;what the triangle has there: the square's middle, on its two triangles
(defq tn_made (nums 3 0 1 1 2 3) tn_fits_sig {(reduce-fits us ws hs places made tiny tol out) wrong_types})
(defun tn-fits (us ws hs &optional places made out)
	(reduce-fits us ws hs (ifn places (nums 4)) (ifn made tn_made) +tn_tiny +tn_tol (setd out (nums 0 9)))
	out)
(assert-true "held by the first, within tol" (eql (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 0.0 0.0 0.25))) (nums 1 0)))
(assert-eq "not within tol" 0 (first (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 0.0 0.0 1.0)))))
(assert-eq "the first holding it decides, a corner not its own no help" 0
	(first (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 2.0 0.0 1.0)))))
(assert-true "a place in the second, held by its corner"
	(eql (tn-fits (tn-d 0.0 1.0 1.0 0.0 0.75) (tn-d 0.0 0.0 1.0 1.0 0.75) (list (tn-d 0.0 0.0 2.0 0.0 1.0))) (nums 1 1)))
(assert-true "nothing held, the triangle alone" (eql (tn-fits tn_us tn_ws (list)) (nums 1 0)))
(assert-error "a held of other length" (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0))) tn_fits_sig)
(assert-error "a held that is a nums" (tn-fits tn_us tn_ws (list (nums 0 0 0 0 0))) tn_fits_sig)
(assert-error "a place there is not" (tn-fits tn_us tn_ws (list) (nums 5)) tn_fits_sig)
(assert-error "a triangle of a vertex there is not" (tn-fits tn_us tn_ws (list) :nil (nums 3 0 7)) tn_fits_sig)
(assert-error "made not whole triangles" (tn-fits tn_us tn_ws (list) :nil (nums 3 0)) tn_fits_sig)
(assert-error "out not one more than the places" (tn-fits tn_us tn_ws (list) :nil :nil (nums 0)) tn_fits_sig)
(assert-error "ws not as long as us" (tn-fits tn_us (tn-d 0.0) (list)) tn_fits_sig)
