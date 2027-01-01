(report-header "Mesh Natives: land-fit, land-spread-grid, reduce-ears, reduce-fits")

(import "lib/mesh/land.inc")
(import "lib/mesh/reduce.inc")

(defun tn-d (&rest xs) (apply (const doubles) (map (const n2d) xs)))
(defq +tn_lo +land_no_lo +tn_hi +land_no_hi +tn_11 11d +tn_tiny 0.0001d +tn_tol 0.5d
	+tn_corner (+ (sqrt 2d) 10d) +tn_mid (+ (* (sqrt 2d) -1d) 5d))

;each height fitted to its bounds: held up to its floor, down to its
;ceiling, that crease eased over a shoulder of soft at most and share of
;how far apart they are, into^2 over 4 shoulders lower, none by a hard
;bound or a floor; then between the hard bounds. Each answer by hand
(defq tn_hs (tn-d 5.0 10.0 9.0 8.0 7.0 3.0 9.0 8.0 8.25)
	tn_los (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo 6d +tn_lo +tn_lo 7d)
	tn_his (doubles +tn_hi 8d 8d 8d 8d +tn_hi 8d 8d 8d)
	tn_hlo (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo)
	tn_hhi (doubles +tn_hi +tn_hi +tn_hi +tn_hi +tn_hi +tn_hi 7.25d +tn_hi +tn_hi)
	tn_floors (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo 1d +tn_lo))
(land-fit tn_hs tn_los tn_his tn_hlo tn_hhi tn_floors 2d 0.5d)
(assert-list-eq "free, under a ceiling, eased by 1/8, by 1/2, below and eased, on a floor, a hard ceiling, a floor of floors, a narrow shoulder, the soft floors as they were, the soft ceilings within the hard" '(:t :t :t) (list
	(eql tn_hs (tn-d 5.0 8.0 7.875 7.5 6.875 6.0 7.25 8.0 7.96875))
	(eql tn_los (doubles +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo 6d +tn_lo +tn_lo 7d))
	(eql tn_his (doubles +tn_hi 8d 8d 8d 8d +tn_hi 7.25d 8d 8d))))
(assert-error "bounds not as many as the heights" (land-fit tn_hs (tn-d 1.0) tn_his tn_hlo tn_hhi tn_floors 2d 0.5d)
	{(land-fit hs los his hlo hhi floors soft share) wrong_types})

;a grid spread from its seeds: each place the lowest of every seed's
;value and so much a cell the true way from it, or with up the highest
(defq tn_vals (doubles +tn_hi +tn_hi +tn_hi +tn_hi 10d +tn_hi +tn_hi +tn_hi +tn_hi))
(land-spread tn_vals 3 1d 1d :nil)
(assert-true "one seed, a cone up from it, the corners the root of two away"
	(eql tn_vals (doubles +tn_corner +tn_11 +tn_corner +tn_11 10d +tn_11
		+tn_corner +tn_11 +tn_corner)))
(defq tn_vals (doubles 4d +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo +tn_lo 5d))
(land-spread tn_vals 3 2d 0.5d :t)
(assert-true "two seeds, up, the highest of each less the way from it"
	(eql tn_vals (doubles 4d 3d 3d 3d +tn_mid 4d 3d 4d 5d)))
(defq tn_grid_sig {(land-spread-grid vals base from w rise up) wrong_types} tn_four (tn-d 1.0 1.0 1.0 1.0))
(assert-error "a grid not w by w" (land-spread-grid (cat tn_four) tn_four (nums 0 -1 -1) 2 1d :nil) tn_grid_sig)
(assert-error "a width of 0" (land-spread-grid (cat tn_four) tn_four (nums 0 -1 -1 -1) 0 1d :nil) tn_grid_sig)

;a ring cut by its ears: a square, the first ear from its start, then the
;three left; one going round the other way will not cut
(defq tn_us (tn-d 0.0 1.0 1.0 0.0 0.5) tn_ws (tn-d 0.0 0.0 1.0 1.0 0.5) tn_out (fill (nums) 13 0)
	tn_ears_sig {(reduce-ears ring us ws s0 tiny out) wrong_types})
(reduce-ears (nums 0 1 2 3) tn_us tn_ws 1d +tn_tiny tn_out)
(assert-true "a square, two triangles" (eql tn_out (nums 2 3 0 1 1 2 3 0 0 0 0 0 0)))
(reduce-ears (nums 3 2 1 0) tn_us tn_ws 1d +tn_tiny tn_out)
(assert-eq "the other way round, not cut" -1 (first tn_out))
(assert-error "a vertex there is not" (reduce-ears (nums 0 1 2 5) tn_us tn_ws 1d +tn_tiny tn_out) tn_ears_sig)
(assert-error "nor one under 0" (reduce-ears (nums 0 1 2 -1) tn_us tn_ws 1d +tn_tiny tn_out) tn_ears_sig)
(assert-error "ws not as long as us" (reduce-ears (nums 0 1 2 3) tn_us (tn-d 0.0 0.0) 1d +tn_tiny tn_out) tn_ears_sig)
(assert-error "out too short for the ring" (reduce-ears (nums 0 1 2 3) tn_us tn_ws 1d +tn_tiny (nums 0 0 0)) tn_ears_sig)

;the triangle holding each place, if its held values are within tol of
;what the triangle has there: the square's middle, on its two triangles
(defq tn_made (nums 3 0 1 1 2 3) tn_fits_sig {(reduce-fits us ws hs places made tiny tol out) wrong_types})
(defun tn-fits (us ws hs &optional places made out)
	(reduce-fits us ws hs (ifn places (nums 4)) (ifn made tn_made) +tn_tiny +tn_tol (setd out (nums 0 9)))
	out)
(assert-list-eq "held by the first, within tol, not within tol, the first holding it decides, a corner not its own no help, a place in the second, held by its corner, nothing held, the triangle alone" '(:t 0 0 :t :t) (list
	(eql (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 0.0 0.0 0.25))) (nums 1 0))
	(first (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 0.0 0.0 1.0))))
	(first (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0 2.0 0.0 1.0))))
	(eql (tn-fits (tn-d 0.0 1.0 1.0 0.0 0.75) (tn-d 0.0 0.0 1.0 1.0 0.75) (list (tn-d 0.0 0.0 2.0 0.0 1.0))) (nums 1 1))
	(eql (tn-fits tn_us tn_ws (list)) (nums 1 0))))
(assert-error "a held of other length" (tn-fits tn_us tn_ws (list (tn-d 0.0 0.0))) tn_fits_sig)
(assert-error "a held that is a nums" (tn-fits tn_us tn_ws (list (nums 0 0 0 0 0))) tn_fits_sig)
(assert-error "a place there is not" (tn-fits tn_us tn_ws (list) (nums 5)) tn_fits_sig)
(assert-error "a triangle of a vertex there is not" (tn-fits tn_us tn_ws (list) :nil (nums 3 0 7)) tn_fits_sig)
(assert-error "made not whole triangles" (tn-fits tn_us tn_ws (list) :nil (nums 3 0)) tn_fits_sig)
(assert-error "out not one more than the places" (tn-fits tn_us tn_ws (list) :nil :nil (nums 0)) tn_fits_sig)
(assert-error "ws not as long as us" (tn-fits tn_us (tn-d 0.0) (list)) tn_fits_sig)
