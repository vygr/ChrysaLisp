(report-header "Fleet: a section of a ship as boxes to be knocked, one, or a few where one is a poor fit")

(import "apps/demos/fleet/vessel.inc")
(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/capital.inc")

(defq tve_corvette (map (const section-parts) (corvette-sections 0)) tve_sections (corvette-sections 0) tve_capital (map (const section-parts) (capital-sections 3))
	+tve_near (n2d 0.01)
	tve_size (lambda ((lo hi)) (nums-sub hi lo))
	;how wide each is, z
	tve_wide (lambda (parts) (map (# (third (tve_size %0))) parts)))
(assert-eq "a plain section, one box" 1 (length (second tve_capital)))
(assert-true "a bow, a few" (< 2 (length (first tve_corvette)) 9))
(assert-true "each no narrower than the one before it, from its nose" (every (# (<= %0 (+ %1 +tve_near))) (most (tve_wide (first tve_corvette))) (rest (tve_wide (first tve_corvette)))))
(assert-true "one after another, no gap" (every (# (< (abs (- (first (second %0)) (first (first %1)))) +tve_near)) (most (first tve_corvette)) (rest (first tve_corvette))))
(assert-true "no section is of more than eight" (every (# (<= (length %0) 8)) (cat tve_corvette tve_capital)))
;the spine, with a drum round it, is far wider there than its hull
(assert-true "what stands on a section is in its boxes" (> (reduce (const max) (tve_wide (elem-get tve_corvette 3))) (* +double_2 (third (tve_size (section-box (elem-get tve_sections 3)))))))
;a corvette's mast, 14 metres of pole, on its sixth
(assert-true "a pole is no wall" (< (reduce (const max) (map (# (second (tve_size %0))) (elem-get tve_corvette 6))) +double_8))
