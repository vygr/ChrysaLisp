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
;boxes along x: two that are as good as one, one narrower, and a gap
(defq tve_box (lambda (x0 x1 z) (list (doubles (n2d x0) +double_0 +double_0) (doubles (n2d x1) +double_10 (n2d z)))))
(assert-list-eq "alike and by each other, one; narrower, or past a gap, its own" '((0 20 10) (20 40 4) (60 80 4))
	(map (lambda ((lo hi)) (list (n2i (first lo)) (n2i (first hi)) (n2i (third hi)))) (boxes-slabs (list (tve_box 0 10 10) (tve_box 10 20 10) (tve_box 20 40 4) (tve_box 60 80 4)))))

;what is left of a section no longer along it than what is looked for
;between two ends, a wall across it: the box of it all, not none
(defq tfv_wall (list (list (doubles +double_0 +double_0 +double_0) (doubles +double_1/4 +double_4 +double_4)) (list (doubles +double_0 +double_4 +double_0) (doubles +double_1/4 +double_8 +double_2))))
(assert-list-eq "one thin panel is a box" '(((0 0 0) (250 4000 4000))) (map (# (map (# (map (# (n2i (* %0 (const (n2d 1000))))) %0)) %0)) (boxes-slabs (list (first tfv_wall)))))
(assert-list-eq "two, the one round both" '(((0 0 0) (250 8000 4000))) (map (# (map (# (map (# (n2i (* %0 (const (n2d 1000))))) %0)) %0)) (boxes-slabs tfv_wall)))
