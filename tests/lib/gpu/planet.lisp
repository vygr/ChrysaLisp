(report-header "GPU: planets of a name, lib/gpu/planet.inc")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/math/vector.inc")
(import "lib/gpu/planet.inc")

;what a planet is, by its name
(defq tpl_all (map! (# (planet-of (str "world " (!)))) '() 0 200))
(assert-list-eq "a name's is always the same, there are planets of every kind, each of four colours, and two of its air, every ringed one has rings, and no other" (list (str (planet-of "red dawn")) 9 :t :t) (list
	(str (planet-of " Red  DAWN"))
	(length (unique (sort (map (# (str (first %0))) tpl_all))))
	(if (every (# (and (= 4 (length (elem-get %0 +globe_tints)))
	(= 3 (length (elem-get %0 +globe_air_high)) (length (elem-get %0 +globe_air_low))))) tpl_all) :t)
	(if (every (# (eql (= (first %0) +planet_ringed) (if (elem-get %0 +globe_rings) :t))) tpl_all) :t)))
(defq tpl_ringed (filter (# (= (first %0) +planet_ringed)) tpl_all))
(assert-true "their rings and colours differ by the name" (and (> (length (unique (sort (map (# (str (elem-get %0 +globe_rings))) tpl_ringed)))) 3)
	(> (length (unique (sort (map (# (str (elem-get %0 +globe_tints))) tpl_ringed)))) 2)))
(assert-true "the rings are clear of its face, the outside of them further out, and thick" (every (lambda (planet)
	(bind '(from to & thick) (first (elem-get planet +globe_rings)))
	(and (< +double_1 from to) (> thick +double_0))) tpl_ringed))
(assert-list-eq "jupiter, saturn and mars are what they say, and say so, where another name does not" (list (list +planet_giant +planet_ringed +planet_rocky) (list +planet_giant :nil)) (list
	(map (# (first (planet-of %0))) '("Jupiter" "saturn" "mars"))
	(map (const planet-named) '("JUPITER" "rust"))))
(assert-eq "one of a kind asked for is of that kind" +planet_lava (first (planet-row +planet_lava)))

;what its maps are baked by
(bind '(tpl_vals tpl_storms tpl_facing) (planet-looks "jupiter" (planet-of "jupiter")))
(assert-list-eq "each input of the bake once, its storms ways out from its middle, a radius each, none in another" '(:t :t :t) (list
	(= (length tpl_vals) (length (unique (sort (map (# (str (first %0))) tpl_vals)))) 12)
	(if (every (# (< (abs (- (vec-length (slice %0 0 3)) +double_1)) (const (n2d 0.0001)))) tpl_storms) :t)
	(if (every (lambda ((a b))
		(bind '(p q) (map (# (elem-get tpl_storms %0)) (list a b)))
		(< (nums-dot (slice p 0 3) (slice q 0 3)) (cos (+ (last p) (last q)))))
	'((0 1) (1 2) (2 0))) :t)))
(assert-true "what is to be seen of a giant is its greatest storm" (progn
	(bind '(x & z &ignore) (first tpl_storms))
	(< (abs (- (* x (cos tpl_facing)) (* +double_-1 z (sin tpl_facing)))) (const (n2d 0.0001)))))
(assert-true "an Earth has nothing that is" (not (third (planet-looks "blue marble" (planet-row +planet_earth)))))

;the inputs of the shaders that draw it
(defq tpl_maps (list :nil :nil :nil tpl_storms tpl_facing '(2048 1024)))
(assert-list-eq "the planet's own, all there" '("air_blue" "air_red" "cloud_pixels" "planet_pixels" "storm0" "storm1" "storm2")
	(sort (map (# (str (first %0))) (planet-look-vals (planet-of "jupiter") tpl_maps))))
(assert-list-eq "its maps as big as they were made" (list (const (doubles (n2d 2048) (n2d 1024))) (const (doubles (n2d 2048) (n2d 1024))))
	(map second (filter (# (find (first %0) '(planet_pixels cloud_pixels))) (planet-look-vals (planet-of "jupiter") tpl_maps))))
(assert-list-eq "rings of one with none, not thick, of one with rings, its own" '(:t :t) (list
	(= +double_0 (last (second (first (planet-ring-vals (planet-of "mars"))))))
	(> (last (second (first (planet-ring-vals (planet-of "saturn"))))) +double_0)))

;a small map of it baked, by the GPU or the nodes
(defq tpl_bakes (map (# (planet-bake 64 32 (cat (first (planet-looks %0 (planet-of %0))) (list (list 'layer +double_0))))) '("jupiter" "mars" "jupiter")))
(assert-list-eq "the same of the same name, and another of another" '(:t :t) (list
	(eql (first tpl_bakes) (third tpl_bakes))
	(nql (first tpl_bakes) (second tpl_bakes))))
