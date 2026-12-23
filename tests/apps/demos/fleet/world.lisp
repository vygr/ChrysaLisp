;the world of a battle's name: the first there was an Earth and its stalk,
;every kind of planet there is among the others, (planet-of), and none with
;a stalk down to a gas giant or to lava
(import "apps/demos/fleet/world.inc")

(defq tfw_home (world-of " HOME  fleet") tfw_worlds (map! (# (world-of (str "world " (!)))) '() 0 200)
	tfw_kind (# (first (first %0))))
(assert-list-eq "home is an Earth, a station over it, its stalk down to it" (list +planet_earth :t :t) (cat (list (tfw_kind tfw_home)) (rest tfw_home)))
(assert-eq "a name's is always the same" (str (world-of "red dawn")) (str (world-of "red dawn")))
(assert-eq "its planet is the name's to any app" (str (planet-of "red dawn")) (str (elem-get (world-of "red dawn") +world_planet)))
(assert-true "no stalk to a giant or to lava" (notany (# (and (find (tfw_kind %0) (list +planet_giant +planet_ringed +planet_lava)) (second %0))) tfw_worlds))
(assert-true "of the rest some have one and some none" (every (lambda (kind)
	(defq stalks (map (const second) (filter (# (= (tfw_kind %0) kind)) tfw_worlds)))
	(and (find :t stalks) (find :nil stalks))) (list +planet_earth +planet_machine +planet_desert +planet_ice +planet_moon +planet_rocky)))
(assert-true "some with no station, and no stalk where there is none" (and (find :nil (map (# (elem-get %0 +world_station)) tfw_worlds))
	(find :t (map (# (elem-get %0 +world_station)) tfw_worlds)) (notany (# (and (second %0) (not (elem-get %0 +world_station)))) tfw_worlds)))
(assert-true "a station at each named for what it is" (every (# (elem-get (world-of %0) +world_station)) '("jupiter" "saturn" "mars")))
