;the world of a battle's name: the first there was an Earth and its stalk,
;every kind there is among the others, and none with a stalk down to a gas
;giant or to lava
(import "apps/demos/fleet/world.inc")

(defq tfw_home (world-of " HOME  fleet") tfw_worlds (map! (# (world-of (str "world " (!)))) '() 0 200))
(assert-list-eq "home is an Earth, its stalk down to it" (list +planet_earth :t) (slice tfw_home 0 2))
(assert-eq "a name's is always the same" (str (world-of "red dawn")) (str (world-of "red dawn")))
(assert-eq "there are worlds of every kind" 7 (length (unique (sort (map (# (str (first %0))) tfw_worlds)))))
(assert-true "no stalk to a giant or to lava" (notany (# (and (find (first %0) (list +planet_giant +planet_lava)) (second %0))) tfw_worlds))
(assert-true "of the rest some have one and some none" (every (lambda (kind)
	(defq stalks (map (const second) (filter (# (= (first %0) kind)) tfw_worlds)))
	(and (find :t stalks) (find :nil stalks))) (list +planet_earth +planet_machine +planet_desert +planet_ice +planet_moon)))
(assert-true "each of four colours" (every (# (= 4 (length (elem-get %0 +world_tints)))) tfw_worlds))
(assert-true "some with no station, and no stalk where there is none" (and (find :nil (map (const last) tfw_worlds))
	(find :t (map (const last) tfw_worlds)) (notany (# (and (second %0) (not (last %0)))) tfw_worlds)))
