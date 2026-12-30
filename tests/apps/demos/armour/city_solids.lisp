(report-header "Armour: the city as what a shot may meet, a block of its buildings, each of its boxes")

(import "apps/demos/armour/city_solids.inc")

(defq +tcs_600 (n2d 600) tcs_asked (list) tcs_at (lambda (x y z) (doubles (n2d x) (n2d y) (n2d z)))
	;block b's middle, and a block of two buildings, 20 m square and 40 high,
	;30 m either side of it
	tcs_mid (lambda (b) (bind '(x z) (city-block-at (% b +blocks) (/ b +blocks))) (nums-add (doubles x +double_0 z) (tcs_at 64 0 64)))
	tcs_buildings (lambda (b)
		(push tcs_asked b)
		(map (# (list %0 (+ (* b 10) %0) (list (list (nums-add (tcs_mid b) (tcs_at %1 20 0)) (tcs_at 10 20 10) :nil)))) '(0 1) '(-30 30)))
	tcs_solids (City-solids tcs_buildings)
	;from so far along x of a block's middle, along x
	tcs_shot (lambda (b x way) (. tcs_solids :meet (nums-add (tcs_mid b) (tcs_at x 10 0)) (tcs_at way 0 0) +tcs_600)))
(assert-eq "none asked for till a shot goes by" 0 (length tcs_asked))
(bind '(tcs_far tcs_what) (tcs_shot 44 0 1))
(assert-list-eq "the nearest: how far, its block, its place and its number" '(20 44 1 441) (cat (list (n2i (+ tcs_far +double_1/2))) tcs_what))
(assert-true "only the blocks it goes through" (and (find 44 tcs_asked) (every (# (= (/ %0 +blocks) 4)) tcs_asked)))
(assert-list-eq "the other way, the other" '(44 0 440) (second (tcs_shot 44 0 -1)))
(. tcs_solids :gone 44 441)
(assert-list-eq "one broken, the next beyond it" '(45 0 450) (second (tcs_shot 44 0 1)))
(assert-list-eq "nor by a shot that leans" '(44 0 440) (second (. tcs_solids :meet (nums-add (tcs_mid 44) (tcs_at 70 30 20)) (vec-norm (tcs_at -100 -20 -20)) +tcs_600)))
(assert-eq "over them all, none" :nil (. tcs_solids :meet (nums-add (tcs_mid 44) (tcs_at 0 60 0)) (tcs_at 1 0 0) +tcs_600))
(assert-eq "none past how far it goes" :nil (. tcs_solids :meet (nums-add (tcs_mid 44) (tcs_at 0 10 0)) (tcs_at -1 0 0) +double_10))
