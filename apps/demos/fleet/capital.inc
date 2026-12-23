;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the capital ship: a kilometre and a half of the same yards,
; ./yard.inc, in the same frame as the rest, its nose at 0, z aft.
;
; From the nose aft: the docking collar on a long prow, its name on its
; sides; the forward hull, launch cells in its back; the main hull, four
; sections alike; the spine in its open frame; the engineering hull; and
; round that eight engines, two over, two under and two out to each side.
; On each flank of the main hull a sponson for the broadside; along its
; back a citadel, the bridge's tower on that and the bridge on the tower,
; and a second tower aft of it; a director's tower forward of them, and
; one under the keel.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")

;its sections, in the order of (capital-sections)
(enums +capital 0
	(enum prow fore)
	(group main
		(enum main0 main1 main2 main3))
	(enum spine aft sponson0 sponson1 citadel tower bridge after director keel)
	(group engine
		(enum engine0 engine1 engine2 engine3 engine4 engine5 engine6 engine7)))

;module
(env-push)

;the forms of its hull, +hullform; how far apart its decks are; where its
;main hull starts and how long a section of it is; its engines, those
;over and under and those to the sides, and how far up and across they are
(defq +fore_form ''(50 32 10) +main_form ''(60 38 12) +trunk_form ''(16 14 4) +sponson_form ''(18 22 4) +citadel_form ''(30 9 12)
	+tower_form ''(18 14 5) +bridge_form ''(30 6 16) +after_form ''(12 12 4) +director_form ''(8 6 5) +keel_form ''(14 10 4)
	+deck_tall 7 +main_from 340 +main_long 180
	+engine_kind ''(1150 22 320 20 (15 22 29) 2 0.55 48 54 40 140 9 0.45 0.82 6 3.2) +engine_ups ''((62 34) (-62 34))
	+side_kind ''(1150 22 320 20 (15 22 29) 2 0.55 48 54 40 140 9 0.45 0.82 6 3.2) +side_ups ''((25 100) (-25 100))
	+main_rooms ''(:quarters :weapons :stores :galley :engine))

;its batteries, ./battery.inc, as the corvette's are given, those off its
;middle of its other side as well: the main battery over and under the
;main hull, on its flanks and the sponsons'; the secondaries on its
;chamfers, over and under the sponsons; and the point defence round the
;engineering hull and on the engines
(defq *capital_guns* (guns-both `(
	(0 320 2250 0 1 0 ,+gun_main) (0 -320 2500 0 -1 0 ,+gun_main) (0 -320 3100 0 -1 0 ,+gun_main)
	(250 380 4070 0 1 0 ,+gun_main) (250 380 4970 0 1 0 ,+gun_main) (250 380 5870 0 1 0 ,+gun_main) (0 380 9920 0 1 0 ,+gun_main)
	(250 -380 4070 0 -1 0 ,+gun_main) (250 -380 8570 0 -1 0 ,+gun_main) (250 -380 9920 0 -1 0 ,+gun_main)
	(600 0 4070 1 0 0 ,+gun_main) (600 0 4970 1 0 0 ,+gun_main) (600 0 9470 1 0 0 ,+gun_main) (600 0 10370 1 0 0 ,+gun_main)
	(960 0 6200 1 0 0 ,+gun_main) (960 0 7000 1 0 0 ,+gun_main) (960 0 7800 1 0 0 ,+gun_main)
	(550 330 4520 1 1 0 ,+gun_second) (550 330 9470 1 1 0 ,+gun_second) (550 -330 4520 1 -1 0 ,+gun_second) (550 -330 9470 1 -1 0 ,+gun_second)
	(780 220 6500 0 1 0 ,+gun_second) (780 220 7500 0 1 0 ,+gun_second) (780 -220 6500 0 -1 0 ,+gun_second) (780 -220 7500 0 -1 0 ,+gun_second)
	(0 320 12000 0 1 0 ,+gun_point) (0 -320 12000 0 -1 0 ,+gun_point)
	(1176 426 13700 1 1 0 ,+gun_point) (1176 -426 13700 1 -1 0 ,+gun_point))))

(defun capital-sections (seed)
	; (capital-sections seed) -> (section ...)
	;the capital ship's sections, +capital, its compartments by the seed
	(defq main (hull-block +main_form 15 +main_long +deck_tall +kind_windows +main_rooms (+ seed 1))
		main_out (cat (hull-ends +main_long +main_form 1 :t :t) (hull-bands +main_form +kind_red 1.6 4 '(1.5 174.5))
			(hull-bands +main_form +kind_hull 1.2 3 '(43.5 88.5 133.5))
			(hull-pods 60 2 4 9) (hull-launchers 60 98 -6) (hull-cells 38 '(142 152 162)))
		sponson (hull-block +sponson_form 25 300 +deck_tall +kind_hull '(:weapons :stores) (+ seed 2)))
	(cat (list
		(hull-section '(0 0 0) (hull-block +fore_form 17 200 +deck_tall +kind_name '(:weapons :stores :quarters) (+ seed 3))
			'((0 0.36 0.32) (200 1 1))
			(cat (hull-dock 9 8) (hull-ends 200 +fore_form 1 :nil :t)))
		(hull-section '(200 0 0) (hull-block +fore_form 12 140 +deck_tall +kind_windows '(:weapons :quarters :stores :galley) (+ seed 4)) :nil
			(cat (hull-ends 140 +fore_form 1 :t :t) (hull-bands +fore_form +kind_red 1.6 4 '(1.5 134.5)) (hull-bands +fore_form +kind_hull 1.2 3 '(44)) (hull-pods 50 2 8 9) (hull-launchers 50 90 -12) (hull-cells 32 '(50 60 70 80 90 100 110)))))
		(map! (# (hull-section (list (+ +main_from (* (!) +main_long)) 0 0) main :nil main_out)) '() 0 (const (inc (- +capital_main_last +capital_main_first))))
		(list (hull-section '(1060 0 0) (hull-block +trunk_form 9 100 '(10 18) +kind_hull '(:stores :fuel) (+ seed 5)) :nil
			(cat (hull-truss 100 34 24 4 5) (hull-ends 100 +main_form 2 :t :nil) (hull-ends 100 +fore_form 2 :nil :t)))
		(hull-section '(1160 0 0) (hull-block +fore_form 12 140 +deck_tall +kind_hull '(:engine :fuel) (+ seed 6)) :nil
			(cat (hull-ends 140 +fore_form 1 :t :nil) (hull-bands +fore_form +kind_red 1.6 4 '(1.5)))))
		(map (# (hull-section (list 550 0 %0) sponson '((0 0.5 0.6) (48 1 1) (252 1 1) (300 0.5 0.6)) (hull-bands +sponson_form +kind_red 0.8 4 '(48 248)))) '(-78 78))
		(list (hull-section '(620 47 0) (hull-block +citadel_form 28 330 '() +kind_windows '(:quarters :galley :stores :bridge) (+ seed 7))
			'((0 1 0.6) (48 1 1) (330 1 1)))
		(hull-section '(700 70 0) (hull-block +tower_form 8 80 +deck_tall +kind_windows '(:quarters :stores) (+ seed 8)))
		(hull-section '(684 90 0) (hull-block +bridge_form 8 66 '() +kind_windows '(:bridge) (+ seed 9))
			'((0 0.6 0.7) (66 1 1)) (hull-mast 56 6 60 3))
		(hull-section '(850 68 0) (hull-block +after_form 6 60 +deck_tall +kind_windows '(:weapons :quarters) (+ seed 10)) :nil
			(hull-mast 40 12 30 2))
		(hull-section '(410 44 0) (hull-block +director_form 4 36 '() +kind_windows '(:weapons) (+ seed 11)) :nil
			(hull-mast 28 6 20 2))
		(hull-section '(600 -48 0) (hull-block +keel_form 9 100 +deck_tall +kind_windows '(:bridge :weapons) (+ seed 12))
			'((0 0.6 0.7) (33 1 1) (100 1 1))))
		(hull-engines +engine_kind +engine_ups (+ seed 13))
		(hull-engines +side_kind +side_ups (+ seed 13))))

(defun capital-mouths ()
	; (capital-mouths) -> ((mid size) ...)
	(cat (hull-mouths +engine_kind +engine_ups) (hull-mouths +side_kind +side_ups)))

(defun capital-host ()
	; (capital-host) -> host
	(hull-host *capital_guns* (capital-sections 0)))

;module
(export-symbols '(*capital_guns* capital-sections capital-mouths capital-host))
(env-pop)
