;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the destroyer: near twice a corvette's length, of the same
; yards, ./yard.inc, in the same frame, its nose at 0, z aft.
;
; From the nose aft: the docking collar on a long prow, its name on its
; sides; the forward hull, a block house along its back, the bridge's
; tower on that and the bridge on the tower; the gun deck, wider, two rows
; of launch cells in its back, launchers and escape pods on its flanks and
; the after director's tower on it; the spine in its open frame; the
; engineering hull; and round that six engines, two over, two under and
; one out to each side.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")

;its sections, in the order of (destroyer-sections)
(enums +destroyer 0
	(enum prow fore deck spine aft house tower bridge director)
	(group engine
		(enum engine0 engine1 engine2 engine3 engine4 engine5)))

;module
(env-push)

;the forms of its hull, +hullform; its engines, those over and under and
;those to the sides, and how far up and across they are
(defq +fore_form ''(22 16 7) +deck_form ''(27 15 9) +trunk_form ''(6 6 3) +house_form ''(13 4 5) +tower_form ''(7 7 5) +bridge_form ''(12 3 11) +director_form ''(5 5 3)
	+engine_kind ''(276 9.5 100 14 (6.5 12.5) 2 0.55 17 19.5 36 74 4 0.45 0.82 5 1.4) +engine_ups ''((27 35) (-27 35))
	+side_kind ''(276 9.5 100 14 (6.5 12.5) 2 0.55 17 19.5 36 74 4 0.38 0.85 5 1.4) +side_ups ''((0 52)))

;its batteries, ./battery.inc, as the corvette's are given, those off its
;middle of its other side as well: the main battery over and under the hull and on the flanks of
;the forward hull and the gun deck; the secondaries on their chamfers;
;and the point defence round the engineering hull and on the engines
(defq *destroyer_guns* (guns-both `(
	(0 160 890 0 1 0 ,+gun_main) (0 150 1790 0 1 0 ,+gun_main) (0 150 2410 0 1 0 ,+gun_main)
	(0 -160 950 0 -1 0 ,+gun_main) (0 -160 1250 0 -1 0 ,+gun_main) (0 -160 1550 0 -1 0 ,+gun_main) (0 -150 1900 0 -1 0 ,+gun_main) (0 -150 2300 0 -1 0 ,+gun_main)
	(220 0 950 1 0 0 ,+gun_main) (220 0 1250 1 0 0 ,+gun_main) (220 0 1550 1 0 0 ,+gun_main) (270 0 2350 1 0 0 ,+gun_main)
	(189 129 1100 1 1 0 ,+gun_second) (189 129 1400 1 1 0 ,+gun_second) (189 -129 1100 1 -1 0 ,+gun_second) (189 -129 1400 1 -1 0 ,+gun_second)
	(240 120 1850 1 1 0 ,+gun_second) (240 120 2350 1 1 0 ,+gun_second) (240 -120 1850 1 -1 0 ,+gun_second) (240 -120 2350 1 -1 0 ,+gun_second)
	(0 160 3300 0 1 0 ,+gun_point) (0 -160 3300 0 -1 0 ,+gun_point)
	(426 346 3300 1 1 0 ,+gun_point) (426 -346 3300 1 -1 0 ,+gun_point) (615 0 3300 1 0 0 ,+gun_point))))

(defun destroyer-sections (seed)
	; (destroyer-sections seed) -> (section ...)
	;the destroyer's sections, +destroyer, its compartments by the seed
	(cat (list
		(hull-section '(0 0 0) (hull-block +fore_form 13 80 4 +kind_name '(:weapons :stores :quarters) (+ seed 1))
			'((0 0.38 0.36) (80 1 1))
			(cat (hull-dock 7 6) (hull-ends 80 +fore_form 1 :nil :t)))
		(hull-section '(80 0 0) (hull-block +fore_form 15 90 4 +kind_windows '(:bridge :quarters :galley :weapons :engine :stores) seed) :nil
			(hull-ends 90 +fore_form 0.5 :t :t))
		(hull-section '(170 0 0) (hull-block +deck_form 13 80 4 +kind_windows '(:weapons :quarters :stores :galley) (+ seed 2)) :nil
			(cat (hull-ends 80 +deck_form 0.5 :t :t) (hull-pods 27 2 6 7) (hull-launchers 27 46 -5) (hull-cells 15 '(20 26 32 38))))
		(hull-section '(250 0 0) (hull-block +trunk_form 9 50 '(6) +kind_hull '(:stores :fuel) (+ seed 3)) :nil
			(cat (hull-truss 50 15 11 2 5) (hull-ends 50 +deck_form 2 :t :nil) (hull-ends 50 +fore_form 2 :nil :t)))
		(hull-section '(300 0 0) (hull-block +fore_form 11 66 4 +kind_hull '(:engine :fuel) (+ seed 4)) :nil
			(hull-ends 66 +fore_form 0.5 :t :nil))
		(hull-section '(102 20 0) (hull-block +house_form 10 58 '() +kind_windows '(:quarters :galley :stores) (+ seed 5)))
		(hull-section '(124 31 0) (hull-block +tower_form 4 24 4 +kind_windows '(:quarters :stores) (+ seed 6)))
		(hull-section '(118 41 0) (hull-block +bridge_form 5 30 '() +kind_windows '(:bridge) (+ seed 7))
			'((0 0.58 0.7) (30 1 1)) (hull-mast 27 3 18 1.4))
		(hull-section '(214 20 0) (hull-block +director_form 3 15 '() +kind_windows '(:weapons) (+ seed 8)) :nil
			(hull-mast 12 5 10 1)))
		(hull-engines +engine_kind +engine_ups (+ seed 9))
		(hull-engines +side_kind +side_ups (+ seed 13))))

(defun destroyer-mouths ()
	; (destroyer-mouths) -> ((mid size) ...)
	(cat (hull-mouths +engine_kind +engine_ups) (hull-mouths +side_kind +side_ups)))

(defun destroyer-host ()
	; (destroyer-host) -> host
	(hull-host *destroyer_guns* (destroyer-sections 0)))

;module
(export-symbols '(*destroyer_guns* destroyer-sections destroyer-mouths destroyer-host))
(env-pop)
