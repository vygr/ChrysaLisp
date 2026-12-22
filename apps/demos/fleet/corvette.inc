;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the corvette: a warship of the station's yards, a vessel,
; ./vessel.inc, the list of its sections, each a block of hull furnished
; inside. In its own frame: its nose at 0, z aft along its length, y its
; back, the bridge's side, x across it.
;
; From the nose aft: the docking collar on the prow, which tapers out to
; the hull, its name on its sides; the forward hull, a row of ports to
; each deck, the bridge's tower standing on it and the bridge on that; the
; midships, narrower, its escape pods along its flanks; the spine, a trunk
; in an open frame, four longerons and their braces, that joins the
; engines' section on; that, the engineering hull; and out from it on
; pylons four engines, each its own section. Its batteries, ./battery.inc,
; stand over and under it and on its flanks; the missiles' launchers
; either side of the forward hull, firing ahead, and their cells upright
; in the midships' back.
;
; Between one section and the next down the hull is a red collar, half of
; it each one's, a blast door across the passage at either side: there it
; comes apart.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")

;its sections, in the order of (corvette-sections)
(enums +corvette 0
	(enum prow fore mid spine aft tower bridge)
	(group engine
		(enum engine0 engine1 engine2 engine3)))

;how long it is, metres, its bells' ends and all, and how far out ahead
;its docking collar is
(defq +corvette_long (n2d 254) +dock_long +double_6)

;module
(env-push)

;the forms of its hull, +hullform: the forward hull, the midships, the
;spine's trunk, the engineering hull, the bridge's tower and the bridge;
;and its engines, +engine, and how far up and across they are, an X
(defq +fore_form ''(18 13 7) +mid_form ''(14 11 7) +trunk_form ''(4.5 4.5 3) +aft_form ''(15 12 7) +tower_form ''(6 5 5) +bridge_form ''(8.5 3 9)
	+engine_kind ''(168 7 76 14 (7) 2 0.6 14 16 21 47 3 0.44 0.83 4 1) +engine_ups ''((18 32) (-18 32)))

;the batteries, ./battery.inc, each its tub's place on the hull,
;decimetres across, up and along, the way it stands out, across, up and
;along, and its type: the main battery, two over the hull, three under it and
;two each flank of the forward hull; the secondaries at the forward
;hull's chamfers, before and behind its middle, and the midships'; and
;the point defence round the engineering hull and on each engine pod's
;outer face
(defq +corvette_guns `'(
	(0 130 560 0 1 0 ,+gun_main) (0 110 1220 0 1 0 ,+gun_main)
	(0 -130 600 0 -1 0 ,+gun_main) (0 -130 900 0 -1 0 ,+gun_main) (0 -110 1300 0 -1 0 ,+gun_main)
	(180 0 700 1 0 0 ,+gun_main) (-180 0 700 -1 0 0 ,+gun_main) (180 0 1000 1 0 0 ,+gun_main) (-180 0 1000 -1 0 0 ,+gun_main)
	(155 105 500 1 1 0 ,+gun_second) (-155 105 500 -1 1 0 ,+gun_second) (155 -105 500 1 -1 0 ,+gun_second) (-155 -105 500 -1 -1 0 ,+gun_second)
	(155 105 1050 1 1 0 ,+gun_second) (-155 105 1050 -1 1 0 ,+gun_second) (155 -105 1050 1 -1 0 ,+gun_second) (-155 -105 1050 -1 -1 0 ,+gun_second)
	(120 90 1450 1 1 0 ,+gun_second) (-120 90 1450 -1 1 0 ,+gun_second) (120 -90 1450 1 -1 0 ,+gun_second) (-120 -90 1450 -1 -1 0 ,+gun_second)
	(0 120 2050 0 1 0 ,+gun_point) (0 -120 2050 0 -1 0 ,+gun_point) (150 0 2050 1 0 0 ,+gun_point) (-150 0 2050 -1 0 0 ,+gun_point)
	(376 236 2000 1 1 0 ,+gun_point) (-376 236 2000 -1 1 0 ,+gun_point) (376 -236 2000 1 -1 0 ,+gun_point) (-376 -236 2000 -1 -1 0 ,+gun_point)))

(defun corvette-sections (seed)
	; (corvette-sections seed) -> (section ...)
	;the corvette's sections, +corvette, its compartments by the seed
	(cat (list
		(hull-section '(0 0 0) (hull-block +fore_form 8 45 '(13) +kind_name '(:weapons :stores :quarters) (+ seed 1))
			'((0 0.4615 0.4444) (45 1 1))
			(cat (hull-dock 7 6) (hull-ends 45 +fore_form 1 :nil :t)))
		(hull-section '(45 0 0) (hull-block +fore_form 12 67 '(9 13 17) +kind_windows '(:bridge :quarters :galley :weapons :engine :stores) seed) :nil
			(cat (hull-ends 67 +fore_form 0.5 :t :t) (hull-launchers 18 2 -2)))
		(hull-section '(112 0 0) (hull-block +mid_form 7 38 '(7 11 15) +kind_windows '(:quarters :galley :stores) (+ seed 2)) :nil
			(cat (hull-ends 38 +fore_form 4.5 :t :nil) (hull-ends 38 +mid_form 0.5 :nil :t)
				(hull-pods 14 2 5 7) (hull-cells 11 '(23.5 29.5))))
		(hull-section '(150 0 0) (hull-block +trunk_form 8 35 '() +kind_hull '(:stores) (+ seed 3)) :nil
			(cat (hull-truss 35 10 8 1.6 4) (hull-ends 35 +mid_form 2 :t :nil) (hull-ends 35 +aft_form 2 :nil :t)))
		(hull-section '(185 0 0) (hull-block +aft_form 8 45 '(8 12 16) +kind_hull '(:engine :fuel) (+ seed 4)) :nil
			(hull-ends 45 +aft_form 0.5 :t :nil))
		(hull-section '(75 18 0) (hull-block +tower_form 3 18 '(5) +kind_hull '(:quarters :stores) (+ seed 5)))
		(hull-section '(70 26 0) (hull-block +bridge_form 4 23 '() +kind_windows '(:bridge) (+ seed 6))
			'((0 0.58 0.7) (23 1 1)) (hull-mast 21 3 14 1.2)))
		(hull-engines +engine_kind +engine_ups (+ seed 7))))

(defun corvette-mouths ()
	; (corvette-mouths) -> ((mid size) ...)
	(hull-mouths +engine_kind +engine_ups))

(defun corvette-host ()
	; (corvette-host) -> host
	(hull-host +corvette_guns (corvette-sections 0)))

(defun corvette-docked (frame)
	; (corvette-docked frame) -> (at turn)
	;where the corvette is and how it is turned, docked nose on at the
	;berth on the station's docking port, (x y z) the station's frame in
	;the world: its length up the station's axis, its back to the
	;station's -y, where you start
	(bind '(x y z) frame)
	(list (nums-scale z (+ +core_top +berth_tall +dock_long))
		(quat-frame (nums-scale z +double_-1) (nums-scale y +double_-1))))

(defun corvette-berths (frame)
	; (corvette-berths frame) -> ((at turn) ...)
	;where each corvette at the station's docking port is and how it is
	;turned, (x y z) the station's frame in the world: the first nose on
	;at its berth, (corvette-docked), and one nose on at each of its
	;clamps, its docking collar on the clamp's pad, its length out across
	;the station's axis, its back up it
	(bind '(x y z) frame)
	(defq out (list (corvette-docked frame)) r (+ +port_radius +clamp_out +dock_long))
	(times +clamps
		(defq a (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +clamps)))
			way (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))))
		(push out (list (nums-add (nums-scale way r) (nums-scale z +port_up))
			(quat-frame (nums-scale way +double_-1) z))))
	out)

;module
(export-symbols '(+corvette_guns corvette-sections corvette-mouths corvette-host corvette-docked corvette-berths))
(env-pop)
