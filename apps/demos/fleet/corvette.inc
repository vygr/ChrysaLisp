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

;where each starts down the hull and it ends, metres from the nose, and
;how long it is, its bells' ends and all; the docking collar on its nose,
;how far out it is, how thick and how long
(defq +prow_at +double_0 +fore_at (n2d 45) +mid_at (n2d 112) +spine_at (n2d 150) +aft_at (n2d 185) +stern_at (n2d 230) +corvette_long (n2d 254)
	+dock_radius (n2d 7) +dock_thick +double_1 +dock_long (n2d 6))

;the forms of its hull, +form: the forward hull, the midships, the
;spine's trunk, the engineering hull, the bridge's tower and the bridge;
;the nose's share of the forward hull, up and across
(defq *fore_form* (hull-form 18 13 7) *mid_form* (hull-form 14 11 7) *trunk_form* (hull-form 4.5 4.5 3)
	*aft_form* (hull-form 15 12 7) *tower_form* (hull-form 6 5 5) *bridge_form* (hull-form 8.5 3 9)
	+nose_up (n2d 0.4615) +nose_across (n2d 0.4444))

;the bridge's tower, where along it starts and how long; the bridge on
;it, its front's share of its back, up and across; its mast
(defq +tower_at (n2d 75) +tower_long (n2d 18)
	+bridge_at (n2d 70) +bridge_long (n2d 23) +bridge_up (n2d 0.58) +bridge_across (n2d 0.7)
	+mast_tall (n2d 14) +mast_thick (n2d 1.2))

;the escape pods along the midships' flanks, how many along each row, the
;rows, and how far apart along; the spine's frame: how far out its
;longerons are across and up, how thick they are, its bays; and its
;engines, +engine, and where each is, up and across, an X
(defq +pods 5 +pod_rows 2 +pod_step (n2d 7)
	+frame_half (n2d 10) +frame_deep (n2d 8) +frame_thick (n2d 1.6) +frame_bays 4
	*corvette_engine* (engine-make 168 7 76 14 '(7) 2 0.6 '(14 16) '(21 47) 3 0.44 0.83 4 1)
	*corvette_engines* (engine-places '((18 32) (-18 32))))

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
	(defq long (- +fore_at +prow_at) fore_long (- +mid_at +fore_at) mid_long (- +spine_at +mid_at) spine_long (- +aft_at +spine_at) aft_long (- +stern_at +aft_at)
		fore_deep (second *fore_form*) mid_half (first *mid_form*) mid_deep (second *mid_form*) tower_deep (second *tower_form*) bridge_deep (second *bridge_form*)
		on (lambda (x up) (doubles x up +double_0)))
	(cat (list
		(vessel-section (hull-block *fore_form* 8 long (list fore_deep) +kind_name '(:weapons :stores :quarters) (+ seed 1))
			(on +prow_at +double_0) (list (list +double_0 +nose_up +nose_across) (list long +double_1 +double_1))
			(cat (hull-dock +dock_radius +dock_long) (hull-ends long *fore_form* +double_1 :nil :t)))
		(vessel-section (hull-block *fore_form* 12 fore_long (list +double_9 fore_deep (const (n2d 17))) +kind_windows
				'(:bridge :quarters :galley :weapons :engine :stores) seed)
			(on +fore_at +double_0) :nil
			(cat (hull-ends fore_long *fore_form* +double_1/2 :t :t) (hull-launchers (first *fore_form*) +double_2 +double_-2)))
		(vessel-section (hull-block *mid_form* 7 mid_long (list +double_7 mid_deep (const (n2d 15))) +kind_windows '(:quarters :galley :stores) (+ seed 2))
			(on +mid_at +double_0) :nil
			(cat (hull-ends mid_long *fore_form* (- (first *fore_form*) (- mid_half +double_1/2)) :t :nil)
				(hull-ends mid_long *mid_form* +double_1/2 :nil :t)
				(hull-pods mid_half +pod_rows +pods +pod_step)
				(hull-cells mid_deep (list (const (n2d 23.5)) (const (n2d 29.5))))))
		(vessel-section (hull-block *trunk_form* 8 spine_long '() +kind_hull '(:stores) (+ seed 3))
			(on +spine_at +double_0) :nil
			(cat (hull-truss spine_long +frame_half +frame_deep +frame_thick +frame_bays)
				(hull-ends spine_long *mid_form* +double_2 :t :nil)
				(hull-ends spine_long *aft_form* +double_2 :nil :t)))
		(vessel-section (hull-block *aft_form* 8 aft_long (list +double_8 (const (n2d 12)) (const (n2d 16))) +kind_hull '(:engine :fuel) (+ seed 4))
			(on +aft_at +double_0) :nil
			(hull-ends aft_long *aft_form* +double_1/2 :t :nil))
		(vessel-section (hull-block *tower_form* 3 +tower_long (list +double_5) +kind_hull '(:quarters :stores) (+ seed 5))
			(on +tower_at (+ fore_deep tower_deep)))
		(vessel-section (hull-block *bridge_form* 4 +bridge_long '() +kind_windows '(:bridge) (+ seed 6))
			(on +bridge_at (+ fore_deep (* tower_deep +double_2) bridge_deep))
			(list (list +double_0 +bridge_up +bridge_across) (list +bridge_long +double_1 +double_1))
			(hull-mast (- +bridge_long +double_2) bridge_deep +mast_tall +mast_thick)))
		(map (# (hull-engine *corvette_engine* %0 (+ seed 7 (!)))) *corvette_engines*)))

(defun corvette-mouths ()
	; (corvette-mouths) -> ((mid size) ...)
	(hull-mouths *corvette_engine* *corvette_engines*))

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
