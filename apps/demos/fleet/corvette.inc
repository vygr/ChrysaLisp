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

(import "apps/demos/fleet/vessel.inc")
(import "apps/demos/fleet/battery.inc")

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

;the hull's half widths, half depths and chamfers, a chamfer a bay
;across: the forward hull, the midships, the spine's trunk and the
;engineering hull; the nose's share of the forward hull, up and across; how thick a wall is, and a
;bulkhead's corner, and the inner bulkhead at a section's front end
(defq +fore_half (n2d 18) +fore_deep (n2d 13) +mid_half (n2d 14) +mid_deep (n2d 11)
	+trunk_half (n2d 4.5) +aft_half (n2d 15) +aft_deep (n2d 12) +nose_up (n2d 0.4615) +nose_across (n2d 0.4444)
	+hull_thick (n2d 0.4) +hull_plate +double_2 +hull_collar +double_2)

;the bridge's tower, where along it starts, how long, half wide and half
;deep; the bridge on it, its front's share of its back, up and across;
;its mast
(defq +tower_at (n2d 75) +tower_long (n2d 18) +tower_half (n2d 6) +tower_deep +double_5
	+bridge_at (n2d 70) +bridge_long (n2d 23) +bridge_half (n2d 8.5) +bridge_deep +double_3 +bridge_up (n2d 0.58) +bridge_across (n2d 0.7)
	+mast_tall (n2d 14) +mast_thick (n2d 1.2))

;the escape pods along the midships' flanks, how many along each row, the
;rows, and how far apart along; the spine's frame: how far out its
;longerons are across and up, how thick they are, its bays; the engines:
;where they start along, how far out across and up, how wide, how long
;without its bell, how far along its nose tapers and to what share; its pylon: how long,
;how thick, the shares of the way out it starts and ends, and its pieces;
;how far down the bell its plasma starts and how wide and long that is;
;its red band
(defq +pods 5 +pod_rows 2 +pod_step (n2d 7)
	+frame_half (n2d 10) +frame_deep (n2d 8) +frame_thick (n2d 1.6) +frame_bays 4
	+engine_at (n2d 168) +engine_across (n2d 32) +engine_up (n2d 18) +engine_half (n2d 7) +engine_long (n2d 76) +engine_ni 14 +engine_nose (n2d 0.6)
	+pylon_from (n2d 21) +pylon_to (n2d 47) +pylon_thick +double_3 +pylon_root (n2d 0.44) +pylon_tip (n2d 0.83) +pylon_pieces 4
	+plasma_back (n2d 0.15) +plasma_wide (n2d 8) +plasma_long (n2d 3.5) +band_from (n2d 14) +band_to (n2d 16) +band_proud +double_1/4)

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

(defun corvette-ends (long half deep cut thick front back)
	; (corvette-ends long half deep cut thick front back) -> (leaf ...)
	;a section's halves of the red collars at its front and its back, each
	;round a hull so wide, deep and chamfered, its own so far in, or not
	(cat (if front (vessel-collar +double_0 half deep cut thick) '())
		(if back (vessel-collar (- long (const +double_1) +double_1/2) half deep cut thick) '())))

(defun corvette-spine-frame (long)
	; (corvette-spine-frame long) -> (leaf ...)
	;the spine's open frame round its trunk: its longerons a bay each,
	;braced square across at every bay's end and corner to corner along
	;each side of it
	(defq out (list) step (/ long (n2d +frame_bays)) half (* +frame_thick +double_1/2) thin (* half +double_1/2)
		size_y (* +double_2 +frame_deep) size_z (* +double_2 +frame_half))
	(times +frame_bays
		(defq x (* step (n2d (!))) x1 (+ x step))
		(each (lambda (y) (each (lambda (z)
					(push out (vessel-box x x1 (- y half) (+ y half) (- z half) (+ z half) +kind_hull)))
				(list +frame_half (neg +frame_half))))
			(list +frame_deep (neg +frame_deep)))
		;the two sides, then over and under, (vessel-piece) turned about x
		(push out (vessel-piece :brace (doubles x (neg +frame_deep) (- +frame_half thin)) (doubles step size_y half))
			(vessel-piece :brace (doubles x +frame_deep (- thin +frame_half)) (doubles step size_y half) +double_pi)
			(vessel-piece :brace (doubles x (+ +frame_deep thin) (neg +frame_half)) (doubles step size_z half) +double_hpi)
			(vessel-piece :brace (doubles x (- thin +frame_deep) (neg +frame_half)) (doubles step size_z half) +double_hpi)))
	(times (dec +frame_bays)
		(defq x (* step (n2d (inc (!)))))
		(each (# (push out (vessel-box (- x half) (+ x half) (- %0 half) (+ %0 half) (neg +frame_half) +frame_half +kind_hull))) (list +frame_deep (neg +frame_deep)))
		(each (# (push out (vessel-box (- x half) (+ x half) (neg +frame_deep) +frame_deep (- %0 half) (+ %0 half) +kind_hull))) (list +frame_half (neg +frame_half))))
	out)

(defun corvette-pods ()
	; (corvette-pods) -> (leaf ...)
	;the escape pods in rows along each flank of the midships, their
	;hatches out
	(defq out (list) size (. *fit_sizes* :find :escape))
	(times +pod_rows
		(defq y (* (- (n2d (!)) +double_1/2) (* (second size) +double_2)))
		(times +pods
			(defq x (- (* +pod_step (n2d (inc (!)))) (* (first size) +double_1/2)) half (* (second size) +double_1/2))
			(push out (vessel-piece :escape (doubles x (- y half) (- +mid_half +double_1/10)) size)
				(vessel-piece :escape (doubles x (+ y half) (- +double_1/10 +mid_half)) size +double_pi))))
	out)

(defun engine-extras (across up)
	; (engine-extras across up) -> (leaf ...)
	;what is on the outside of an engine across and up from the hull, 1 or
	;-1 each: its pylon in to the hull, its red band, and at its back its
	;bell, twelve pieces, and its plasma in that
	(defq far (lambda (t) (list (* up +engine_up (- t +double_1)) (* across +engine_across (- t +double_1))))
		low (second *bell_size*) half (* (third *bell_size*) +double_1/2) foot (* +bell_throat (cos (const (/ +double_pi (n2d 12))))))
	(cat (vessel-plate +pylon_from +pylon_to (far +pylon_root) (far +pylon_tip) +pylon_thick +pylon_pieces +kind_hull)
		(vessel-ring +band_from +band_to (+ +engine_half +band_proud) (+ +engine_half +band_proud) (* (+ +engine_half +band_proud) (const (n2d 0.4))) +double_1/2 +kind_red)
		(map! (lambda ()
				(defq a (* +double_2pi (/ (n2d (!)) (const (n2d 12)))) c (cos a) s (sin a))
				(vessel-piece :bell (doubles +engine_long (+ (* foot c) (* half s)) (- (* foot s) (* half c))) *bell_size* a))
			'() 0 12)
		(list (vessel-piece :plasma (doubles (+ +engine_long +plasma_back) (* +plasma_wide +double_-1/2) (* +plasma_wide +double_-1/2)) (doubles +plasma_long +plasma_wide +plasma_wide)))))

;the engines, the way across and up of each, an X
(defq *corvette_engines* (list (list +double_1 +double_1) (list +double_-1 +double_1) (list +double_-1 +double_-1) (list +double_1 +double_-1)))

(defun corvette-block (ni nj half deep long decks sides rooms seed)
	; (corvette-block ni nj half deep long decks sides rooms seed) -> block
	;a section's block, its decks' tops up from its lower face, its rooms of
	;the kinds rooms by the seed
	(block-make ni nj half deep long +hull_thick +hull_plate decks +hull_collar +double_0 sides '(2 1 1) '(2 1 1)
		(fit-rooms rooms seed) (const fit-strip) (const fit-deck)))

(defun corvette-sections (seed)
	; (corvette-sections seed) -> (section ...)
	;the corvette's sections, +corvette, its compartments by the seed
	(defq cut (lambda (half nj) (/ (* half +double_2) (n2d nj))) fore_cut (cut +fore_half 7) mid_cut (cut +mid_half 7) aft_cut (cut +aft_half 7)
		long (- +fore_at +prow_at) fore_long (- +mid_at +fore_at) mid_long (- +spine_at +mid_at) spine_long (- +aft_at +spine_at) aft_long (- +stern_at +aft_at)
		pod (. *fit_sizes* :find :launcher) silo (. *fit_sizes* :find :silo))
	(cat (list
		(vessel-section (corvette-block 8 7 +fore_half +fore_deep long (list +fore_deep) +kind_name '(:weapons :stores :quarters) (+ seed 1))
			(doubles +prow_at +double_0 +double_0) (list (list +double_0 +nose_up +nose_across) (list long +double_1 +double_1))
			(cat (vessel-tube (neg +dock_long) +double_1/2 +dock_radius +dock_thick +kind_hull)
				(vessel-tube (neg +dock_long) (- +double_1 +dock_long) (+ +dock_radius +double_1/3) +double_1/2 +kind_red)
				(corvette-ends long +fore_half +fore_deep fore_cut +double_1 :nil :t)))
		(vessel-section (corvette-block 12 7 +fore_half +fore_deep fore_long (list +double_9 +fore_deep (const (n2d 17))) +kind_windows
				'(:bridge :quarters :galley :weapons :engine :stores) seed)
			(doubles +fore_at +double_0 +double_0) :nil
			(cat (corvette-ends fore_long +fore_half +fore_deep fore_cut +double_1/2 :t :t)
				(list (vessel-piece :launcher (doubles +double_2 +double_-2 (- +fore_half +double_1/10)) pod)
					(vessel-piece :launcher (doubles +double_2 (- (second pod) +double_2) (- +double_1/10 +fore_half)) pod +double_pi))))
		(vessel-section (corvette-block 7 7 +mid_half +mid_deep mid_long (list +double_7 (const (n2d 11)) (const (n2d 15))) +kind_windows '(:quarters :galley :stores) (+ seed 2))
			(doubles +mid_at +double_0 +double_0) :nil
			(cat (corvette-ends mid_long +fore_half +fore_deep fore_cut (- +fore_half (- +mid_half +double_1/2)) :t :nil)
				(corvette-ends mid_long +mid_half +mid_deep mid_cut +double_1/2 :nil :t)
				(corvette-pods)
				(map (# (vessel-piece :silo (doubles %0 (- +mid_deep +double_1/10) (* (third silo) +double_-1/2)) silo)) (list (const (n2d 23.5)) (const (n2d 29.5))))))
		(vessel-section (corvette-block 8 3 +trunk_half +trunk_half spine_long '() +kind_hull '(:stores) (+ seed 3))
			(doubles +spine_at +double_0 +double_0) :nil
			(cat (corvette-spine-frame spine_long)
				(corvette-ends spine_long +mid_half +mid_deep mid_cut +double_2 :t :nil)
				(corvette-ends spine_long +aft_half +aft_deep aft_cut +double_2 :nil :t)))
		(vessel-section (corvette-block 8 7 +aft_half +aft_deep aft_long (list +double_8 (const (n2d 12)) (const (n2d 16))) +kind_hull '(:engine :fuel) (+ seed 4))
			(doubles +aft_at +double_0 +double_0) :nil
			(corvette-ends aft_long +aft_half +aft_deep aft_cut +double_1/2 :t :nil))
		(vessel-section (corvette-block 3 5 +tower_half +tower_deep +tower_long (list +double_5) +kind_hull '(:quarters :stores) (+ seed 5))
			(doubles +tower_at (+ +fore_deep +tower_deep) +double_0))
		(vessel-section (corvette-block 4 9 +bridge_half +bridge_deep +bridge_long '() +kind_windows '(:bridge) (+ seed 6))
			(doubles +bridge_at (+ +fore_deep (* +tower_deep +double_2) +bridge_deep) +double_0)
			(list (list +double_0 +bridge_up +bridge_across) (list +bridge_long +double_1 +double_1))
			(list (vessel-box (- +bridge_long +double_2 +mast_thick) (- +bridge_long +double_2) +bridge_deep (+ +bridge_deep +mast_tall)
				(* +mast_thick +double_-1/2) (* +mast_thick +double_1/2) +kind_white))))
		(map (lambda ((across up))
				(vessel-section (corvette-block +engine_ni 5 +engine_half +engine_half +engine_long (list +double_7) +kind_hull '(:fuel :stores) (+ seed 7 (!)))
					(doubles +engine_at (* up +engine_up) (* across +engine_across))
					(list (list +double_0 +engine_nose +engine_nose) (list (/ (* +engine_long +double_2) (n2d +engine_ni)) +double_1 +double_1) (list +engine_long +double_1 +double_1))
					(engine-extras across up)))
			*corvette_engines*)))

(defun corvette-mouths ()
	; (corvette-mouths) -> (doubles ...)
	;the middles of its engines' bells' mouths, in its frame, the way each
	;opens its z, in the order of its engines' sections
	(map (lambda ((across up)) (frame-out (doubles (+ +engine_at +engine_long +bell_long) (* up +engine_up) (* across +engine_across))
		(vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))) *corvette_engines*))

(defun corvette-host ()
	; (corvette-host) -> host
	;the corvette's triangles and its batteries' tubs, which its batteries
	;are kept clear of, (battery-host)
	(defq s (solid-make) frame (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))
	(battery-tubs s +corvette_guns)
	(cat (battery-host (solid-verts s) +station_vert_size)
		(battery-host (quat-vec3-rot (second frame) (vessel-corners (corvette-sections 0))) 3)))

(defun corvette-docked (frame)
	; (corvette-docked frame) -> (at turn)
	;where the corvette is and how it is turned, docked nose on at the
	;berth on the station's docking port, (x y z) the station's frame in
	;the world: its length up the station's axis, its back to the
	;station's -y, where you start
	(bind '(x y z) frame)
	(list (nums-scale z (+ +port_up +port_half +berth_tall +dock_long))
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
