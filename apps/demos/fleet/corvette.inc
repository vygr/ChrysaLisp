;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the corvette: a warship of the station's yards, its hull the
; ring's chamfered section and panels, ./station.inc, drawn with the
; station's shaders. In its own frame: its nose at 0, z aft along its
; length, y its back, the bridge's side, x across it.
;
; From the nose aft: the docking collar; the prow, tapering out to the
; hull; the forward hull, its decks' ports along its sides, and the
; bridge's tower over it, its head on top; the midships, narrower, the
; escape pods along its flanks; the spine, open, four longerons braced
; across, a gridded beam, round a trunk; the engineering hull, and out
; from it on pylons four engine pods, each to break off whole. A
; bulkhead collar at each joint of the hull; its batteries, ./battery.inc,
; their tubs in its mesh, over and under it and on its flanks; the
; missiles' launch tubes either side of the prow, firing forward, and
; their cells upright in the midships' back.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/battery.inc")

;where the hull's parts start and end along it, metres from the nose,
;how long it is, its bells' ends, and how far from its axis it reaches
(defq +corvette_prow +double_0 +corvette_fore (n2d 45) +corvette_mid (n2d 112) +corvette_spine (n2d 150)
	+corvette_aft (n2d 185) +corvette_stern (n2d 230) +corvette_long (n2d 254) +corvette_round (n2d 46))

;the hull's half widths and half depths, and chamfers: the nose, the
;forward hull, the midships and the engineering hull; the bulkhead collar,
;how much bigger and how long; the docking collar on the nose, its radius
;and how long
(defq +nose_half (n2d 8) +nose_deep (n2d 6) +nose_cut +double_2
	+fore_half (n2d 18) +fore_deep (n2d 13) +fore_cut (n2d 5)
	+mid_half (n2d 14) +mid_deep (n2d 11) +mid_cut +double_4
	+aft_half (n2d 15) +aft_deep (n2d 12) +aft_cut +double_4
	+bulk_more (n2d 1.5) +bulk_long +double_3 +dock_radius (n2d 7) +dock_long (n2d 6))

;the bridge: where along the middle of its tower, how high it is, its
;half width and half length at its foot and its top, and its chamfer;
;its head on top, how far forward and aft of the tower's middle it
;reaches, its half width, how far over and under its middle it reaches
;at its front and at its back, and its chamfer; and its mast
(defq +bridge_at (n2d 84) +tower_high (n2d 10) +foot_half (n2d 7) +foot_long (n2d 10) +top_half (n2d 5) +top_long (n2d 7)
	+tower_cut +double_2 +head_fore (n2d 14) +head_aft (n2d 9) +front_half (n2d 6) +front_over +double_1 +front_under (n2d 2.5)
	+back_half (n2d 8.5) +back_over +double_3 +back_under +double_3 +head_cut (n2d 1.2) +mast_tall (n2d 14))

;the escape pods along the midships' flanks: how many along each row,
;the rows, how far apart along, their size; the spine: the longerons'
;half spread across and up, their thickness, the bays of its bracing,
;and the trunk's radius; the engine pods: how far out across and up,
;their radius, where along they start and end, their pylons' length
;along and thickness and the share of the way out they start; and
;their engines' funnels, the radius at their throat and mouth, how long
;and how thick their wall, and the plasma in each, how far its foot is
;back of the throat, its radius and its length
(defq +pods 5 +pod_rows 2 +pod_step (n2d 7) +pod_size (n2d 2.5)
	+spine_half (n2d 10) +spine_deep (n2d 8) +longeron (n2d 1.6) +spine_bays 4 +trunk_radius (n2d 4.5)
	+pod_across (n2d 32) +pod_up (n2d 18) +pod_radius (n2d 7) +pod_from (n2d 168) +pod_to (n2d 244)
	+pylon_long (n2d 26) +pylon_thick +double_3 +pylon_root (n2d 0.3)
	+throat_radius (n2d 4.2) +bell_radius (n2d 5.8) +bell_long (n2d 9) +bell_thick (n2d 0.4) +bell_sides 12
	+plasma_back (n2d 0.15) +plasma_radius +double_4 +plasma_long (n2d 3.5))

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

;the missiles: the launchers either side of the prow, where along, how
;long, how wide and deep, their tubes across and up and how far apart,
;and each tube's mouth; the launch cells in the midships' back, where
;along, how many along and across
(defq +launcher_at (n2d 46) +launcher_long (n2d 16) +launcher_half (n2d 3.5) +launcher_deep (n2d 5)
	+tubes_across 2 +tubes_up 3 +tube_apart (n2d 2.8) +tube_mouth +double_2
	+cells_at (n2d 136) +cells_along 4 +cells_across 2)

;the engine pods, the way across and up of each, an X
(defq +corvette_pods `'(,(list +double_1 +double_1) ,(list +double_-1 +double_1) ,(list +double_-1 +double_-1)
	,(list +double_1 +double_-1)))

;the bulkhead warning livery, gloss red: the bulkhead collars, and its
;bands round each engine pod behind its nose and each launcher behind its
;mouths: where along a pod, how long and how
;far proud of what they are round
(defq +band_at (n2d 182) +band_long +double_2 +band_more (n2d 0.25))

(defq +corvette_z (doubles +double_0 +double_0 +double_1) +corvette_y (doubles +double_0 +double_1 +double_0))

(defun corvette-run (s from to a b)
	; (corvette-run s from to a b)
	;the hull from from to to along it, metres, its section a at from and
	;b at to, the straight between, its ends capped, into the solid s,
	;(station-taper)
	(station-taper s (member-spine (nums-scale +corvette_z from) (nums-scale +corvette_z to) +corvette_y) a b))

(defun corvette-block (s from to x y half deep sides &optional rest)
	; (corvette-block s from to x y half deep sides [rest])
	;a box along the hull from from to to, metres, its middle x across and
	;y up, so half wide and deep, its side walls of the kind sides, its top
	;and bottom of the kind rest, plain hull if not said
	(defq at (doubles x y +double_0) w half h deep rest (ifn rest +kind_hull)
		box (station-round (list (list w h sides) (list w (neg h) rest)
			(list (neg w) (neg h) sides) (list (neg w) h rest))))
	(sweep-along s (member-spine (nums-add at (nums-scale +corvette_z from)) (nums-add at (nums-scale +corvette_z to)) +corvette_y)
		0 1 (lambda (i) box) (const station-marks)))

(defun corvette-bulkhead (s at half deep cut)
	; (corvette-bulkhead s at half deep cut)
	;a bulkhead collar round the hull at at along it, metres, in the
	;bulkhead warning livery, red
	(defq c (station-coat (station-hull (+ half +bulk_more) (+ deep +bulk_more) cut) +kind_red))
	(corvette-run s (- at (* +bulk_long +double_1/2)) (+ at (* +bulk_long +double_1/2)) c c))

(defun corvette-plate (half deep cut)
	; (corvette-plate half deep cut) -> section
	;the prow's section at an end, (station-hull), its two side walls its
	;name plates, ./names.inc, their marks round metres up from the hull's
	;middle, the name laid on them by
	(defq up (- deep cut))
	(map (lambda (p)
			(case (!)
				(0 (list (first p) (second p) +kind_name (neg up) up))
				(4 (list (first p) (second p) +kind_name up (neg up)))
				(:t p)))
		(station-hull half deep cut +kind_name)))

(defun corvette-hull (s &optional open)
	; (corvette-hull s [open])
	;the hull's runs, nose to stern, and their bulkheads; open, but for
	;those drawn as blocks, ./corvette_hull.inc
	(defq nose (station-hull +nose_half +nose_deep +nose_cut +kind_hull)
		fore (station-hull +fore_half +fore_deep +fore_cut +kind_windows)
		mid (station-hull +mid_half +mid_deep +mid_cut +kind_hull)
		aft (station-hull +aft_half +aft_deep +aft_cut +kind_hull))
	(member-tube s (nums-scale +corvette_z (neg +dock_long)) (nums-scale +corvette_z +double_1) +dock_radius 8
		+corvette_y +kind_dock (const station-marks))
	(station-rim s (nums-scale +corvette_z (neg +dock_long)) +corvette_z +dock_radius 8 +corvette_y)
	(station-taper s (member-spine (nums-scale +corvette_z +corvette_prow) (nums-scale +corvette_z +corvette_fore) +corvette_y)
		(corvette-plate +nose_half +nose_deep +nose_cut) (corvette-plate +fore_half +fore_deep +fore_cut) '(0 4))
	(unless open (corvette-run s +corvette_fore +corvette_mid fore fore))
	(corvette-run s +corvette_mid +corvette_spine mid mid)
	(corvette-run s +corvette_aft +corvette_stern aft aft)
	(corvette-bulkhead s +corvette_fore +fore_half +fore_deep +fore_cut)
	(corvette-bulkhead s +corvette_mid +fore_half +fore_deep +fore_cut)
	(corvette-bulkhead s +corvette_spine +mid_half +mid_deep +mid_cut)
	(corvette-bulkhead s +corvette_aft +aft_half +aft_deep +aft_cut))

(defun corvette-head (half over under cut)
	; (corvette-head half over under cut) -> section
	;the section of the bridge's head, so far over and under its middle,
	;chamfered at its corners, its side walls its windows, (station-round)
	(defq w half t over b under c cut)
	(station-round (list
		(list w (- b c) +kind_windows) (list w (- c t) +kind_hull)
		(list (- w c) (neg t) +kind_hull) (list (- c w) (neg t) +kind_hull)
		(list (neg w) (- c t) +kind_windows) (list (neg w) (- b c) +kind_hull)
		(list (- c w) b +kind_hull) (list (- w c) b +kind_hull))))

(defun corvette-bridge (s)
	; (corvette-bridge s)
	;the bridge over the forward hull: its tower, narrowing as it rises,
	;its head on top, its windows along its sides, its top sloping down
	;forward to a low front, and its comms mast at its back, gloss white
	(defq foot (- +fore_deep +double_1) top (+ +fore_deep +tower_high) mid (+ top +back_under)
		foot_at (doubles +double_0 foot +bridge_at) top_at (doubles +double_0 top +bridge_at)
		back (+ +bridge_at +head_aft) front (corvette-head +front_half +front_over +front_under +head_cut)
		aft (corvette-head +back_half +back_over +back_under +head_cut)
		wide (station-hull +foot_half +foot_long +tower_cut +kind_hull) narrow (station-hull +top_half +top_long +tower_cut +kind_hull))
	(station-taper s (member-spine foot_at top_at +corvette_z) wide narrow)
	(station-taper s (member-spine (doubles +double_0 mid (- +bridge_at +head_fore)) (doubles +double_0 mid back) +corvette_y) front aft)
	(member-tube s (doubles +double_0 (+ mid +back_over) (- back +double_2)) (doubles +double_0 (+ mid +back_over +mast_tall) (- back +double_2))
		(const (n2d 0.7)) 6 +corvette_z +kind_white (const station-marks)))

(defun corvette-pods (s)
	; (corvette-pods s)
	;the escape pods in rows along each flank of the midships, each its
	;hatch framed red
	(defq from (+ +corvette_mid +pod_step) x (+ +mid_half (* +pod_size +double_1/2)))
	(each (lambda (side)
			(times +pod_rows
				(defq y (* (- (n2d (!)) +double_1/2) (* +pod_size +double_2)))
				(times +pods
					(defq at (+ from (* +pod_step (n2d (!)))))
					(corvette-block s at (+ at +pod_size) (* side x) y (* +pod_size +double_1/2) (* +pod_size +double_1/2) +kind_hull)
					;its hatch's frame, the bulkhead warning livery
					(corvette-block s (- at +rim_more) (+ at +pod_size +rim_more) (* side (- (+ x (* +pod_size +double_1/2)) +rim_in +rim_in))
						y +rim_in (+ (* +pod_size +double_1/2) +rim_more) +kind_red +kind_red))))
		(list +double_1 +double_-1)))

(defun corvette-spine (s)
	; (corvette-spine s)
	;the spine between the midships and the engine block: four longerons,
	;braced square across and corner to corner at each of its bays, round
	;a trunk
	(defq from +corvette_spine to +corvette_aft step (/ (- to from) (n2d +spine_bays))
		corner (lambda (cx cy z) (doubles (* cx +spine_half) (* cy +spine_deep) z))
		corners (list (list +double_1 +double_1) (list +double_-1 +double_1) (list +double_-1 +double_-1) (list +double_1 +double_-1)))
	(member-tube s (nums-scale +corvette_z from) (nums-scale +corvette_z to) +trunk_radius 8 +corvette_y +kind_hull (const station-marks))
	(each (lambda ((cx cy))
			(member-box s (corner cx cy from) (corner cx cy to) +longeron +longeron +corvette_y +kind_hull (const station-marks)))
		corners)
	(times (inc +spine_bays)
		(defq bay (!) z (+ from (* step (n2d bay))))
		(each (lambda ((ax ay))
				(bind '(bx by) (elem-get corners (% (inc (!)) 4)))
				(member-box s (corner ax ay z) (corner bx by z) +longeron +longeron +corvette_z +kind_hull (const station-marks))
				(if (< bay +spine_bays)
					(member-box s (corner ax ay z) (corner bx by (+ z step)) (const (* +longeron (n2d 0.7))) (const (* +longeron (n2d 0.7)))
						+corvette_z +kind_hull (const station-marks))))
			corners)))

(defun corvette-nacelle (s x y)
	; (corvette-nacelle s x y)
	;an engine pod, its middle x across and y up, along the engineering
	;hull, its pylon in from it to the hull, and its engine's funnel out of
	;its back, its plasma in it: a part that breaks off whole
	(defq mid (doubles x y +double_0) pod (station-hull +pod_radius +pod_radius (const (* +pod_radius (n2d 0.4))) +kind_hull)
		nose (station-hull (const (* +pod_radius (n2d 0.6))) (const (* +pod_radius (n2d 0.6))) (const (* +pod_radius +double_1/4)) +kind_hull)
		band (station-coat (station-hull (+ +pod_radius +band_more) (+ +pod_radius +band_more) (const (* +pod_radius (n2d 0.4)))) +kind_red)
		at (const (+ +pod_from (* (- +pod_to +pod_from) (n2d 0.45)))) root (doubles (* x +pylon_root) (* y +pylon_root) at))
	(station-taper s (member-spine (nums-add mid (nums-scale +corvette_z +pod_from)) (nums-add mid (nums-scale +corvette_z (const (+ +pod_from (n2d 12))))) +corvette_y)
		nose pod)
	(sweep-along s (member-spine (nums-add mid (nums-scale +corvette_z (const (+ +pod_from (n2d 12))))) (nums-add mid (nums-scale +corvette_z +pod_to)) +corvette_y)
		0 1 (lambda (i) pod) (const station-marks))
	(station-taper s (member-spine (nums-add mid (nums-scale +corvette_z +band_at)) (nums-add mid (nums-scale +corvette_z (+ +band_at +band_long))) +corvette_y)
		band band)
	(member-box s root (nums-add mid (nums-scale +corvette_z at)) +pylon_thick +pylon_long +corvette_z +kind_hull (const station-marks))
	(station-funnel s (nums-add mid (nums-scale +corvette_z +pod_to)) +corvette_z +throat_radius +bell_radius +bell_long +bell_thick
		+bell_sides)
	(station-plasma s (nums-add mid (nums-scale +corvette_z (+ +pod_to +plasma_back))) +corvette_z +plasma_radius +plasma_long
		+bell_sides))

(defun corvette-mouths ()
	; (corvette-mouths) -> (doubles ...)
	;the middles of the engines' funnels' mouths, in its frame, the way
	;each opens its z
	(map (lambda ((sx sy)) (doubles (* sx +pod_across) (* sy +pod_up) (+ +pod_to +bell_long))) +corvette_pods))

(defun corvette-engines (s)
	; (corvette-engines s)
	;the four engine pods out from the engineering hull, an X
	(each (lambda ((sx sy)) (corvette-nacelle s (* sx +pod_across) (* sy +pod_up))) +corvette_pods))

(defun corvette-mouth (s at way up)
	; (corvette-mouth s at way up)
	;a launch tube's mouth at at, facing way, dark, square, its up up
	(defq across (vec-cross-3d way up) half (* +tube_mouth +double_1/2))
	(member-box s (nums-sub at (nums-scale across half)) (nums-add at (nums-scale across half))
		(const (n2d 0.4)) +tube_mouth way +kind_dock (const station-marks)))

(defun corvette-missiles (s)
	; (corvette-missiles s)
	;the missiles' launchers either side of the prow, their tubes' mouths
	;forward, and the launch cells in the midships' back, their mouths up
	(defq forward (doubles +double_0 +double_0 +double_-1) x (+ +fore_half +launcher_half)
		y (- +launcher_deep +double_2) front (- +launcher_at +double_1/5))
	(each (lambda (side)
			(corvette-block s +launcher_at (+ +launcher_at +launcher_long) (* side x) y +launcher_half +launcher_deep +kind_hull)
			(corvette-block s (+ +launcher_at +band_long) (+ +launcher_at (* +band_long +double_2)) (* side x) y
				(+ +launcher_half +band_more) (+ +launcher_deep +band_more) +kind_red +kind_red)
			(times +tubes_across
				(defq tx (+ (* side x) (* (- (n2d (!)) +double_1/2) +tube_apart)))
				(times +tubes_up
					(corvette-mouth s (doubles tx (+ y (* (- (n2d (!)) +double_1) +tube_apart)) front) forward +corvette_y))))
		(list +double_1 +double_-1))
	(defq top (+ +mid_deep +double_1) long (* +tube_apart (n2d +cells_along)))
	(corvette-block s +cells_at (+ +cells_at long) +double_0 (- top +double_1/2) (* +tube_apart (n2d +cells_across)) +double_1 +kind_hull)
	(times +cells_along
		(defq z (+ +cells_at (* +tube_apart (+ (n2d (!)) +double_1/2))))
		(times +cells_across
			(corvette-mouth s (doubles (* (- (n2d (!)) +double_1/2) +tube_apart (const (n2d 1.4))) (+ top (const (n2d 0.7))) z)
				+corvette_y +corvette_z))))

(defun corvette-guns (s)
	; (corvette-guns s)
	;the batteries' bases, +corvette_guns, for what keeps clear of them,
	;(battery-tubs)
	(battery-tubs s +corvette_guns))

(defun corvette-solid (&optional open)
	; (corvette-solid [open]) -> solid
	;the corvette, all of it, a solid, lib/mesh/solid.inc, or open, all but
	;its blocks and its batteries, which are drawn apart
	(defq s (solid-make))
	(corvette-hull s open)
	(corvette-bridge s)
	(corvette-pods s)
	(corvette-spine s)
	(corvette-engines s)
	(unless open (corvette-guns s))
	(corvette-missiles s)
	s)

(defun corvette-mesh (&optional open)
	; (corvette-mesh [open]) -> floats
	;the corvette, all of it, or open, all but its blocks, as the station's shaders take it
	(station-solid (corvette-solid open)))

(defun corvette-skin ()
	; (corvette-skin) -> floats
	;the hull of its blocks as it is whole, as (corvette-mesh)
	(defq s (solid-make) fore (station-hull +fore_half +fore_deep +fore_cut +kind_windows))
	(corvette-run s +corvette_fore +corvette_mid fore fore)
	(station-solid s))

(defun corvette-host ()
	; (corvette-host) -> host
	;the corvette's triangles, its batteries clear of them, (battery-host)
	(battery-host (solid-verts (corvette-solid)) +station_vert_size))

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

(defun corvette-model (place)
	; (corvette-model place) -> mat4
	;the corvette's model, at its place, (at turn)
	(bind '(at turn) place)
	(bind '(x y z) (quat-axes turn))
	(mat4x4-axes x y z at))
