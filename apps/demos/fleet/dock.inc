;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the station's docks, round the top of its spindle, the core, that
; the stalk goes into, which nothing breaks. Eight modules stand round
; the core, an octagon, each a wedge of it a vessel of its own,
; ./vessel.inc, five decks of compartments, ports in its outer face.
; Every other one has a clamp, an arm out from it with a deck inside, and
; at the end of that the pad a ship docks nose on to, its mouth in the
; bulkhead warning livery; each of the rest has two turrets, one on its
; outer face and one on its top. On the core's top is the berth, a vessel
; too, for a ship nose on along the axis.
;
; A module's frame: x out from the station's axis, y up it, z round it;
; the berth's: x up the axis, y the way the back of a ship at it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.inc")
(import "apps/demos/fleet/battery.inc")

;a clamp's sections, in the order of (clamp-sections), a dock's the first
(enums +clamp 0
	(enum module arm pad))
;the modules, how many, every other one a clamp's
(defq +docks (* +clamps 2))

;module
(env-push)

;how far out the modules start, a little in the core, and their outer
;faces are; half as wide as one is there, an eighth of the way round; their bays; how thick a wall; how far out the middle of a turret on the top is;
;the arm, half as wide and as deep; the pad, how thick, half as wide and as deep;
;the mouth of a berth or a pad: half as wide, how proud of its face, and the
;red rim round that; and the berth's half width, eight sided
(defq +dock_in (n2d 43.5) +dock_out (* +port_radius (cos (const (/ +double_pi (n2d 8))))) +dock_half (* +dock_out (- (sqrt +double_2) +double_1))
	+dock_ni 3 +dock_nj 7 +dock_wall (n2d 0.4) +dock_gun_out (n2d 56)
	+arm_half (n2d 6) +arm_deep (n2d 9) +pad_thick +double_4 +pad_half (n2d 15) +pad_deep (n2d 18)
	+mouth_half (n2d 4.8) +mouth_out (n2d 0.05) +rim_more (n2d 0.4) +rim_long (n2d 1.2) +rim_in (n2d 0.1)
	+berth_half (* +berth_radius (cos (const (/ +double_pi (n2d 8))))) +octagon_cut (- +double_2 (sqrt +double_2)))

(defun dock-block (ni nj half deep long decks rooms seed)
	; (dock-block ni nj half deep long decks rooms seed) -> block
	;a block of the docks, its decks' tops up from its lower face, ports in
	;its sides and its outer end
	(block-make ni nj half deep long +dock_wall decks +dock_wall +double_0 +kind_windows '(1 1 1) '(1 1 1)
		(fit-rooms rooms seed) (const fit-strip) (const fit-deck) +kind_windows))

(defun dock-mouth (long half deep cut)
	; (dock-mouth long half deep cut) -> (leaf ...)
	;the mouth a ship docks at in the end of a block so long, half as wide
	;and as deep, chamfered so: dark, and the red rim round the block
	(cat (list (vessel-box (- long +double_1/2) (+ long +mouth_out) (neg +mouth_half) +mouth_half (neg +mouth_half) +mouth_half +kind_dock))
		(vessel-ring (- long +rim_in +rim_long) (- long +rim_in) (+ half +rim_more) (+ deep +rim_more) (+ cut (* +rim_more +octagon_cut)) +double_1/2 +kind_red)))

(defun dock-sections (seed)
	; (dock-sections seed) -> (section)
	;a module, narrower in toward the core
	(defq long (- +dock_out +dock_in) cut (/ (* +dock_half +double_2) (n2d +dock_nj)) step (/ (- (* +port_half +double_2) (* cut +double_2)) +double_5))
	(list (vessel-section
		(dock-block +dock_ni +dock_nj +dock_half +port_half long (map! (# (+ cut (* step (n2d (!))))) '() 1 5)
			'(:waiting :desks :lounge :galley :stores :quarters) seed)
		(doubles +dock_in +double_0 +double_0)
		(list (list +double_0 +double_1 (/ +dock_in +dock_out)) (list long +double_1 +double_1)))))

(defun clamp-sections (seed)
	; (clamp-sections seed) -> (section ...)
	;a module and its clamp, +clamp
	(defq end (+ +port_radius +clamp_out) long (- end +pad_thick +dock_out) cut (/ (* +arm_half +double_2) +double_3)
		pad_cut (/ (* +pad_half +double_2) +double_5))
	(cat (dock-sections seed) (list
		(vessel-section (dock-block 6 3 +arm_half +arm_deep long (list +arm_deep) '(:stores :waiting) (inc seed))
			(doubles +dock_out +double_0 +double_0) :nil
			(vessel-collar +double_0 +arm_half +arm_deep cut +double_1/2))
		(vessel-section (block-make 1 5 +pad_half +pad_deep +pad_thick +dock_wall (list (const (n2d 14)) (const (n2d 22))) +dock_wall +double_0
				+kind_hull '(1 1 1) '(1 1 1))
			(doubles (- end +pad_thick) +double_0 +double_0) :nil
			(dock-mouth +pad_thick +pad_half +pad_deep pad_cut)))))

(defun berth-sections (seed)
	; (berth-sections seed) -> (section)
	;the berth on the core's top
	(defq cut (/ (* +berth_half +double_2) +double_5))
	(list (vessel-section
		(dock-block 3 5 +berth_half +berth_half +berth_tall (list (* cut +double_2) (* cut +double_3)) '(:waiting :desks :stores) seed)
		(doubles (neg +rim_in) +double_0 +double_0) :nil
		(dock-mouth (+ +berth_tall +rim_in) +berth_half +berth_half cut))))

(defun dock-held ()
	; (dock-held) -> ((lo hi))
	;the box in a module's frame of the core, which holds it
	(list (list (doubles +double_0 (neg +port_half) (neg +dock_half)) (doubles +spindle_radius +port_half +dock_half))))

(defun berth-held ()
	; (berth-held) -> ((lo hi))
	;the box in the berth's frame of the core
	(list (list (doubles +double_-10 (neg +berth_half) (neg +berth_half)) (doubles +double_0 +berth_half +berth_half))))

(defun dock-place (frame k)
	; (dock-place frame k) -> (at turn)
	;where module k of the docks is and how it is turned, as a ship is,
	;(vessel-frame), (x y z) the station's frame: an eighth of the way
	;round for each, the odd ones the clamps', (corvette-berths)
	(bind '(x y z) frame)
	(defq a (* +double_2pi (/ (n2d k) (const (n2d +docks)))) way (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))))
	(list (nums-scale z +port_up) (quat-frame (nums-scale way +double_-1) z)))

(defun berth-place (frame)
	; (berth-place frame) -> (at turn)
	;where the berth is and how it is turned, as the ship at it is
	(bind '(x y z) frame)
	(list (nums-scale z +core_top) (quat-frame (nums-scale z +double_-1) (nums-scale y +double_-1))))

;the rows of a module with no clamp, in the frame of its place: the
;middle of its outer face, and its top
(defq *dock_guns* (list
	(battery-row (doubles +double_0 +double_0 +dock_out) (doubles +double_0 +double_0 +double_1) +gun_second)
	(battery-row (doubles +double_0 +port_half +dock_gun_out) (doubles +double_0 +double_1 +double_0) +gun_second)))

(defun dock-host ()
	; (dock-host) -> host
	;a module, its batteries' tubs and the clamps either side of it, in the
	;frame of its place, which its batteries are kept clear of,
	;(battery-host)
	(defq s (solid-make) frame (list +station_x +station_y +station_z) back (quat-conj (second (dock-place frame 0))))
	(battery-tubs s *dock_guns*)
	(apply (const cat) (cat (list (battery-host (solid-verts s) +station_vert_size))
		(map (lambda (k makes)
				(battery-host (quat-vec3-rot (quat-mul back (second (vessel-frame (dock-place frame k)))) (vessel-corners (makes 0))) 3))
			'(-1 0 1) (list clamp-sections dock-sections clamp-sections)))))

;module
(export-symbols '(dock-sections clamp-sections berth-sections dock-held berth-held dock-place berth-place dock-host *dock_guns*))
(env-pop)
