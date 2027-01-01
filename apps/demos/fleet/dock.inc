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

(import "./vessel.inc")
(import "./battery.inc")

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
(defq +dock_in 43.5d +dock_out (* +port_radius (cos (const (/ +double_pi 8d)))) +dock_half (* +dock_out (- (sqrt 2d) 1d))
	+dock_ni 3 +dock_nj 7 +dock_wall 0.4d +dock_gun_out 56d
	+arm_half 6d +arm_deep 9d +pad_thick 4d +pad_half 15d +pad_deep 18d
	+mouth_half 4.8d +mouth_out 0.05d +rim_more 0.4d +rim_long 1.2d +rim_in 0.1d
	+berth_half (* +berth_radius (cos (const (/ +double_pi 8d)))) +octagon_cut (- 2d (sqrt 2d)))

(defun dock-block (ni nj half deep long decks rooms seed)
	; (dock-block ni nj half deep long decks rooms seed) -> block
	;a block of the docks, its decks' tops up from its lower face, ports in
	;its sides and its outer end
	(block-make ni nj half deep long +dock_wall decks +dock_wall 0d +kind_windows '(1 1 1) '(1 1 1)
		(fit-rooms rooms seed) (const fit-strip) (const fit-deck) +kind_windows))

(defun dock-mouth (long half deep cut)
	; (dock-mouth long half deep cut) -> (leaf ...)
	;the mouth a ship docks at in the end of a block so long, half as wide
	;and as deep, chamfered so: dark, and the red rim round the block
	(cat (list (vessel-box (- long 0.5d) (+ long +mouth_out) (neg +mouth_half) +mouth_half (neg +mouth_half) +mouth_half +kind_dock))
		(vessel-ring (- long +rim_in +rim_long) (- long +rim_in) (+ half +rim_more) (+ deep +rim_more) (+ cut (* +rim_more +octagon_cut)) 0.5d +kind_red)))

(defun dock-sections (seed)
	; (dock-sections seed) -> (section)
	;a module, narrower in toward the core
	(defq long (- +dock_out +dock_in) cut (/ (* +dock_half 2d) (n2d +dock_nj)) step (/ (- (* +port_half 2d) (* cut 2d)) 5d))
	(list (vessel-section
		(dock-block +dock_ni +dock_nj +dock_half +port_half long (map! (# (+ cut (* step (n2d (!))))) '() 1 5)
			'(:waiting :desks :lounge :galley :stores :quarters) seed)
		(doubles +dock_in 0d 0d)
		(list (list 0d 1d (/ +dock_in +dock_out)) (list long 1d 1d)))))

(defun clamp-sections (seed)
	; (clamp-sections seed) -> (section ...)
	;a module and its clamp, +clamp
	(defq end (+ +port_radius +clamp_out) long (- end +pad_thick +dock_out) cut (/ (* +arm_half 2d) 3d)
		pad_cut (/ (* +pad_half 2d) 5d))
	(cat (dock-sections seed) (list
		(vessel-section (dock-block 6 3 +arm_half +arm_deep long (list +arm_deep) '(:stores :waiting) (inc seed))
			(doubles +dock_out 0d 0d) :nil
			(vessel-collar 0d +arm_half +arm_deep cut 0.5d))
		(vessel-section (block-make 1 5 +pad_half +pad_deep +pad_thick +dock_wall (list 14d 22d) +dock_wall 0d
				+kind_hull '(1 1 1) '(1 1 1))
			(doubles (- end +pad_thick) 0d 0d) :nil
			(dock-mouth +pad_thick +pad_half +pad_deep pad_cut)))))

(defun berth-sections (seed)
	; (berth-sections seed) -> (section)
	;the berth on the core's top
	(defq cut (/ (* +berth_half 2d) 5d))
	(list (vessel-section
		(dock-block 3 5 +berth_half +berth_half +berth_tall (list (* cut 2d) (* cut 3d)) '(:waiting :desks :stores) seed)
		(doubles (neg +rim_in) 0d 0d) :nil
		(dock-mouth (+ +berth_tall +rim_in) +berth_half +berth_half cut))))

(defun dock-held ()
	; (dock-held) -> ((lo hi))
	;the box in a module's frame of the core, which holds it
	(list (list (doubles 0d (neg +port_half) (neg +dock_half)) (doubles +spindle_radius +port_half +dock_half))))

(defun berth-held ()
	; (berth-held) -> ((lo hi))
	;the box in the berth's frame of the core
	(list (list (doubles -10d (neg +berth_half) (neg +berth_half)) (doubles 0d +berth_half +berth_half))))

(defun dock-place (frame k)
	; (dock-place frame k) -> (at turn)
	;where module k of the docks is and how it is turned, as a ship is,
	;(vessel-frame), (x y z) the station's frame: an eighth of the way
	;round for each, the odd ones the clamps', (corvette-berths)
	(bind '(x y z) frame)
	(defq a (* +double_2pi (/ (n2d k) (const (n2d +docks)))) way (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))))
	(list (nums-scale z +port_up) (quat-frame (nums-scale way -1d) z)))

(defun berth-place (frame)
	; (berth-place frame) -> (at turn)
	;where the berth is and how it is turned, as the ship at it is
	(bind '(x y z) frame)
	(list (nums-scale z +core_top) (quat-frame (nums-scale z -1d) (nums-scale y -1d))))

;the rows of a module with no clamp, in the frame of its place: the
;middle of its outer face, and its top
(defq *dock_guns* (list
	(battery-row (doubles 0d 0d +dock_out) (doubles 0d 0d 1d) +gun_second)
	(battery-row (doubles 0d +port_half +dock_gun_out) (doubles 0d 1d 0d) +gun_second)))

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
