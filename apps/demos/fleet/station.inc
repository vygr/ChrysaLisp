;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the orbital station, its parts: each a mesh of its own, drawn as
; many times as it stands, so any one of them may later be hidden, broken
; and its pieces thrown. In the station's own frame, its axis z the way up
; the stalk, away from the planet, its middle at 0.
;
; The spindle round the stalk, fixed; on it the hub, turning, and from the
; hub a spoke out to each of the ring's 24 sections, each spoke three
; pieces flanged where they join, so it breaks into them; each an arc of a hull
; chamfered at its corners, a bulkhead collar at its joint, turning with
; the hub for a 1 g at the rim. Under the ring three docking arms, a dock
; at each end, and over it two solar wings and the antennae.
;
; All of members, lib/mesh/member.inc, and sweeps along paths,
; lib/mesh/sweep.inc, as Trench's ring and Drive's furniture: each corner
; marked how far along its member or arc, how far round its section and
; its kind, (station-marks), so its panels are laid in metres both ways.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/mesh/path.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/sweep.inc")
(import "lib/mesh/member.inc")

;a corner of the station's, a solid's, lib/mesh/solid.inc, and its marks,
;(station-marks); and its parts, each a mesh of (station-meshes), in the
;order (station-parts) numbers them
(enums +station_vert +solid_vert_size
	(enum along d kind))
(enums +part 0
	(enum spindle hub section spoke arm solar antenna))

;the kinds of face, as the station's pixel shader knows them: plain hull,
;the ring's side walls with their windows, deck over deck, a solar wing's cells, the dark
;of a dock's mouth
(defq +kind_hull +double_0 +kind_windows +double_1 +kind_solar +double_2 +kind_dock +double_3)

;the ring: its radius to its section's middle, metres, its sections, the
;samples along each, the section's half width along the axis and half
;depth out, its corners' chamfer, and the bulkhead collar at each joint,
;how much bigger and how long; how fast it turns, radians a second, for
;a 1 g at its rim
(defq +ring_radius (n2d 800) +ring_sections 24 +ring_steps 8 +ring_half_wide (n2d 40) +ring_half_deep (n2d 25)
	+ring_chamfer (n2d 8) +collar_more (n2d 3) +collar_long (n2d 5) +ring_turn (n2d 0.1107))

;a hull panel round, metres, ./station_lit.shader's hull_panel's, each
;face of plain hull laid from a whole one, so the panels' seams are where
;the wreck of a section of the ring is cut, ./section.inc
(defq +hull_round +double_4)

;the spindle, its radius and half height; the hub, its radius and half
;height; the spokes, one to each section, how wide round and how deep
;along the axis, how many pieces each, and the flange at each piece's
;inner end, how much bigger and how long
(defq +spindle_radius (n2d 45) +spindle_half (n2d 320) +hub_radius (n2d 120) +hub_half (n2d 60)
	+spoke_wide (n2d 20) +spoke_deep (n2d 30) +spoke_pieces 3 +flange_more +double_2 +flange_long +double_4)

;the docking arms: how many, how far down, how far out, how wide and
;deep, and their docks, their radius and half length
(defq +arms 3 +arm_down (n2d -280) +arm_out (n2d 380) +arm_wide (n2d 22) +arm_deep (n2d 14)
	+dock_radius (n2d 24) +dock_half (n2d 20))

;the solar wings: how far up, where each starts and ends out from the
;axis, how wide and how thin; the antennae: how many, how far out, their
;foot, how tall and how thick
(defq +solar_up (n2d 250) +solar_from (n2d 120) +solar_to (n2d 560) +solar_wide (n2d 140) +solar_thin +double_2
	+antennae 3 +antenna_out (n2d 30) +antenna_tall (n2d 150) +antenna_radius (n2d 1.5))

(defq +station_x (doubles +double_1 +double_0 +double_0) +station_y (doubles +double_0 +double_1 +double_0)
	+station_z (doubles +double_0 +double_0 +double_1))

(defun station-marks (along d kind)
	; (station-marks along d kind) -> doubles
	;what a corner is drawn with: how far along, round the section, and its
	;kind
	(doubles along d kind))

(defun station-tangents (v)
	; (station-tangents v) -> doubles
	;a solid's corners, each its place, normal and marks, each with the way
	;along its face its mark along grows, worked out of each triangle's
	;places and marks, so its panels are lit the way they are laid, 1 long
	;if its mark round grows the way of the normal crossed with it, 2 if
	;the other; a face along which it does not grow, a member's end or a
	;bulkhead's, any way across it, and its panels laid that way and the
	;way across that, plain hull, never ports run into strips
	(defq parts (list) stride +station_vert_size
		at (# (slice v (+ %0 +solid_vert_at_first) (+ %0 +solid_vert_at_last 1)))
		along (# (elem-get v (+ %0 +station_vert_along))) d (# (elem-get v (+ %0 +station_vert_d))))
	(times (/ (length v) (* 3 stride))
		(defq o (* (!) 3 stride) o1 (+ o stride) o2 (+ o1 stride)
			p0 (at o) n (slice v (+ o +solid_vert_normal_first) (+ o +solid_vert_normal_last 1))
			e1 (nums-sub (at o1) p0) e2 (nums-sub (at o2) p0)
			u0 (along o) w0 (d o) du1 (- (along o1) u0) dw1 (- (d o1) w0) du2 (- (along o2) u0) dw2 (- (d o2) w0)
			det (- (* du1 dw2) (* du2 dw1)) way (nums-sub (nums-scale e1 dw2) (nums-scale e2 dw1))
			round (nums-sub (nums-scale e2 du1) (nums-scale e1 du2)) hand +double_1 flat :nil)
		(cond
			((> (* det det) (const (/ +double_1 (n2d 1000000))))
				(setq way (vec-norm (nums-scale way (recip det))) round (nums-scale round (recip det)))
				(if (< (nums-dot (vec-cross-3d n way) round) +double_0) (setq hand +double_2)))
			((setq way (vec-norm (vec-cross-3d n (if (> (* (third n) (third n)) +double_1/2) +station_x +station_z)))
				flat (vec-cross-3d n way))))
		(setq way (nums-scale way hand))
		(times 3
			(defq c (+ o (* (!) stride)) corner (slice v c (+ c stride)))
			(when flat
				(elem-set corner +station_vert_along (nums-dot (at c) way))
				(elem-set corner +station_vert_d (nums-dot (at c) flat))
				(elem-set corner +station_vert_kind +kind_hull))
			(push parts corner way)))
	(apply (const cat) parts))

(defun station-solid (s)
	; (station-solid s) -> floats
	;a solid's corners as the station's shaders take them, each with its
	;way along, (station-tangents)
	(nums-convert (station-tangents (solid-verts s)) (floats)))

(defun station-round (pts)
	; (station-round pts) -> ((d drop kind from to) ...)
	;a section of points (d drop kind), counter clockwise across and up,
	;each edge its own kind and how far round it goes from and to; a wall
	;of windows from 0 across it, so its decks are laid from its edge, one
	;of plain hull from the next whole panel round on, +hull_round
	(defq round +double_0)
	(map (lambda ((d drop kind))
			(bind '(d1 drop1 &ignore) (elem-get pts (% (inc (!)) (length pts))))
			(defq dd (- d1 d) dy (- drop1 drop) wide (sqrt (+ (* dd dd) (* dy dy))))
			(cond
				((= kind +kind_windows)
					(setq round (+ round wide))
					(list d drop kind +double_0 wide))
				(:t (defq from (* +hull_round (neg (floor (/ (neg round) +hull_round)))))
					(setq round (+ from wide))
					(list d drop kind from round))))
		pts))

(defun station-hull (half_wide half_deep chamfer)
	; (station-hull half_wide half_deep chamfer) -> section
		;the ring's hull section, chamfered at its corners, its two side walls,
	;square to the axis, the windows', the rest plain hull, counter
	;clockwise across and up, drop down
	(defq w half_wide h half_deep c chamfer)
	(station-round (list
		(list w (- h c) +kind_windows) (list w (- c h) +kind_hull)
		(list (- w c) (neg h) +kind_hull) (list (- c w) (neg h) +kind_hull)
		(list (neg w) (- c h) +kind_windows) (list (neg w) (- h c) +kind_hull)
		(list (- c w) h +kind_hull) (list (- w c) h +kind_hull))))

(defun station-ring-spine ()
	; (station-ring-spine) -> spine
	;the path of a section of the ring, from angle 0 round its share of the
	;circle, at its middle, the way along it round, up out from the axis
	(defq origins (list) acrosses (list) unders (list) ways (list) ups (list) alongs (doubles)
		arc (/ +double_2pi (n2d +ring_sections)))
	(each! (lambda ()
			(defq a (* arc (/ (n2d (!)) (n2d +ring_steps))) c (cos a) s (sin a)
				way (doubles (neg s) c +double_0) up (doubles c s +double_0))
			(push origins (nums-scale up +ring_radius)) (push acrosses (vec-cross-3d way up))
			(push unders (nums-scale up +double_-1)) (push ways way) (push ups up) (push alongs (* a +ring_radius)))
		'() 0 (inc +ring_steps))
	(path-frames origins acrosses unders ways ups (fill (doubles) (inc +ring_steps) +double_0) +double_0 alongs))

(defun station-section ()
	; (station-section) -> floats
	;a section of the ring, its hull swept round its arc and its bulkhead
	;collar at its start, each closed
	(defq s (solid-make) spine (station-ring-spine)
		hull (station-hull +ring_half_wide +ring_half_deep +ring_chamfer)
		collar (station-hull (+ +ring_half_wide +collar_more) (+ +ring_half_deep +collar_more) +ring_chamfer))
	(sweep-along s spine 0 +ring_steps (lambda (i) hull) (const station-marks))
	(sweep-along s spine 0 1 (lambda (i) collar) (const station-marks) :nil +double_0
		(/ +collar_long (/ (* +ring_radius +double_2pi) (n2d (* +ring_sections +ring_steps)))))
	(station-solid s))

(defun station-spoke-from ()
	; (station-spoke-from) -> (from long)
	;where a spoke starts out from the axis, in the hub, and how long each
	;of its pieces is, to the ring's inner face
	(defq from (- +hub_radius +double_2))
	(list from (/ (- (+ (- +ring_radius +ring_half_deep) +double_2) from) (n2d +spoke_pieces))))

(defun station-spoke ()
	; (station-spoke) -> floats
	;a piece of a spoke, out along x from 0 as long as one is, its flange
	;at its inner end
	(defq s (solid-make) long (second (station-spoke-from)))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (nums-scale +station_x long)
		+spoke_wide +spoke_deep +station_z +kind_hull (const station-marks))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (nums-scale +station_x +flange_long)
		(+ +spoke_wide +flange_more +flange_more) (+ +spoke_deep +flange_more +flange_more) +station_z +kind_hull (const station-marks))
	(station-solid s))

(defun station-hub ()
	; (station-hub) -> floats
	(defq s (solid-make))
	(member-tube s (nums-scale +station_z (neg +hub_half)) (nums-scale +station_z +hub_half) +hub_radius 24
		+station_y +kind_hull (const station-marks))
	(station-solid s))

(defun station-spindle ()
	; (station-spindle) -> floats
	(defq s (solid-make))
	(member-tube s (nums-scale +station_z (neg +spindle_half)) (nums-scale +station_z +spindle_half) +spindle_radius 16
		+station_y +kind_hull (const station-marks))
	(station-solid s))

(defun station-arm ()
	; (station-arm) -> floats
	;a docking arm, out along x under the ring, and its dock at its end
	(defq s (solid-make) foot (nums-scale +station_z +arm_down) end (nums-add foot (nums-scale +station_x +arm_out)))
	(member-box s (nums-add foot (nums-scale +station_x (- +spindle_radius +double_2))) end +arm_wide +arm_deep
		+station_z +kind_hull (const station-marks))
	(member-tube s (nums-sub end (nums-scale +station_z +dock_half)) (nums-add end (nums-scale +station_z +dock_half))
		+dock_radius 16 +station_x +kind_dock (const station-marks))
	(station-solid s))

(defun station-solar ()
	; (station-solar) -> floats
	;a solar wing, out along x over the ring, its mast from the spindle
	(defq s (solid-make) at (nums-scale +station_z +solar_up))
	(member-box s (nums-add at (nums-scale +station_x (- +spindle_radius +double_2))) (nums-add at (nums-scale +station_x +solar_from))
		+arm_deep +arm_deep +station_z +kind_hull (const station-marks))
	(member-box s (nums-add at (nums-scale +station_x +solar_from)) (nums-add at (nums-scale +station_x +solar_to))
		+solar_wide +solar_thin +station_z +kind_solar (const station-marks))
	(station-solid s))

(defun station-antenna ()
	; (station-antenna) -> floats
	;an antenna on the spindle's top, off the axis along x
	(defq s (solid-make) foot (nums-add (nums-scale +station_z (- +spindle_half +double_2)) (nums-scale +station_x +antenna_out)))
	(member-tube s foot (nums-add foot (nums-scale +station_z +antenna_tall)) +antenna_radius 6
		+station_x +kind_hull (const station-marks))
	(station-solid s))

(defun station-turned (frame a &optional out)
	; (station-turned frame a [out]) -> mat4
	;the station's frame, (x y z) the ways of its axes in the world, turned
	;about its axis by a, at its middle the world's start, or out along
	;its turned x so far
	(bind '(x y z) frame)
	(defq c (cos a) s (sin a) tx (nums-add (nums-scale x c) (nums-scale y s)))
	(mat4x4-axes tx (nums-sub (nums-scale y c) (nums-scale x s)) z
		(if out (nums-scale tx out) (const (doubles +double_0 +double_0 +double_0)))))

(defun station-parts (frame seconds)
	; (station-parts frame seconds) -> ((mesh model) ...)
	;every part as it stands at a time, its mesh's number of
	;(station-meshes) and its model: the ring, its spokes' pieces and hub turned as
	;far as the time has turned them, the rest fixed
	(defq turn (* seconds +ring_turn) out (list (list +part_spindle (station-turned frame +double_0)) (list +part_hub (station-turned frame turn))))
	(times +ring_sections
		(push out (list +part_section (station-turned frame (+ turn (* +double_2pi (/ (n2d (!)) (n2d +ring_sections))))))))
	;a spoke to the middle of each section, its pieces end to end
	(bind '(from long) (station-spoke-from))
	(times +ring_sections
		(defq a (+ turn (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +ring_sections)))))
		(times +spoke_pieces (push out (list +part_spoke (station-turned frame a (+ from (* long (n2d (!)))))))))
	(times +arms
		(push out (list +part_arm (station-turned frame (* +double_2pi (/ (n2d (!)) (n2d +arms)))))))
	(times 2
		(push out (list +part_solar (station-turned frame (* +double_pi (n2d (!)))))))
	(times +antennae
		(push out (list +part_antenna (station-turned frame (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +antennae)))))))
	out)

(defun station-painted (mesh)
	; (station-painted mesh) -> double
	;is a part of mesh, (station-meshes), painted gloss white, 1, a spoke's
	;piece, or bare metal, 0, the rest
	(if (= mesh +part_spoke) +double_1 +double_0))

(defun station-meshes ()
	; (station-meshes) -> (floats ...)
	;the parts' meshes, in the order (station-parts) numbers them: the
	;spindle, the hub, a section of the ring, a spoke's piece, a docking arm, a solar
	;wing and an antenna
	(list (station-spindle) (station-hub) (station-section) (station-spoke) (station-arm) (station-solar) (station-antenna)))
