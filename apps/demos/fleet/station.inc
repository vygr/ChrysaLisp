;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the orbital station, its parts: each a mesh of its own, drawn as
; many times as it stands, so any one of them may later be hidden, broken
; and its pieces thrown. In the station's own frame, its axis z the way up
; the stalk, away from the planet, its middle at 0.
;
; The spindle round the stalk, fixed; on it the hub, turning, and from the
; hub a spoke out to each of the ring's 24 sections, each spoke three
; pieces flanged where they join, so it breaks into them; the sections,
; ./section.inc's, turning with the hub for a 1 g at the rim. Over the ring two solar wings, each
; turned about its mast to face the sun as near as it can, and on the
; spindle's top, where the stalk ends, the docks, ./dock.inc: a berth
; for a ship nose on along the axis and four clamps, each for a ship nose
; on out across it, five ships at most. Where there is a stalk, at the
; spindle's foot, open below, the bay its elevator's cars come in by,
; ./lift.inc, a mouth for each of its three tracks. Where there is none,
; the spindle and the hub are vessels, ./core.inc, and may be broken.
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
;(station-marks); and its parts, each a mesh of (station-meshes),
;in the order (station-parts) numbers them; and of its
;spokes, vessels of their own, ./spoke.inc, every which one is armed
(enums +station_vert +solid_vert_size
	(enum along d kind))
(enums +part 0
	(enum spindle hub bay))
(defq +armed_every 3)

;the kinds of face, as the station's pixel shader knows them: plain hull,
;the ring's side walls with their windows, deck over deck, a solar wing's
;cells, the dark of a dock's mouth, a gun, painted white, its warning
;stripe down it, its end faces, its lens, black, the bulkhead warning
;livery, gloss red, an engine's plasma, its marks along from 0 at its
;foot to 1 at its tip, white hot there, a strip of light and white walls
;lit by such, as inside a hull, gloss white, a stripe on red,
;and a ship's name plate, plain hull its name on it, its marks round
;metres up from its middle, ./names.inc
(defq +kind_hull +double_0 +kind_windows +double_1 +kind_solar +double_2 +kind_dock +double_3 +kind_gun +double_4
	+kind_strip (n2d 11) +kind_room (n2d 12) +kind_lens +double_5 +kind_red +double_6 +kind_plasma +double_7 +kind_white +double_8 +kind_name (n2d 9))

;the ring: its radius to its section's middle, metres, its sections, the
;section's half width along the axis and half
;depth out, its corners' chamfer, and the bulkhead collar at each joint,
;how much bigger and how long; how fast it turns, radians a second, for
;a 1 g at its rim
(defq +ring_radius (n2d 800) +ring_sections 24 +ring_half_wide (n2d 40) +ring_half_deep (n2d 25)
	+ring_chamfer (n2d 8) +collar_more (n2d 3) +collar_long (n2d 5) +ring_turn (n2d 0.1107))

;a hull panel round, metres, ./station_lit.shader's hull_panel's, each
;face of plain hull laid from a whole one, so the panels' seams are where
;the wreck of a section of the ring is cut, ./section.inc
(defq +hull_round +double_4)

;the spindle, its radius and half height; the hub, its radius and half
;height; the spokes, one to each section, how wide round and how deep
;along the axis, how many sections each, and how much bigger the flange
;at each end of one is
(defq +spindle_radius (n2d 45) +spindle_half (n2d 320) +hub_radius (n2d 120) +hub_half (n2d 60)
	+spoke_wide (n2d 20) +spoke_deep (n2d 30) +spoke_pieces 3 +flange_more +double_2)

;the docks round the spindle's top, ./dock.inc: how far out the corners
;of the eight sides of them are, half as high as they are and how far up
;their middle is, the top of the spindle there; the berth on that, its
;radius and how tall; the clamps, how many and how far out from the
;corners they reach
(defq +port_radius (n2d 70) +port_half (n2d 25) +port_up (n2d 340) +core_top (+ +port_up +port_half) +berth_radius (n2d 22) +berth_tall (n2d 14)
	+clamps 4 +clamp_out (n2d 40))

;the bay at the spindle's foot: how far down it hangs, how much of it is
;up round the spindle, how thick its wall is, that clear of the cars; how
;many sides it has, the spindle's; the piers between its mouths, how wide,
;and from how far out, the stalk's; and how wide a strip of light is, and
;the red lip round the foot of it all high
(defq +bay_deep (n2d 30) +bay_lap +double_8 +bay_thick +double_2 +bay_in (n2d 43.8) +bay_sides 16
	+pier_wide +double_5 +pier_from (n2d 18) +bay_strip (n2d 0.8) +bay_lip +double_2)

;the solar wings: how far up, where each starts and ends out from the
;axis, how wide and how thin, and their masts' width
(defq +solar_up (n2d 250) +solar_from (n2d 120) +solar_to (n2d 560) +solar_wide (n2d 140) +solar_thin +double_2
	+mast_wide (n2d 14))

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
	;way across that, plain hull, never ports run into strips, or a gun's,
	;its lens, or what is painted red, red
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
				(defq kind (elem-get corner +station_vert_kind))
				(elem-set corner +station_vert_kind (cond ((= kind +kind_gun) +kind_lens) ((or (= kind +kind_red) (= kind +kind_white)) kind)
					(+kind_hull))))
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

(defun station-spoke-from ()
	; (station-spoke-from) -> (from long)
	;where a spoke starts out from the axis, in the hub, and how long each
	;of its sections is, to the ring's inner face
	(defq from (- +hub_radius +double_2))
	(list from (/ (- (+ (- +ring_radius +ring_half_deep) +double_2) from) (n2d +spoke_pieces))))

(defun station-hub ()
	; (station-hub) -> floats
	(defq s (solid-make))
	(member-tube s (nums-scale +station_z (neg +hub_half)) (nums-scale +station_z +hub_half) +hub_radius 24
		+station_y +kind_hull (const station-marks))
	(station-solid s))

(defun station-spindle ()
	; (station-spindle) -> floats
	;the spindle, up through the middle of the docks, their core
	(defq s (solid-make))
	(member-tube s (nums-scale +station_z (neg +spindle_half)) (nums-scale +station_z +core_top) +spindle_radius 16
		+station_y +kind_hull (const station-marks))
	(station-solid s))

(defun bay-ways (n half)
	; (bay-ways n half) -> ((a out) ...)
	;so many ways out from the axis, evenly round it, the first at half of
	;the way between two or not
	(map! (lambda ()
			(defq a (/ (* +double_2pi (+ (n2d (!)) half)) (n2d n)))
			(list a (doubles (cos a) (sin a) +double_0)))
		'() 0 n))

(defun bay-wide ()
	; (bay-wide) -> double
	;how wide a side of its wall is, its outer faces edge to edge
	(defq a (/ +double_pi (n2d +bay_sides)))
	(/ (* +double_2 (+ +bay_in +bay_thick) (sin a)) (cos a)))

(defun station-bay ()
	; (station-bay) -> floats
	;the elevator's bay: a wall round it, plain hull outside and lit white
	;inside, a strip of light down each side of that; a pier in from it to
	;the stalk either side of each track, lit the same; a red lip round the
	;foot of it all, the wall and the piers ending inside it, so no two of
	;their faces are in one plane; and over each track, on the spindle's
	;foot, the dark of a dock's mouth, its rim lit
	(defq s (solid-make) foot (neg (+ +spindle_half +bay_deep)) end (+ foot (* +bay_lip +double_1/2)) wide (bay-wide) mid (+ +bay_in (* +bay_thick +double_1/2))
		up_to (- +bay_lap +spindle_half) strip_from (+ foot +bay_lip +double_1) strip_to (- (neg +spindle_half) +double_1)
		at (lambda (out r z &optional across) (nums-add (nums-add (nums-scale out r) (nums-scale +station_z z))
			(if across (nums-scale (doubles (neg (second out)) (first out) +double_0) across) (const (doubles +double_0 +double_0 +double_0)))))
		bar (lambda (out r low high wide deep kind &optional across)
			(member-box s (at out r low across) (at out r high across) wide deep out kind (const station-marks))))
	(each (lambda ((& out))
			(defq hw (* wide +double_1/2) hd (* +bay_thick +double_1/2)
				section (station-round (list (list hw (neg hd) +kind_hull) (list (neg hw) (neg hd) +kind_hull) (list (neg hw) hd +kind_room) (list hw hd +kind_hull))))
			(sweep-along s (member-spine (at out mid end) (at out mid up_to) out) 0 1 (lambda (i) section) (const station-marks))
			(bar out mid foot (+ foot +bay_lip) (+ wide +double_1/2) (+ +bay_thick +double_1) +kind_red)
			(bar out +bay_in strip_from strip_to +bay_strip +double_1/2 +kind_strip))
		(bay-ways +bay_sides +double_1/2))
	(each (lambda ((& out))
			(defq long (- +bay_in +pier_from) mid (* (+ +bay_in +pier_from) +double_1/2))
			(bar out mid end (neg +spindle_half) +pier_wide long +kind_room)
			(bar out mid foot (+ foot +bay_lip) (+ +pier_wide +double_1) (+ long +double_1/2) +kind_red)
			(each (# (bar out mid strip_from strip_to +double_1/2 (* +bay_strip +double_2) +kind_strip %0))
				(list (* +pier_wide +double_1/2) (* +pier_wide +double_-1/2))))
		(bay-ways 3 +double_0))
	(each (lambda ((& out))
			(defq z (- (neg +spindle_half) +double_1/10))
			(member-box s (at out (const (n2d 29.5)) z (const (n2d -20))) (at out (const (n2d 29.5)) z (const (n2d 20))) (const (n2d 19)) +double_1/2
				(nums-scale +station_z +double_-1) +kind_dock (const station-marks)))
		(bay-ways 3 +double_1/2))
	(station-solid s))

(defun bay-walls ()
	; (bay-walls) -> ((centre turn box) ...)
	;the bay's wall and its piers as boxes, as (drum-walls) gives a drum's
	(defq high (* +bay_deep +double_1/2) z (nums-scale +station_z (neg (+ +spindle_half high)))
		walls (lambda (ways from to wide)
			(map (lambda ((a out)) (list (nums-add (nums-scale out (* (+ from to) +double_1/2)) z) (quat-axis-angle +station_z a)
				(list :box (* (- to from) +double_1/2) (* wide +double_1/2) high))) ways)))
	(cat (walls (bay-ways +bay_sides +double_1/2) +bay_in (+ +bay_in +bay_thick) (bay-wide))
		(walls (bay-ways 3 +double_0) +pier_from +bay_in +pier_wide)))

(defun station-meshes ()
	; (station-meshes) -> (floats ...)
	;the parts' meshes, in the order (station-parts) numbers them
	(list (station-spindle) (station-hub) (station-bay)))

(defun station-throws (at vel size axis)
	; (station-throws at vel size axis) -> vel
	;what flies at a place, so big, at the spindle or the hub, which a hole
	;does not go through: its velocity thrown back off their side if it goes
	;in, else as it was; axis the way of the station's z. The stalk below
	;them is exotic matter, no mass to it: it goes by as if that is not there
	(defq up (nums-dot at axis) out (nums-sub at (nums-scale axis up)) far (vec-length out)
		wide (+ size (if (< (abs up) (+ +hub_half size)) +hub_radius +spindle_radius)))
	(if (and (< (- (neg +spindle_half) size) up +core_top) (< +double_0 far wide) (< (defq in (/ (nums-dot vel out) far)) +double_0))
		(nums-sub vel (nums-scale out (/ (* +double_2 in) far)))
		vel))

(defun station-turned (frame a &optional out)
	; (station-turned frame a [out]) -> mat4
	;the station's frame, (x y z) the ways of its axes in the world, turned
	;about its axis by a, at its middle the world's start, or out along
	;its turned x so far
	(bind '(x y z) frame)
	(defq c (cos a) s (sin a) tx (nums-add (nums-scale x c) (nums-scale y s)))
	(mat4x4-axes tx (nums-sub (nums-scale y c) (nums-scale x s)) z
		(if out (nums-scale tx out) (const (doubles +double_0 +double_0 +double_0)))))

(defun station-wing-turn (sun a)
	; (station-wing-turn sun a) -> (c s)
	;the cosine and sine of how far the solar wing turned a about the axis
	;is turned about its mast, to face the sun, a way in the station's
	;frame, as near as it can: its cells' face, the axis's way unturned,
	;turned to the sun's way square to the mast
	(bind '(x y z) sun)
	(defq along (- (* y (cos a)) (* x (sin a))) far (sqrt (+ (* along along) (* z z))))
	(if (< far (const (n2d 0.001))) (list +double_1 +double_0) (list (/ z far) (/ (neg along) far))))

(defun station-parts (frame seconds &optional stalk)
	; (station-parts frame seconds [stalk]) -> ((mesh model) ...)
	;every part as it stands at a time, its mesh's number of
	;(station-meshes) and its model: the hub turned as far as the time has
	;turned it, the rest fixed; none with no stalk, its core all vessels
	;then, ./core.inc
	(if stalk (list (list +part_spindle (defq still (station-turned frame +double_0)))
			(list +part_hub (station-turned frame (* seconds +ring_turn))) (list +part_bay still))
		'()))
