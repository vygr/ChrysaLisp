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
; spindle's top, where the stalk ends, the docking port: a drum, a berth
; on its top for a ship nose on along the axis and four clamps round its
; side, each for a ship nose on out across it, five ships at most.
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
;(station-marks); and its parts, each a mesh of (station-meshes) of
;./station_guns.inc, in the order (station-parts) numbers them, the last
;the outer piece of a spoke armed, every +armed_every spoke's
(enums +station_vert +solid_vert_size
	(enum along d kind))
(enums +part 0
	(enum spindle hub spoke port clamp solar armed))
(defq +armed_every 3)

;the kinds of face, as the station's pixel shader knows them: plain hull,
;the ring's side walls with their windows, deck over deck, a solar wing's
;cells, the dark of a dock's mouth, a gun, painted white, its warning
;stripe down it, its end faces, its lens, black, the bulkhead warning
;livery, gloss red, an engine's plasma, its marks along from 0 at its
;foot to 1 at its tip, white hot there, gloss white, a stripe on red,
;and a ship's name plate, plain hull its name on it, its marks round
;metres up from its middle, ./names.inc
(defq +kind_hull +double_0 +kind_windows +double_1 +kind_solar +double_2 +kind_dock +double_3 +kind_gun +double_4
	+kind_lens +double_5 +kind_red +double_6 +kind_plasma +double_7 +kind_white +double_8 +kind_name (n2d 9))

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

;the bulkhead warning livery's rim round a hatch or a dock's mouth: how far
;proud of it, how long, and how far in from its end
(defq +rim_more (n2d 0.4) +rim_long (n2d 1.2) +rim_in (n2d 0.1))

;the spindle, its radius and half height; the hub, its radius and half
;height; the spokes, one to each section, how wide round and how deep
;along the axis, how many pieces each, and the flange at each piece's
;inner end, how much bigger and how long
(defq +spindle_radius (n2d 45) +spindle_half (n2d 320) +hub_radius (n2d 120) +hub_half (n2d 60)
	+spoke_wide (n2d 20) +spoke_deep (n2d 30) +spoke_pieces 3 +flange_more +double_2 +flange_long +double_4)

;the docking port on the spindle's top: its drum, its radius, half height
;and how far up its middle is; the berth on its top, its radius and how
;tall; the clamps round its side, how many, how far out from it they
;reach, how wide round and deep along the axis, and the pad each ends in,
;how wide and how thick
(defq +port_radius (n2d 70) +port_half (n2d 25) +port_up (n2d 340) +berth_radius (n2d 22) +berth_tall (n2d 14)
	+clamps 4 +clamp_out (n2d 40) +clamp_wide (n2d 12) +clamp_deep (n2d 18) +pad_wide (n2d 30) +pad_thick +double_4)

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

(defun station-rim (s at way radius sides up)
	; (station-rim s at way radius sides up)
	;the bulkhead warning livery round the end at at of a tube, of radius
	;and sides, the way way into it: a red band just in from its end, its
	;ends inside the tube, so a red ring shows round it
	(member-tube s (nums-add at (nums-scale way +rim_in)) (nums-add at (nums-scale way (+ +rim_in +rim_long)))
		(+ radius +rim_more) sides up +kind_red (const station-marks)))

(defun station-spoke-from ()
	; (station-spoke-from) -> (from long)
	;where a spoke starts out from the axis, in the hub, and how long each
	;of its pieces is, to the ring's inner face
	(defq from (- +hub_radius +double_2))
	(list from (/ (- (+ (- +ring_radius +ring_half_deep) +double_2) from) (n2d +spoke_pieces))))

(defun station-spoke-into (s)
	; (station-spoke-into s)
	;a piece of a spoke, out along x from 0 as long as one is, its flange
	;at its inner end, into the solid s
	(defq long (second (station-spoke-from)))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (nums-scale +station_x long)
		+spoke_wide +spoke_deep +station_z +kind_hull (const station-marks))
	(member-box s (const (doubles +double_0 +double_0 +double_0)) (nums-scale +station_x +flange_long)
		(+ +spoke_wide +flange_more +flange_more) (+ +spoke_deep +flange_more +flange_more) +station_z +kind_hull (const station-marks)))

(defun station-spoke ()
	; (station-spoke) -> floats
	;a piece of a spoke, (station-spoke-into)
	(defq s (solid-make))
	(station-spoke-into s)
	(station-solid s))

(defun station-hub ()
	; (station-hub) -> floats
	(defq s (solid-make))
	(member-tube s (nums-scale +station_z (neg +hub_half)) (nums-scale +station_z +hub_half) +hub_radius 24
		+station_y +kind_hull (const station-marks))
	(station-solid s))

(defun station-spindle-into (s)
	; (station-spindle-into s)
	;the spindle, into the solid s
	(member-tube s (nums-scale +station_z (neg +spindle_half)) (nums-scale +station_z +spindle_half) +spindle_radius 16
		+station_y +kind_hull (const station-marks)))

(defun station-spindle ()
	; (station-spindle) -> floats
	(defq s (solid-make))
	(station-spindle-into s)
	(station-solid s))

(defun station-port-into (s)
	; (station-port-into s)
	;the docking port's drum on the spindle's top, eight sided, a corner
	;each eighth round from x, and the berth on its top for a ship nose on
	;along the axis, its mouth rimmed in the bulkhead warning livery, into
	;the solid s, its batteries' tubs ./station_guns.inc's
	(defq top (+ +port_up +port_half))
	(member-tube s (nums-scale +station_z (- +port_up +port_half)) (nums-scale +station_z top) +port_radius 8
		+station_y +kind_hull (const station-marks))
	(member-tube s (nums-scale +station_z (- top +double_2)) (nums-scale +station_z (+ top +berth_tall)) +berth_radius 8
		+station_y +kind_dock (const station-marks))
	(station-rim s (nums-scale +station_z (+ top +berth_tall)) (nums-scale +station_z +double_-1) +berth_radius 8 +station_y))

(defun station-clamp-into (s way)
	; (station-clamp-into s way)
	;a clamp of the docking port, out its way, a unit across the axis, from
	;its drum's side, and the pad at its end a ship docks nose on to, the
	;bulkhead warning livery round it, a red band just in from its face,
	;as (station-rim), into the solid s
	(defq at (nums-scale +station_z +port_up) end (+ +port_radius +clamp_out))
	(member-box s (nums-add at (nums-scale way (- +port_radius +double_2))) (nums-add at (nums-scale way end))
		+clamp_wide +clamp_deep +station_z +kind_hull (const station-marks))
	(member-box s (nums-add at (nums-scale way (- end +pad_thick))) (nums-add at (nums-scale way end))
		+pad_wide (* +clamp_deep +double_2) +station_z +kind_dock (const station-marks))
	(member-box s (nums-add at (nums-scale way (- end +rim_in +rim_long))) (nums-add at (nums-scale way (- end +rim_in)))
		(+ +pad_wide (* +rim_more +double_2)) (+ (* +clamp_deep +double_2) (* +rim_more +double_2)) +station_z +kind_red (const station-marks)))

(defun station-clamp ()
	; (station-clamp) -> floats
	;a clamp of the docking port, out along x, (station-clamp-into)
	(defq s (solid-make))
	(station-clamp-into s +station_x)
	(station-solid s))

(defun station-solar ()
	; (station-solar) -> floats
	;a solar wing, out along x over the ring, its mast from the spindle
	(defq s (solid-make) at (nums-scale +station_z +solar_up))
	(member-box s (nums-add at (nums-scale +station_x (- +spindle_radius +double_2))) (nums-add at (nums-scale +station_x +solar_from))
		+mast_wide +mast_wide +station_z +kind_hull (const station-marks))
	(member-box s (nums-add at (nums-scale +station_x +solar_from)) (nums-add at (nums-scale +station_x +solar_to))
		+solar_wide +solar_thin +station_z +kind_solar (const station-marks))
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

(defun station-wing-turn (sun a)
	; (station-wing-turn sun a) -> (c s)
	;the cosine and sine of how far the solar wing turned a about the axis
	;is turned about its mast, to face the sun, a way in the station's
	;frame, as near as it can: its cells' face, the axis's way unturned,
	;turned to the sun's way square to the mast
	(bind '(x y z) sun)
	(defq along (- (* y (cos a)) (* x (sin a))) far (sqrt (+ (* along along) (* z z))))
	(if (< far (const (n2d 0.001))) (list +double_1 +double_0) (list (/ z far) (/ (neg along) far))))

(defun station-wing (frame a sun)
	; (station-wing frame a sun) -> mat4
	;a solar wing's model: turned a about the station's axis and about its
	;mast, (station-wing-turn), sun the sun's way in the world
	(bind '(x y z) frame)
	(bind '(c s) (station-wing-turn (doubles (nums-dot sun x) (nums-dot sun y) (nums-dot sun z)) a))
	(defq ca (cos a) sa (sin a) tx (nums-add (nums-scale x ca) (nums-scale y sa))
		ty (nums-sub (nums-scale y ca) (nums-scale x sa)))
	(mat4x4-axes tx (nums-add (nums-scale ty c) (nums-scale z s)) (nums-sub (nums-scale z c) (nums-scale ty s))
		(nums-scale (nums-add (nums-scale z (- +double_1 c)) (nums-scale ty s)) +solar_up)))

(defun station-parts (frame seconds &optional sun)
	; (station-parts frame seconds [sun]) -> ((mesh model) ...)
	;every part as it stands at a time, its mesh's number of
	;(station-meshes) and its model: the ring, its spokes' pieces and hub turned as
	;far as the time has turned them, the solar wings to the sun's way in
	;the world if given, the rest fixed
	(defq turn (* seconds +ring_turn) out (list (list +part_spindle (station-turned frame +double_0)) (list +part_hub (station-turned frame turn))))
	;a spoke to the middle of each section, its pieces end to end, the
	;outer piece of every +armed_every spoke armed
	(bind '(from long) (station-spoke-from))
	(times +ring_sections
		(defq a (+ turn (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +ring_sections)))) armed (= (% (!) +armed_every) 0))
		(times +spoke_pieces (push out (list (if (and armed (= (!) (dec +spoke_pieces))) +part_armed +part_spoke)
			(station-turned frame a (+ from (* long (n2d (!)))))))))
	(push out (list +part_port (station-turned frame +double_0)))
	;the clamps between the solar wings
	(times +clamps
		(push out (list +part_clamp (station-turned frame (* +double_2pi (/ (+ (n2d (!)) +double_1/2) (n2d +clamps)))))))
	(times 2
		(defq a (* +double_pi (n2d (!))))
		(push out (list +part_solar (if sun (station-wing frame a sun) (station-turned frame a)))))
	out)

(defun station-painted (mesh)
	; (station-painted mesh) -> 0 | 1
	;is a part of mesh, (station-meshes), painted gloss white, 1, a spoke's
	;piece, armed or not, or bare metal, 0, the rest
	(if (or (= mesh +part_spoke) (= mesh +part_armed)) 1 0))
