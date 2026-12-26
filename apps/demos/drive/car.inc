;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive, a car: a racer of the F1 kind with no one in it, so no cockpit,
; the body closed over where one would be, a canopy of dark glass, an
; airbox behind it and a fin back to the rear wing. Its body and its wheels are meshes
; made here, as car_vertex.shader wants them: a vertex where it is, its
; normal and which part it is of, car_lit.shader, in metres, x forward, y
; up, z to its right, the ground at y 0, a bare solid of lib/mesh/solid.inc.
; The body is a smooth skin over cross sections down its length, the
; sidepods two more and the airbox one, the floor a slab, the wings
; plates of their thickness, the front one's swept back, the wishbones
; rods, lib/mesh/member.inc. What is small, its mirrors, vanes and
; louvres, is on its two finer levels only. A wheel is its tyre, a
; profile turned round its axle, z, its outer face to +z, and an alloy
; in it of spokes. A car is an instance of the body and four of a wheel,
; each placed by its car, (car-wheels), so it turns and steers of its
; own, and each mesh at three levels, the finest near, each vertex with
; its place and normal on the level coarser, lib/mesh/morph.inc, so one
; becomes the next as it goes further off and none pops.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/curve.inc")
(import "lib/gpu/vp.inc")
(import "lib/mesh/morph.inc")
(import "lib/mesh/solid.inc")
(import "lib/mesh/member.inc")

;the parts of a car, each of its own look, car_lit.shader: its paint, its
;second colour, carbon, the rubber of the tyres, the alloy of the wheels,
;a dark inside, the lights at the back, the canopy's glass and the band
;round a tyre
(enums +part 0
	(enum paint accent carbon rubber alloy dark lamp glass band))

;module
(env-push)

;where the wheels are and how big: the front and rear axles along x, how
;far out each side the middle of a front and of a rear wheel is, how far
;across a wheel is, half, and how wide a front and a rear tyre
(defq +axle_front (n2d 1.8) +axle_rear (n2d -1.8) +track_front (n2d 0.8) +track_rear (n2d 0.78)
	+wheel_r (n2d 0.36) +tyre_front (n2d 0.3) +tyre_rear (n2d 0.4))

;each level, finest first: how many corners round a cross section, how
;many cross sections to each span between two keys, how many round a
;wheel, how many spokes, 0 a disc, and are the wishbones there
(enums +car_level 0
	(enum m sub segs spokes rods))
(defq +car_levels ''((32 4 36 10 :t) (18 2 20 10 :t) (10 1 12 0 :nil)))

;the body's cross sections, nose to tail: where along, how wide each side,
;its bottom and its top; how round its top half is and how flat its
;bottom, powers of a superellipse; and back from where its nose is its
;second colour
(defq +body_keys ''(
		(2.62 0.05 0.17 0.24) (2.40 0.09 0.15 0.31) (2.10 0.13 0.13 0.38)
		(1.70 0.17 0.11 0.46) (1.25 0.22 0.09 0.55) (0.80 0.29 0.07 0.66)
		(0.35 0.36 0.06 0.78) (-0.10 0.38 0.06 0.88) (-0.55 0.35 0.06 0.90)
		(-1.00 0.29 0.07 0.80) (-1.45 0.21 0.09 0.66) (-1.85 0.15 0.12 0.54)
		(-2.15 0.11 0.15 0.46) (-2.30 0.08 0.18 0.40))
	+body_top (n2d 2.6) +body_bottom (n2d 6) +nose_accent (n2d 2.25)
	;the canopy, from where to where along it and how far a normal points
	;up where it is glass; and the stripe of its second colour
	;down the middle of the rest, how far across one points at its edge
	+glass_back (n2d -0.2) +glass_front (n2d 0.82) +glass_up (n2d 0.375) +stripe +double_1/4)

;the airbox behind the canopy, front to back, as the body's: its mouth
;dark; and the exhaust, its ends, how far across and its middle's height
(defq +air_keys ''(
		(-0.26 0.10 0.80 1.02) (-0.55 0.11 0.78 1.03) (-1.00 0.085 0.70 0.98)
		(-1.55 0.045 0.60 0.86) (-2.00 0.015 0.50 0.72))
	+air_round (n2d 3) +exhaust ''((-2.10 0.05 0.27 0.37) (-2.44 0.045 0.275 0.365)) +exhaust_sides 8)

;the sidepods' cross sections, front to back: where along, their inner
;and outer sides, their bottom and top, and how round their top half is
(defq +pod_keys ''(
		(1.05 0.26 0.70 0.16 0.50) (0.70 0.26 0.80 0.08 0.58) (0.20 0.26 0.80 0.07 0.56)
		(-0.40 0.26 0.74 0.07 0.50) (-0.95 0.24 0.60 0.08 0.42) (-1.45 0.20 0.38 0.12 0.32))
	+pod_top (n2d 3.5)
	;the band of its second colour along its shoulder, how far up a normal
	;points at its lower edge and its upper
	+pod_band_low +double_1/4 +pod_band_high (n2d 0.675))

;the floor's outline, x and z, its underside and its top, and the
;diffuser up from its back
(defq +floor_outline ''((1.45 0.28) (1.05 0.62) (0.75 0.86) (-1.45 0.86) (-1.75 0.62)
		(-1.75 -0.62) (-1.45 -0.86) (0.75 -0.86) (1.05 -0.62) (1.45 -0.28))
	+floor_under (n2d 0.03) +floor_top (n2d 0.05))

;the plates, of the wings and the diffuser: the front edge, x and y, the
;back edge, how far out each side, how thick and of what part. The rear
;wing's main plane and its flap, each of two that bend it up, and the beam
;wing under them, and the diffuser up from the back of the floor
(defq +car_plates ''(
		(-2.18 0.815 -2.36 0.805 0.51 0.03 :carbon) (-2.35 0.805 -2.54 0.85 0.51 0.025 :carbon)
		(-2.48 0.865 -2.60 0.925 0.51 0.02 :accent) (-2.59 0.92 -2.69 1.0 0.51 0.018 :accent)
		(-2.18 0.40 -2.42 0.44 0.40 0.02 :carbon) (-1.55 0.05 -2.25 0.25 0.55 0.02 :carbon)))

;the front wing's vanes, each side one: its front and back edges, x and y,
;at its inner end and at its outer, how far across those are, how thick
;and of what part. The main plane and three flaps, swept back and up;
;the first two at every level
(defq +car_vanes ''(
		(2.86 0.07 2.58 0.085 2.74 0.06 2.46 0.085 0.0 0.97 0.025 :accent)
		(2.50 0.165 2.36 0.225 2.42 0.18 2.29 0.255 0.1 0.97 0.016 :paint)
		(2.62 0.105 2.46 0.165 2.52 0.10 2.38 0.17 0.1 0.97 0.016 :carbon)
		(2.39 0.225 2.29 0.27 2.33 0.26 2.25 0.32 0.16 0.97 0.014 :accent))
	+vanes_far 2)

;the sheets, outlines in x and y, convex: where across, how thick and of
;what part. The front wing's endplates and the pylons the nose sits on,
;the rear wing's endplates and the neck that holds it, and the fin
(defq +car_sheets ''(
		(((2.80 0.04) (2.80 0.14) (2.60 0.26) (2.30 0.35) (2.25 0.31) (2.25 0.04)) 0.98 0.015 :paint)
		(((2.80 0.04) (2.80 0.14) (2.60 0.26) (2.30 0.35) (2.25 0.31) (2.25 0.04)) -0.98 0.015 :paint)
		(((2.52 0.08) (2.52 0.17) (2.36 0.17) (2.36 0.08)) 0.08 0.02 :carbon)
		(((2.52 0.08) (2.52 0.17) (2.36 0.17) (2.36 0.08)) -0.08 0.02 :carbon)
		(((-2.12 0.30) (-2.12 0.92) (-2.30 1.00) (-2.66 1.00) (-2.72 0.92) (-2.72 0.40) (-2.50 0.30)) 0.52 0.02 :paint)
		(((-2.12 0.30) (-2.12 0.92) (-2.30 1.00) (-2.66 1.00) (-2.72 0.92) (-2.72 0.40) (-2.50 0.30)) -0.52 0.02 :paint)
		(((-2.22 0.42) (-2.30 0.80) (-2.42 0.80) (-2.34 0.42)) 0.0 0.03 :carbon)
		(((-0.95 0.95) (-2.12 1.00) (-2.16 0.60) (-1.30 0.70)) 0.0 0.015 :accent))
	;and on the finer levels, a vane either side ahead of the sidepods
	+car_sheets_near ''(
		(((1.36 0.08) (1.24 0.36) (1.08 0.44) (1.04 0.08)) 0.52 0.014 :carbon)
		(((1.36 0.08) (1.24 0.36) (1.08 0.44) (1.04 0.08)) -0.52 0.014 :carbon)))

;the boxes, square to the car: their middle, how far they reach each way,
;and of what part. The diffuser's strakes and the light at the back; and
;on the finer levels the strips of light down the rear wing's endplates,
;the mirrors, the camera on the airbox, what lifts the rear wing's flap and
;the louvres in the sidepods; and the mirrors' stalks, rods, each end
(defq +car_boxes ''(
		(-1.92 0.15 -0.3 0.3 0.1 0.008 :carbon) (-1.92 0.15 0.0 0.3 0.1 0.008 :carbon)
		(-1.92 0.15 0.3 0.3 0.1 0.008 :carbon) (-2.33 0.215 0.0 0.02 0.03 0.07 :lamp))
	+car_boxes_near ''(
		(-2.722 0.70 0.52 0.006 0.16 0.014 :lamp) (-2.722 0.70 -0.52 0.006 0.16 0.014 :lamp)
		(0.56 0.74 0.47 0.035 0.032 0.075 :paint) (0.56 0.74 -0.47 0.035 0.032 0.075 :paint)
		(0.524 0.74 0.47 0.002 0.025 0.066 :glass) (0.524 0.74 -0.47 0.002 0.025 0.066 :glass)
		(-0.46 1.05 0.0 0.05 0.022 0.085 :accent) (-2.45 0.90 0.0 0.1 0.022 0.02 :carbon)
		(0.02 0.56 0.52 0.018 0.012 0.13 :dark) (0.02 0.56 -0.52 0.018 0.012 0.13 :dark)
		(-0.12 0.545 0.51 0.018 0.012 0.12 :dark) (-0.12 0.545 -0.51 0.018 0.012 0.12 :dark)
		(-0.26 0.527 0.50 0.018 0.012 0.11 :dark) (-0.26 0.527 -0.50 0.018 0.012 0.11 :dark))
	+car_rods_near ''((0.56 0.62 0.26 0.56 0.73 0.42) (0.56 0.62 -0.26 0.56 0.73 -0.42)))

;a wishbone: how thick, how far in from the wheel's middle its outer end
;is, how far fore and aft its two legs reach, how high a lower one is in
;and out and an upper one, and its push rod, how far forward and how high
;it reaches in; each inner end on the body where it is, (car-mount), as
;near its height as the body there reaches, so far inside its top and
;bottom and so far into its side, of its half width; and how far down a
;normal of the body points for it to be of its underside
(defq +rod (n2d 0.016) +bone_short (n2d 0.13) +bone_spread (n2d 0.28)
	+bone_low (n2d 0.17) +bone_low_out +double_1/5 +bone_high (n2d 0.42) +bone_high_out (n2d 0.4)
	+push_fore +double_1/10 +push_top (n2d 0.52) +mount_in (n2d 0.03) +mount_sink (n2d 0.85)
	+under (n2d -0.55))

;a tyre's profile, round from inside to out: how far from the axle and
;how far across from its middle, of the half of its width, less a
;fraction of a metre, so its shoulders are as round on a wide one; the
;rim it sits on, the alloy's lip and barrel, its hub and its spokes
(defq +tyre_profile ''((0.235 -1.0 0.0) (0.30 -1.0 0.0) (0.33 -1.0 0.006) (0.35 -1.0 0.022)
		(0.36 -1.0 0.05) (0.36 1.0 -0.05) (0.35 1.0 -0.022) (0.33 1.0 -0.006) (0.30 1.0 0.0) (0.235 1.0 0.0))
	+rim_r (n2d 0.235) +lip_r (n2d 0.215) +lip_in (n2d 0.012) +barrel_in (n2d 0.08) +hub_r (n2d 0.055)
	+spoke_in (n2d 0.04) +spoke_wide (n2d 0.016) +spoke_deep (n2d 0.01) +back_in (n2d 0.06)
	;how far the hub stands out of the spokes, of their depth
	+hub_out (n2d 1.5)
	;which of the profile's spans is the coloured band; the brake's disc
	;behind the spokes, and the nut in the hub, how many sides it has and
	;how far it stands out; and how far round each way a spoke's inner and
	;outer ends are from the middle of its pair, of the way to the next
	+band_span 7 +brake_r (n2d 0.165) +brake_in (n2d 0.055) +nut_r (n2d 0.024) +nut_sides 6
	+nut_out (n2d 0.008) +pair_in (n2d 0.16) +pair_out (n2d 0.27))

;what each part's vertices carry after their normals, its number
(defq +p_paint (doubles (n2d +part_paint)) +p_accent (doubles (n2d +part_accent)) +p_carbon (doubles (n2d +part_carbon))
	+p_rubber (doubles (n2d +part_rubber)) +p_alloy (doubles (n2d +part_alloy)) +p_dark (doubles (n2d +part_dark))
	+p_lamp (doubles (n2d +part_lamp)) +p_glass (doubles (n2d +part_glass)) +p_band (doubles (n2d +part_band)))

(defun car-drawn (along d kind)
	; (car-drawn along d kind) -> doubles
	;what a member is drawn with, lib/mesh/member.inc: its kind is its part
	kind)

(defun car-box (s x y z hx hy hz part)
	; (car-box s x y z hx hy hz part)
	;a box square to the car, its middle and how far it reaches each way
	(member-box s (doubles (- x hx) y z) (doubles (+ x hx) y z) (* hz +double_2) (* hy +double_2)
		(const (doubles +double_0 +double_1 +double_0)) part (const car-drawn)))

(defun car-plate (s x0 y0 x1 y1 half thick part)
	; (car-plate s x0 y0 x1 y1 half thick part)
	;a plate of a wing, from its front edge x0 y0 to its back edge x1 y1,
	;so far out each side, so thick
	(member-box s (doubles x0 y0 +double_0) (doubles x1 y1 +double_0) (* half +double_2) thick
		(const (doubles +double_0 +double_1 +double_0)) part (const car-drawn)))

(defun car-rod (s a b part)
	; (car-rod s a b part)
	;a rod from a to b, +rod thick either way, a side of it square to the
	;height, or of one that stands, to the length of the car
	(defq way (nums-sub b a) up (if (> (abs (second way)) (* (vec-length way) +double_1/2))
		(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0))))
	(member-box s a b (const (* +rod +double_2)) (const (* +rod +double_2)) up part (const car-drawn)))

(defun car-vane (s ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
	; (car-vane s ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
	;a plate of a swept wing, its front edge ax0 ay0 and its back ax1 ay1 at
	;za across, and bx0 by0 and bx1 by1 at zb, so thick
	(defq h (* thick +double_1/2)
		end (lambda (x0 y0 x1 y1 z) (list (doubles x0 (- y0 h) z) (doubles x0 (+ y0 h) z) (doubles x1 (+ y1 h) z) (doubles x1 (- y1 h) z))))
	(solid-loft s (list (end ax0 ay0 ax1 ay1 za) (end bx0 by0 bx1 by1 zb)) part))

(defun car-sheet (s outline z thick part)
	; (car-sheet s outline z thick part)
	;a sheet of an outline in x and y, convex, at z, so thick
	(solid-loft s (map (lambda (side) (map (lambda ((x y)) (doubles (n2d x) (n2d y) (+ z (* side thick)))) outline))
		(list +double_1/2 +double_-1/2)) part))

(defun car-slab (s outline y0 y1 part)
	; (car-slab s outline y0 y1 part)
	;a slab of an outline in x and z, convex, from y0 up to y1
	(solid-loft s (map (lambda (y) (map (lambda ((x z)) (doubles (n2d x) y (n2d z))) outline)) (list y1 y0)) part))

(defun car-ring (many along wide low high top bottom &optional side)
	; (car-ring many along wide low high top bottom [side]) -> (place ...)
	;a cross section of the car, (solid-oval), so far along x
	(solid-oval many (lambda (x h along) (doubles along h x)) along wide low high top bottom side))

(defun car-body-at (x)
	; (car-body-at x) -> (w y0 y1)
	;the body's cross section at x, its half width, bottom and top, on the
	;curve through its keys, the nose's or the tail's past them
	(defq keys (curve-through +body_keys 8) i (some (# (if (<= (first %0) x) (!))) keys)
		k (cond
			((not i) (last keys))
			((= i 0) (first keys))
			(:t (defq a (elem-get keys (dec i)) b (elem-get keys i))
				(nums-add a (nums-scale (nums-sub b a) (/ (- (first a) x) (- (first a) (first b))))))))
	(bind '(at w y0 y1) k)
	(list w y0 y1))

(defun car-mount (x y s)
	; (car-mount x y s) -> doubles
	;where a rod's inner end meets the body at x, on its side s, 1 or -1: as
	;near the height y as the body there reaches, +mount_in inside its top
	;and bottom, on its surface at that height as (car-ring) makes it, and
	;+mount_sink of the way out to it, so it is seen to go in
	(bind '(w y0 y1) (car-body-at x))
	(setq y (max (+ y0 +mount_in) (min (- y1 +mount_in) y)))
	(defq yc (* (+ y0 y1) +double_1/2) h (* (- y1 y0) +double_1/2) n (if (>= y yc) +body_top +body_bottom))
	(doubles x y (* s +mount_sink w (pow (- +double_1 (pow (abs (/ (- y yc) h)) n)) (recip n)))))

(defun car-wishbones (s x track)
	; (car-wishbones s x track)
	;an axle's wishbones, each side a lower and an upper, two rods each from
	;the body to the upright, and a push rod, each inner end on the body
	;where it is, (car-mount)
	(each (lambda (side)
			(defq zo (* side (- track +bone_short)))
			(each (lambda ((yi yo))
					(defq o (doubles x yo zo))
					(car-rod s (car-mount (+ x +bone_spread) yi side) o +p_carbon)
					(car-rod s (car-mount (- x +bone_spread) yi side) o +p_carbon))
				(list (list +bone_low +bone_low_out) (list +bone_high +bone_high_out)))
			(car-rod s (doubles x +bone_low_out zo) (car-mount (+ x +push_fore) +push_top side) +p_carbon))
		(list +double_1 +double_-1)))

(defun car-floats (s)
	; (car-floats s) -> str
	;a solid as the shaders want it
	(shader-verts-str (nums-convert (solid-verts s) (floats))))

(defun car-part (part)
	; (car-part part) -> doubles
	;what a part's vertices carry, of its name in a table
	(case part (:paint +p_paint) (:accent +p_accent) (:carbon +p_carbon) (:lamp +p_lamp) (:glass +p_glass) (:t +p_dark)))

(defun car-body-verts (level)
	; (car-body-verts level) -> str
	;the body's mesh at a level, as the shaders want it
	(enum-bind +car_level (elem-get +car_levels level) m sub rods)
	(defq s (solid-make :t))
	;the body, its underside carbon, its canopy glass, and its nose and a
	;stripe down its middle its second colour
	(solid-skin s (map (lambda ((x w y0 y1)) (car-ring m x w y0 y1 +body_top +body_bottom)) (curve-through +body_keys sub))
		(lambda (nrm (x &ignore)) (cond
			((< (second nrm) +under) +p_carbon)
			((> x +nose_accent) +p_accent)
			((and (> x +glass_back) (< x +glass_front) (> (second nrm) +glass_up)) +p_glass)
			((and (> (second nrm) +double_1/2) (< (abs (third nrm)) +stripe)) +p_accent)
			(+p_paint)))
		+p_accent +p_carbon)
	;the sidepods, dark in their mouths, a band of the second colour along
	;their shoulders, in fewer cross sections than the body, straighter
	(each (lambda (side)
			(solid-skin s (map (lambda ((x zi zo y0 y1))
					(car-ring m x (* (- zo zi) +double_1/2) y0 y1 +pod_top +body_bottom (* side (+ zi zo) +double_1/2)))
					(curve-through +pod_keys (max 1 (dec sub))))
				(lambda (nrm &ignore) (cond
					((< (second nrm) +under) +p_carbon)
					((and (> (* side (third nrm)) +double_0) (< +pod_band_low (second nrm) +pod_band_high)) +p_accent)
					(+p_paint)))
				+p_dark +p_carbon))
		(list +double_1 +double_-1))
	;the floor, the plates of the wings and the diffuser, the sheets of
	;the endplates, the pylons, the neck and the fin, and the boxes of the
	;strakes and the light
	(car-slab s +floor_outline +floor_under +floor_top +p_carbon)
	(each (lambda ((x0 y0 x1 y1 half thick part))
			(car-plate s (n2d x0) (n2d y0) (n2d x1) (n2d y1) (n2d half) (n2d thick) (car-part part)))
		+car_plates)
	(each (lambda ((ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part))
			(bind '(ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick) (map (const n2d) (list ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick)))
			(setq part (car-part part))
			(car-vane s ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
			(car-vane s ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 (neg za) (neg zb) thick part))
		(if rods +car_vanes (slice +car_vanes 0 +vanes_far)))
	(each (lambda ((outline z thick part))
			(car-sheet s outline (n2d z) (n2d thick) (car-part part)))
		(if rods (cat +car_sheets +car_sheets_near) +car_sheets))
	(each (lambda ((x y z hx hy hz part))
			(car-box s (n2d x) (n2d y) (n2d z) (n2d hx) (n2d hy) (n2d hz) (car-part part)))
		(if rods (cat +car_boxes +car_boxes_near) +car_boxes))
	(when rods
		;the airbox, its mouth dark, half as many corners round it, and the
		;exhaust, dark in its end
		(solid-skin s (map (lambda ((x w y0 y1)) (car-ring (/ m 2) x w y0 y1 +air_round +air_round))
				(curve-through +air_keys (max 1 (/ sub 2))))
			(lambda (nrm &ignore) (if (and (> (second nrm) +double_1/2) (< (abs (third nrm)) +double_1/2)) +p_accent +p_paint)) +p_dark +p_paint)
		(solid-skin s (map (lambda ((x w y0 y1)) (car-ring +exhaust_sides (n2d x) (n2d w) (n2d y0) (n2d y1) +double_2 +double_2)) +exhaust)
			(lambda (&ignore) +p_alloy) +p_alloy +p_dark)
		(each (lambda (k)
				(bind '(ax ay az bx by bz) (map (const n2d) k))
				(car-rod s (doubles ax ay az) (doubles bx by bz) +p_carbon))
			+car_rods_near)
		(car-wishbones s +axle_front +track_front)
		(car-wishbones s +axle_rear +track_rear))
	(car-floats s))

(defun car-wheel-verts (level wide)
	; (car-wheel-verts level wide) -> str
	;a wheel's mesh at a level, its tyre so wide, as the shaders want it, all
	;of it turned about the axle, (solid-turned), or square to it:
	;the tyre a profile, smooth, the dark inside of it closed behind the
	;alloy, and the alloy's lip, its barrel, its hub and its spokes, or of
	;the coarsest a disc
	(enum-bind +car_level (elem-get +car_levels level) segs spokes)
	(defq s (solid-make :t) h (* wide +double_1/2) middle (const (doubles +double_0 +double_0 +double_0))
		turned (lambda (sides profile part &optional soft) (solid-turned s sides 2 middle profile part soft))
		;a disc facing out, so big, so far out from the middle
		disc (lambda (r z sides part) (turned sides (list (list r z) (list +double_0 z)) part)))
	(turned segs (map (lambda ((r side off)) (list (n2d r) (+ (* (n2d side) h) (n2d off)) (if (= (!) +band_span) +p_band))) +tyre_profile) +p_rubber :t)
	;the inside, dark, behind the spokes, and the back of it
	(disc +rim_r (- h +back_in) segs +p_rubber)
	(turned segs (list (list +double_0 (neg h)) (list +rim_r (neg h))) +p_rubber)
	;the alloy's lip round its edge, and its barrel in to the spokes
	(turned segs (list (list +rim_r (- h +lip_in)) (list +lip_r (- h +lip_in)) (list +lip_r (- h +barrel_in))) +p_alloy)
	(cond
		((> spokes 0)
			;the brake's disc, the hub and the nut in it, and its spokes out
			;from it to the lip, in pairs, nearer at the hub
			(defq z (- h +spoke_in) hub (+ z (* +spoke_deep +hub_out)) apart (/ (const (* +double_2 +double_2pi)) (n2d spokes))
				at (lambda (r a) (doubles (* r (cos a)) (* r (sin a)) z)))
			(disc +brake_r (- h +brake_in) (/ segs 2) +p_carbon)
			(disc +nut_r (+ hub +nut_out) +nut_sides +p_accent)
			(disc +hub_r hub segs +p_alloy)
			(times spokes
				(defq mid (* apart (n2d (/ (!) 2))) way (if (= (logand (!) 1) 0) apart (neg apart)))
				(member-box s (at +hub_r (+ mid (* way +pair_in))) (at +lip_r (+ mid (* way +pair_out))) (const (* +spoke_wide +double_2)) (const (* +spoke_deep +double_2))
					(const (doubles +double_0 +double_0 +double_1)) +p_alloy (const car-drawn))))
		(:t (disc +lip_r (- h +spoke_in) segs +p_alloy)))
	(car-floats s))

(defun car-morphed (fine coarse)
	; (car-morphed fine coarse) -> floats
	;a mesh of the car's, a vertex where it is, its normal and its part,
	;each with its place and normal on the surface of coarse, the mesh a
	;level coarser, thirteen floats; coarse :nil, the coarsest, its own:
	;(mesh-morph) of the car's layout. Both strs as the shaders want them
	(mesh-morph (push (floats) fine) (if coarse (push (floats) coarse)) 7 3))

;module
(export-symbols
	'(+axle_front +axle_rear +track_front +track_rear +wheel_r +tyre_front +tyre_rear
	car-body-verts car-wheel-verts car-morphed))
(env-pop)
