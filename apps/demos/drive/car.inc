;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive, a car: a racer of the F1 kind with no one in it, so no cockpit,
; the body closed over where one would be, a canopy of dark glass, an
; airbox behind it and a fin back to the rear wing. Its body and its wheels are meshes
; made here, as car_vertex.shader wants them: a vertex where it is, its
; normal and which part it is of, car_lit.shader, in metres, x forward, y
; up, z to its right, the ground at y 0. The body is a loft of cross
; sections down its length, the sidepods two more and the airbox one, the
; floor a slab, the wings plates of their thickness, the front one's swept
; back, the wishbones rods. What is small, its mirrors, vanes and louvres,
; is on its two finer levels only. A wheel is its tyre,
; a profile turned round its axle, z, its outer face to +z, and an alloy
; in it of spokes. A car is an instance of the body and four of a wheel,
; each placed by its car, (car-wheels), so it turns and steers of its own,
; and each mesh at three levels, the finest near, each vertex with its
; place and normal on the level coarser, lib/mesh/morph.inc, so one
; becomes the next as it goes further off and none pops.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/gpu/vp.inc")
(import "lib/mesh/morph.inc")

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
	;the canopy, from where to where along it and how far up a normal of two
	;summed points where it is glass; and the stripe of its second colour
	;down the middle of the rest, how far across one points at its edge
	+glass_back (n2d -0.2) +glass_front (n2d 0.82) +glass_up (n2d 0.75) +stripe +double_1/2)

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
	;of two summed points at its lower edge and its upper
	+pod_band_low (n2d 0.5) +pod_band_high (n2d 1.35))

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
;normal of the body points, of two summed, for it to be of its underside
(defq +rod (n2d 0.016) +bone_short (n2d 0.13) +bone_spread (n2d 0.28)
	+bone_low (n2d 0.17) +bone_low_out +double_1/5 +bone_high (n2d 0.42) +bone_high_out (n2d 0.4)
	+push_fore +double_1/10 +push_top (n2d 0.52) +mount_in (n2d 0.03) +mount_sink (n2d 0.85)
	+under (n2d -1.1))

;a tyre's profile, round from inside to out: how far from the axle and
;how far across from its middle, of the half of its width, less a
;fraction of a metre, so its shoulders are as round on a wide one; the
;rim it sits on, the alloy's lip and barrel, its hub and its spokes
(defq +tyre_profile ''((0.235 -1.0 0.0) (0.30 -1.0 0.0) (0.33 -1.0 0.006) (0.35 -1.0 0.022)
		(0.36 -1.0 0.05) (0.36 1.0 -0.05) (0.35 1.0 -0.022) (0.33 1.0 -0.006) (0.30 1.0 0.0) (0.235 1.0 0.0))
	+rim_r (n2d 0.235) +lip_r (n2d 0.215) +lip_in (n2d 0.012) +barrel_in (n2d 0.08) +hub_r (n2d 0.055)
	+spoke_in (n2d 0.04) +spoke_wide (n2d 0.016) +spoke_deep (n2d 0.01) +back_in (n2d 0.06)
	;the middle of the tyre's section, the normals of its profile out from it,
	;and how far the hub stands out of the spokes, of their depth
	+tyre_mid (n2d 0.3) +hub_out (n2d 1.5)
	;which of the profile's spans is the coloured band; the brake's disc
	;behind the spokes, and the nut in the hub, how many sides it has and
	;how far it stands out; and how far round each way a spoke's inner and
	;outer ends are from the middle of its pair, of the way to the next
	+band_span 7 +brake_r (n2d 0.165) +brake_in (n2d 0.055) +nut_r (n2d 0.024) +nut_sides 6
	+nut_out (n2d 0.008) +pair_in (n2d 0.16) +pair_out (n2d 0.27))

;each part's number as a vertex carries it; the way of what has none
(defq +car_none (doubles +double_0 +double_0 +double_0) +p_paint (n2d +part_paint) +p_accent (n2d +part_accent) +p_carbon (n2d +part_carbon)
	+p_rubber (n2d +part_rubber) +p_alloy (n2d +part_alloy) +p_dark (n2d +part_dark) +p_lamp (n2d +part_lamp)
	+p_glass (n2d +part_glass) +p_band (n2d +part_band))

(defun car-pow (v e)
	; (car-pow v e) -> double
	;v to the power e, of its sign
	(if (< v +double_0) (neg (pow (neg v) e)) (pow v e)))

(defun car-put (out p n part)
	; (car-put out p n part)
	;a corner: where it is, its normal and its part
	(bind '(x y z) p)
	(bind '(nx ny nz) n)
	(push out x y z nx ny nz part))

(defun car-tri (out a b c na nb nc part)
	; (car-tri out a b c na nb nc part)
	;a triangle, its corners given counter clockwise as seen from the side
	;its normals are out of, as every maker here gives them, so the car can
	;be drawn culled
	(car-put out a na part) (car-put out b nb part) (car-put out c nc part))

(defun car-quad (out a b c d na nb nc nd part)
	; (car-quad out a b c d na nb nc nd part)
	(car-tri out a b c na nb nc part)
	(car-tri out a c d na nc nd part))

(defun car-flat (out ps n part)
	; (car-flat out ps n part)
	;a flat face, convex, a fan of its corners, all of the normal n, its
	;corners round it counter clockwise seen from n
	(defq a (first ps))
	(each! (lambda (b c) (car-tri out a b c n n n part)) (list (slice ps 1 -2) (slice ps 2 -1))))

(defun car-box (out c u v w hu hv hw part)
	; (car-box out c u v w hu hv hw part)
	;a box, its middle, its three ways and how far it reaches along each
	(defq us (nums-scale u hu) vs (nums-scale v hv) ws (nums-scale w hw)
		at (lambda (i j k) (nums-add c (nums-add (nums-scale us (n2d i)) (nums-add (nums-scale vs (n2d j)) (nums-scale ws (n2d k)))))))
	;u v and w right handed, each face's corners round it counter clockwise
	;seen from outside, whichever side s it is on
	(each (lambda (s)
			(car-flat out (list (at s -1 -1) (at s s (neg s)) (at s 1 1) (at s (neg s) s)) (nums-scale u (n2d s)) part)
			(car-flat out (list (at -1 s -1) (at (neg s) s s) (at 1 s 1) (at s s (neg s))) (nums-scale v (n2d s)) part)
			(car-flat out (list (at -1 -1 s) (at s (neg s) s) (at 1 1 s) (at (neg s) s s)) (nums-scale w (n2d s)) part))
		'(-1 1)))

(defun car-plate (out x0 y0 x1 y1 half thick part)
	; (car-plate out x0 y0 x1 y1 half thick part)
	;a plate of a wing, from its front edge x0 y0 to its back edge x1 y1,
	;so far out each side, so thick
	(defq dx (- x1 x0) dy (- y1 y0) l (sqrt (+ (* dx dx) (* dy dy))))
	(car-box out (doubles (* (+ x0 x1) +double_1/2) (* (+ y0 y1) +double_1/2) +double_0)
		(doubles (/ dx l) (/ dy l) +double_0) (doubles (neg (/ dy l)) (/ dx l) +double_0)
		(const (doubles +double_0 +double_0 +double_1)) (* l +double_1/2) (* thick +double_1/2) half part))

(defun car-vane (out ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
	; (car-vane out ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
	;a plate of a swept wing, its front edge ax0 ay0 and its back ax1 ay1 at
	;za across, and bx0 by0 and bx1 by1 at zb, za the less, so thick
	(defq h (* thick +double_1/2)
		at (lambda (x y z) (list (doubles x (- y h) z) (doubles x (+ y h) z)))
		face (lambda (a b c d)
			(car-flat out (list a b c d) (vec-unit (vec-cross-3d (nums-sub c a) (nums-sub d b)) +car_none) part)))
	(bind '(af at_af) (at ax0 ay0 za)) (bind '(ab at_ab) (at ax1 ay1 za))
	(bind '(bf at_bf) (at bx0 by0 zb)) (bind '(bb at_bb) (at bx1 by1 zb))
	(face at_ab at_bb at_bf at_af) (face af bf bb ab)
	(face af at_af at_bf bf) (face bb at_bb at_ab ab)
	(face bb bf at_bf at_bb) (face at_ab at_af af ab))

(defun car-rod (out a b part)
	; (car-rod out a b part)
	;a rod from a to b, +rod thick
	(defq d (nums-sub b a) u (vec-unit d +car_none)
		v (vec-unit (vec-cross-3d u (if (> (abs (second u)) +double_1/2)
			(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0)))) +car_none))
	(car-box out (nums-scale (nums-add a b) +double_1/2) u v (vec-cross-3d u v)
		(* (sqrt (nums-dot d d)) +double_1/2) +rod +rod part))

(defun car-sheet (out outline z thick part)
	; (car-sheet out outline z thick part)
	;a sheet of an outline in x and y, convex, at z, so thick, the outline
	;round counter clockwise seen from +z
	(defq h (* thick +double_1/2)
		near (map (lambda ((x y)) (doubles (n2d x) (n2d y) (+ z h))) outline)
		far (map (lambda ((x y)) (doubles (n2d x) (n2d y) (- z h))) outline)
		mid (nums-scale (reduce (const nums-add) near (doubles +double_0 +double_0 +double_0)) (recip (n2d (length near)))))
	(car-flat out near (const (doubles +double_0 +double_0 +double_1)) part)
	(car-flat out (reverse far) (const (doubles +double_0 +double_0 +double_-1)) part)
	(each! (lambda (a b c d)
			(defq e (nums-sub b a) n (vec-unit (doubles (second e) (neg (first e)) +double_0) +car_none))
			(if (< (nums-dot n (nums-sub a mid)) +double_0) (setq n (nums-scale n +double_-1)))
			(car-flat out (list a d c b) n part))
		(list near (cat (slice near 1 -1) (list (first near))) (cat (slice far 1 -1) (list (first far))) far)))

(defun car-slab (out outline y0 y1 part)
	; (car-slab out outline y0 y1 part)
	;a slab of an outline in x and z, convex, from y0 up to y1, the outline
	;round counter clockwise seen from under it
	(defq top (map (lambda ((x z)) (doubles (n2d x) y1 (n2d z))) outline)
		bottom (map (lambda ((x z)) (doubles (n2d x) y0 (n2d z))) outline)
		mid (nums-scale (reduce (const nums-add) top (doubles +double_0 +double_0 +double_0)) (recip (n2d (length top)))))
	(car-flat out (reverse top) (const (doubles +double_0 +double_1 +double_0)) part)
	(car-flat out bottom (const (doubles +double_0 +double_-1 +double_0)) part)
	(each! (lambda (a b c d)
			(defq e (nums-sub b a) n (vec-unit (doubles (third e) +double_0 (neg (first e))) +car_none))
			(if (< (nums-dot n (nums-sub a mid)) +double_0) (setq n (nums-scale n +double_-1)))
			(car-flat out (list a b c d) n part))
		(list top (cat (slice top 1 -1) (list (first top))) (cat (slice bottom 1 -1) (list (first bottom))) bottom)))

(defun car-spline (a b c d t)
	; (car-spline a b c d t) -> doubles
	;between b and c, t of the way, on a curve through a b c and d
	(defq t2 (* t t) t3 (* t2 t))
	(nums-scale (nums-add (nums-scale b +double_2)
		(nums-add (nums-scale (nums-sub c a) t)
		(nums-add (nums-scale (nums-add (nums-sub (nums-scale a +double_2) (nums-scale b +double_5))
				(nums-sub (nums-scale c +double_4) d)) t2)
			(nums-scale (nums-add (nums-sub (nums-scale b +double_3) a) (nums-sub d (nums-scale c +double_3))) t3))))
		+double_1/2))

(defun car-keys (keys sub)
	; (car-keys keys sub) -> (doubles ...)
	;the cross sections of a loft: its keys, and sub of them between each
	;two, on a curve through them all
	(defq keys (map (# (apply (const doubles) (map (const n2d) %0))) keys) n (length keys) out (list))
	(each! (lambda (b)
			(defq i (!) a (elem-get keys (max 0 (dec i))) c (elem-get keys (inc i)) d (elem-get keys (min (dec n) (+ i 2))))
			(each! (lambda () (push out (car-spline a b c d (/ (n2d (!)) (n2d sub))))) '() 0 sub))
		(list keys) 0 (dec n))
	(push out (last keys)))

(defun car-ring (x zc w y0 y1 m top bottom)
	; (car-ring x zc w y0 y1 m top bottom) -> (doubles ...)
	;m corners round a cross section at x, its middle across at zc, so wide
	;each side, from y0 up to y1, its upper half as round as the power top
	;and its lower as flat as bottom, from its top round
	(defq yc (* (+ y0 y1) +double_1/2) h (* (- y1 y0) +double_1/2))
	(map! (lambda ()
			(defq a (* (n2d (!)) (/ +double_2pi (n2d m))) c (cos a) s (sin a)
				e (/ +double_2 (if (>= c +double_0) top bottom)))
			(doubles x (+ yc (* h (car-pow c e))) (+ zc (* w (car-pow s e)))))
		'() 0 m))

(defun car-loft (out rings part_of front back)
	; (car-loft out rings part_of front back)
	;a loft through rings of as many corners, each smooth, its normal of
	;the rings either side and its neighbours round it, out from the ring's
	;middle; each quad of the part (part_of normal x), the normal of two of
	;its corners summed and where along it is, and its ends closed,
	;flat, of the parts front and back. Its rings from the nose back, each
	;round counter clockwise seen from the nose, as (car-ring) makes them
	(defq n (length rings) m (length (first rings))
		mids (map (# (nums-scale (reduce (const nums-add) %0 (doubles +double_0 +double_0 +double_0)) (recip (n2d m)))) rings)
		norms (map! (lambda ()
				(defq i (!) r (elem-get rings i) c (elem-get mids i)
					ra (elem-get rings (max 0 (dec i))) rb (elem-get rings (min (dec n) (inc i))))
				(map! (lambda ()
						(defq j (!) p (elem-get r j)
							v (vec-unit (vec-cross-3d (nums-sub (elem-get r (% (inc j) m)) (elem-get r (% (+ j (dec m)) m)))
								(nums-sub (elem-get rb j) (elem-get ra j))) +car_none))
						(if (< (nums-dot v (nums-sub p c)) +double_0) (nums-scale v +double_-1) v))
					'() 0 m))
			'() 0 n))
	(each! (lambda ()
			(defq i (!) r0 (elem-get rings i) r1 (elem-get rings (inc i)) n0 (elem-get norms i) n1 (elem-get norms (inc i)))
			(each! (lambda ()
					(defq j (!) k (% (inc j) m) na (elem-get n0 j) nc (elem-get n1 k))
					(car-quad out (elem-get r0 j) (elem-get r1 j) (elem-get r1 k) (elem-get r0 k)
						na (elem-get n1 j) nc (elem-get n0 k) (part_of (nums-add na nc) (first (elem-get r0 j)))))
				'() 0 m))
		'() 0 (dec n))
	(car-flat out (first rings) (vec-unit (nums-sub (first mids) (second mids)) +car_none) front)
	(car-flat out (reverse (last rings)) (vec-unit (nums-sub (last mids) (elem-get mids (- n 2))) +car_none) back))

(defun car-body-at (x)
	; (car-body-at x) -> (w y0 y1)
	;the body's cross section at x, its half width, bottom and top, on the
	;curve through its keys, (car-keys), the nose's or the tail's past them
	(defq keys (car-keys +body_keys 8) i (some (# (if (<= (first %0) x) (!))) keys)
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

(defun car-wishbones (out x track)
	; (car-wishbones out x track)
	;an axle's wishbones, each side a lower and an upper, two rods each from
	;the body to the upright, and a push rod, each inner end on the body
	;where it is, (car-mount)
	(each (lambda (s)
			(defq zo (* s (- track +bone_short)))
			(each (lambda ((yi yo))
					(defq o (doubles x yo zo))
					(car-rod out (car-mount (+ x +bone_spread) yi s) o +p_carbon)
					(car-rod out (car-mount (- x +bone_spread) yi s) o +p_carbon))
				(list (list +bone_low +bone_low_out) (list +bone_high +bone_high_out)))
			(car-rod out (doubles x +bone_low_out zo) (car-mount (+ x +push_fore) +push_top s) +p_carbon))
		(list +double_1 +double_-1)))

(defun car-part (part)
	; (car-part part) -> double
	;a part's number of its name in a table
	(case part (:paint +p_paint) (:accent +p_accent) (:carbon +p_carbon) (:lamp +p_lamp) (:glass +p_glass) (:t +p_dark)))

(defun car-body-verts (level)
	; (car-body-verts level) -> str
	;the body's mesh at a level, as the shaders want it
	(enum-bind +car_level (elem-get +car_levels level) m sub rods)
	(defq out (doubles))
	;the body, its underside carbon, its canopy glass, and its nose and a
	;stripe down its middle its second colour
	(car-loft out (map (lambda ((x w y0 y1)) (car-ring x +double_0 w y0 y1 m +body_top +body_bottom)) (car-keys +body_keys sub))
		(lambda (nrm x) (cond
			((< (second nrm) +under) +p_carbon)
			((> x +nose_accent) +p_accent)
			((and (> x +glass_back) (< x +glass_front) (> (second nrm) +glass_up)) +p_glass)
			((and (> (second nrm) +double_1) (< (abs (third nrm)) +stripe)) +p_accent)
			(+p_paint)))
		+p_accent +p_carbon)
	;the sidepods, dark in their mouths, a band of the second colour along
	;their shoulders, in fewer cross sections than the body, straighter
	(each (lambda (side)
			(car-loft out (map (lambda ((x zi zo y0 y1))
					(car-ring x (* side (* (+ zi zo) +double_1/2)) (* (- zo zi) +double_1/2) y0 y1 m +pod_top +body_bottom))
					(car-keys +pod_keys (max 1 (dec sub))))
				(lambda (nrm x) (cond
					((< (second nrm) +under) +p_carbon)
					((and (> (* side (third nrm)) +double_0) (< +pod_band_low (second nrm) +pod_band_high)) +p_accent)
					(+p_paint)))
				+p_dark +p_carbon))
		(list +double_1 +double_-1))
	;the floor, the plates of the wings and the diffuser, the sheets of
	;the endplates, the pylons, the neck and the fin, and the boxes of the
	;strakes and the light
	(car-slab out +floor_outline +floor_under +floor_top +p_carbon)
	(each (lambda ((x0 y0 x1 y1 half thick part))
			(car-plate out (n2d x0) (n2d y0) (n2d x1) (n2d y1) (n2d half) (n2d thick) (car-part part)))
		+car_plates)
	(each (lambda ((ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part))
			(bind '(ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick) (map (const n2d) (list ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick)))
			(setq part (car-part part))
			(car-vane out ax0 ay0 ax1 ay1 bx0 by0 bx1 by1 za zb thick part)
			(car-vane out bx0 by0 bx1 by1 ax0 ay0 ax1 ay1 (neg zb) (neg za) thick part))
		(if rods +car_vanes (slice +car_vanes 0 +vanes_far)))
	(each (lambda ((outline z thick part))
			(car-sheet out outline (n2d z) (n2d thick) (car-part part)))
		(if rods (cat +car_sheets +car_sheets_near) +car_sheets))
	(each (lambda ((x y z hx hy hz part))
			(car-box out (doubles (n2d x) (n2d y) (n2d z))
				(const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0))
				(const (doubles +double_0 +double_0 +double_1)) (n2d hx) (n2d hy) (n2d hz) (car-part part)))
		(if rods (cat +car_boxes +car_boxes_near) +car_boxes))
	(when rods
		;the airbox, its mouth dark, half as many corners round it, and the
		;exhaust, dark in its end
		(car-loft out (map (lambda ((x w y0 y1)) (car-ring x +double_0 w y0 y1 (/ m 2) +air_round +air_round))
				(car-keys +air_keys (max 1 (/ sub 2))))
			(lambda (nrm x) (if (and (> (second nrm) +double_1) (< (abs (third nrm)) +double_1)) +p_accent +p_paint)) +p_dark +p_paint)
		(car-loft out (map (lambda ((x w y0 y1)) (car-ring (n2d x) +double_0 (n2d w) (n2d y0) (n2d y1) +exhaust_sides +double_2 +double_2)) +exhaust)
			(lambda (nrm x) +p_alloy) +p_alloy +p_dark)
		(each (lambda (k)
				(bind '(ax ay az bx by bz) (map (const n2d) k))
				(car-rod out (doubles ax ay az) (doubles bx by bz) +p_carbon))
			+car_rods_near)
		(car-wishbones out +axle_front +track_front)
		(car-wishbones out +axle_rear +track_rear))
	(shader-verts-str (nums-convert out (floats))))

(defun car-disc (out r z n segs part)
	; (car-disc out r z n segs part)
	;a disc round the axle, so big, at z, facing n, +z or -z, its corners
	;round it counter clockwise seen from n
	(car-flat out (map! (lambda ()
			(defq a (* (n2d (!)) (/ +double_2pi (n2d segs)) (third n)))
			(doubles (* r (cos a)) (* r (sin a)) z))
		'() 0 segs) n part))

(defun car-wheel-verts (level wide)
	; (car-wheel-verts level wide) -> str
	;a wheel's mesh at a level, its tyre so wide, as the shaders want it:
	;the tyre a profile turned round the axle, smooth, the dark inside of
	;it closed behind the alloy, and the alloy's lip, its barrel, its hub
	;and its spokes, or of the coarsest a disc
	(enum-bind +car_level (elem-get +car_levels level) segs spokes)
	(defq out (doubles) h (* wide +double_1/2)
		profile (map (lambda ((r side off)) (list (n2d r) (+ (* (n2d side) h) (n2d off)))) +tyre_profile)
		k (length profile)
		;each point's normal in r and z, square to the profile, out from
		;its middle
		pnorms (map! (lambda ()
				(defq i (!))
				(bind '(ra za) (elem-get profile (max 0 (dec i))))
				(bind '(rb zb) (elem-get profile (min (dec k) (inc i))))
				(bind '(r z) (elem-get profile i))
				(defq tr (- rb ra) tz (- zb za) l (sqrt (+ (* tr tr) (* tz tz))) nr (/ tz l) nz (neg (/ tr l)))
				(if (< (+ (* nr (- r +tyre_mid)) (* nz z)) +double_0) (setq nr (neg nr) nz (neg nz)))
				(list nr nz))
			'() 0 k)
		turn (lambda (r z a) (doubles (* r (cos a)) (* r (sin a)) z))
		step (/ +double_2pi (n2d segs)))
	(each! (lambda ()
			(defq i (!))
			(bind '(r0 z0) (elem-get profile i))
			(bind '(r1 z1) (elem-get profile (inc i)))
			(bind '(nr0 nz0) (elem-get pnorms i))
			(bind '(nr1 nz1) (elem-get pnorms (inc i)))
			(each! (lambda ()
					(defq a (* (n2d (!)) step) b (+ a step))
					(car-quad out (turn r0 z0 a) (turn r0 z0 b) (turn r1 z1 b) (turn r1 z1 a)
						(turn nr0 nz0 a) (turn nr0 nz0 b) (turn nr1 nz1 b) (turn nr1 nz1 a) (if (= i +band_span) +p_band +p_rubber)))
				'() 0 segs))
		'() 0 (dec k))
	;the inside, dark, behind the spokes, and the back of it
	(car-disc out +rim_r (- h +back_in) (const (doubles +double_0 +double_0 +double_1)) segs +p_rubber)
	(car-disc out +rim_r (neg h) (const (doubles +double_0 +double_0 +double_-1)) segs +p_rubber)
	;the alloy's lip round its edge, and its barrel in to the spokes
	(defq lz (- h +lip_in) bz (- h +barrel_in))
	(each! (lambda ()
			(defq a (* (n2d (!)) step) b (+ a step))
			(car-quad out (turn +rim_r lz a) (turn +rim_r lz b) (turn +lip_r lz b) (turn +lip_r lz a)
				(const (doubles +double_0 +double_0 +double_1)) (const (doubles +double_0 +double_0 +double_1))
				(const (doubles +double_0 +double_0 +double_1)) (const (doubles +double_0 +double_0 +double_1)) +p_alloy)
			(car-quad out (turn +lip_r lz a) (turn +lip_r lz b) (turn +lip_r bz b) (turn +lip_r bz a)
				(turn +double_-1 +double_0 a) (turn +double_-1 +double_0 b) (turn +double_-1 +double_0 b) (turn +double_-1 +double_0 a) +p_alloy))
		'() 0 segs)
	(cond
		((> spokes 0)
			;the brake's disc, the hub and the nut in it, and its spokes out
			;from it to the lip, in pairs, nearer at the hub
			(car-disc out +brake_r (- h +brake_in) (const (doubles +double_0 +double_0 +double_1)) (/ segs 2) +p_carbon)
			(car-disc out +nut_r (+ (- h +spoke_in) (* +spoke_deep +hub_out) +nut_out) (const (doubles +double_0 +double_0 +double_1)) +nut_sides +p_accent)
			(car-disc out +hub_r (+ (- h +spoke_in) (* +spoke_deep +hub_out)) (const (doubles +double_0 +double_0 +double_1)) segs +p_alloy)
			(defq sz (- h +spoke_in) apart (/ (const (* +double_2 +double_2pi)) (n2d spokes)))
			(each! (lambda ()
					(defq mid (* apart (n2d (/ (!) 2))) way (if (= (logand (!) 1) 0) +double_1 +double_-1)
						a (turn +hub_r sz (+ mid (* way apart +pair_in))) b (turn +lip_r sz (+ mid (* way apart +pair_out)))
						along (nums-sub b a) u (vec-unit along +car_none))
					(car-box out (nums-scale (nums-add a b) +double_1/2) u (doubles (neg (second u)) (first u) +double_0)
						(const (doubles +double_0 +double_0 +double_1)) (* (vec-length along) +double_1/2) +spoke_wide +spoke_deep +p_alloy))
				'() 0 spokes))
		(:t (car-disc out +lip_r (- h +spoke_in) (const (doubles +double_0 +double_0 +double_1)) segs +p_alloy)))
	(shader-verts-str (nums-convert out (floats))))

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
