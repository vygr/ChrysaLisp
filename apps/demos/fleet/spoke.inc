;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a spoke of the station's ring, a vessel, ./vessel.inc: three
; sections end to end from the hub out to the ring, each a tall building
; stood on its outer end, as the ring's turn has down outward. Its frame
; is turned with the ring and starts on the station's axis: x the way the
; ring turns, y in toward the axis, z along it. From the hub out: stores
; and waiting rooms, light enough there to float; then waiting rooms and
; desks; then desks and lounges, over the ring. A ladder goes down through
; every deck, one passage across each, a row of ports to each deck on the
; faces that look along the axis.
;
; At each end of a section is a flange, white, round its chamfers, and in
; that where two meet a red band, half of it each one's: there it comes
; apart. The outer section of every +armed_every spoke has a turret on
; each of the two faces with ports.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/vessel.inc")
(import "apps/demos/fleet/battery.inc")

;its sections, in the order of (spoke-sections)
(enums +spoke 0
	(enum inner middle outer))
;what it is held by, in the order of (spoke-held)
(enums +spoke_by 0
	(enum hub foot))

;module
(env-push)

;its bays round the ring and along the axis, how high a deck is near
;enough, how thick a wall, and its flanges: how
;much more than its hull each way, how far in they go, and how much
;further down than a chamfer; and the red band, how far down and how
;proud of the flange
(defq +spoke_ni 4 +spoke_nj 7 +spoke_deck (n2d 7) +spoke_thick (n2d 0.4)
	+flange_in +double_1/2 +flange_over +double_1/2 +band_down (n2d 1.2) +band_out (n2d 0.4)
	;what is in each section, inner first
	+spoke_rooms ''((:stores :waiting) (:waiting :desks) (:desks :lounge :waiting)))

(defun spoke-ring (y0 y1 more in kind)
	; (spoke-ring y0 y1 more in kind) -> (leaf ...)
	;a square ring round a section from y0 to y1, so much more than its hull
	;each way and so far into it, two leaves a side
	(defq x0 (neg more) x1 (+ +spoke_wide more) z1 (+ (* +spoke_deep +double_1/2) more) z0 (neg z1) wide (+ more in) mid (* +spoke_wide +double_1/2) out (list))
	(each (lambda ((za zb))
			(push out (vessel-box x0 mid y0 y1 za zb kind) (vessel-box mid x1 y0 y1 za zb kind)))
		(list (list z0 (+ z0 wide)) (list (- z1 wide) z1)))
	(each (lambda ((xa xb))
			(push out (vessel-box xa xb y0 y1 (+ z0 wide) +double_0 kind) (vessel-box xa xb y0 y1 +double_0 (- z1 wide) kind)))
		(list (list x0 (+ x0 wide)) (list (- x1 wide) x1)))
	out)

(defun spoke-sections (seed)
	; (spoke-sections seed) -> (section ...)
	;a spoke's sections, +spoke, its compartments by the seed
	(bind '(from long) (station-spoke-from))
	(defq deep (* long +double_1/2) cut (/ +spoke_deep (n2d +spoke_nj)) tall (- long (* cut +double_2)) n (n2i (floor (/ tall +spoke_deck)))
		decks (map! (# (+ cut (* tall (/ (n2d (!)) (n2d n))))) '() 1 n) high (+ cut +flange_over))
	(map (lambda (rooms)
			(vessel-section
				(block-make +spoke_ni +spoke_nj (* +spoke_deep +double_1/2) deep +spoke_wide +spoke_thick decks +spoke_thick +double_0
					+kind_windows '(1 1 1) '(1 1 1) (fit-tower rooms (+ seed (!))) (const fit-strip) (const fit-deck))
				(doubles (* +spoke_wide +double_-1/2) (neg (+ from (* long (+ (n2d (!)) +double_1/2)))) +double_0) :nil
				(cat (spoke-ring (neg deep) (- high deep) +flange_more +flange_in +kind_hull)
					(spoke-ring (- deep high) deep +flange_more +flange_in +kind_hull)
					(spoke-ring (neg deep) (- +band_down deep) (+ +flange_more +band_out) (- +double_1/10 +flange_more) +kind_red)
					(spoke-ring (- deep +band_down) deep (+ +flange_more +band_out) (- +double_1/10 +flange_more) +kind_red))))
		+spoke_rooms))

(defun spoke-place (frame a)
	; (spoke-place frame a) -> (at turn)
	;where the spoke turned a about the station's axis is and how it is
	;turned, as a ship is, (vessel-frame), (x y z) the station's frame
	(bind '(x y z) frame)
	(defq c (cos a) s (sin a) out (nums-add (nums-scale x c) (nums-scale y s)) way (nums-sub (nums-scale y c) (nums-scale x s)))
	(list (const (doubles +double_0 +double_0 +double_0)) (quat-frame (nums-scale way +double_-1) (nums-scale out +double_-1))))

(defun spoke-angle (k)
	; (spoke-angle k) -> double
	;how far about the axis spoke k is, the ring not turned: to the middle
	;of the ring's section k
	(* +double_2pi (/ (+ (n2d k) +double_1/2) (n2d +ring_sections))))

(defun spoke-held ()
	; (spoke-held) -> ((lo hi) ...)
	;the boxes in a spoke's frame of what it is held by, the hub and the
	;ring's section at its foot
	(bind '(from long) (station-spoke-from))
	(defq foot (neg (+ from (* long (const (n2d +spoke_pieces))))) wide +spoke_deep)
	(list (list (doubles (neg wide) (- (neg from) +double_1/2) (neg wide)) (doubles wide +double_0 wide))
		(list (doubles (neg wide) (- foot wide) (neg wide)) (doubles wide (+ foot +double_1/2) wide))))

(defun spoke-pull (p v)
	; (spoke-pull p v) -> acceleration
	;what the ring's turn pulls a thing in a spoke's frame with, as
	;(section-pull): out from the axis as fast as it is far, and across the
	;way it moves, Coriolis
	(doubles (+ (* (const (* +ring_turn +ring_turn)) (first p)) (* (const (* +double_2 +ring_turn)) (second v)))
		(- (* (const (* +ring_turn +ring_turn)) (second p)) (* (const (* +double_2 +ring_turn)) (first v)))
		+double_0))

;is a thing of a spoke's wreck, a box so big at a place in its frame, off
;the sides of the ring and its spokes, or out past the ring: it turns with
;them no more
(defun spoke-clear? (p dims)
	; (spoke-clear? p dims) -> :t | :nil
	(bind '(x y z) p)
	(defq half (* (vec-length dims) +double_1/2) out (+ +ring_radius +ring_half_deep half))
	(or (> (abs z) (+ +ring_half_wide half)) (> (+ (* x x) (* y y)) (* out out))))

;a spoke's batteries' rows, ./battery.inc, in the frame of its place: the
;middle of its outer section's two faces along the axis
(defq *spoke_guns* (map (lambda (way)
		(bind '(from long) (station-spoke-from))
		(battery-row (doubles (* +spoke_deep +double_1/2 way) (neg (+ from (* long (+ (n2d +spoke_outer) +double_1/2)))) +double_0)
			(doubles way +double_0 +double_0) +gun_point))
	(list +double_1 +double_-1)))

(defun spoke-host ()
	; (spoke-host) -> host
	;a spoke's outer section and its batteries' tubs, in the frame of its
	;place, which its batteries are kept clear of, (battery-host)
	(defq s (solid-make) frame *vessel_own*)
	(battery-tubs s *spoke_guns*)
	(cat (battery-host (solid-verts s) +station_vert_size)
		(battery-host (quat-vec3-rot (second frame) (vessel-corners (list (elem-get (spoke-sections 0) +spoke_outer)))) 3)))

;module
(export-symbols '(spoke-sections spoke-place spoke-angle spoke-held spoke-pull spoke-clear? spoke-host *spoke_guns*))
(env-pop)
