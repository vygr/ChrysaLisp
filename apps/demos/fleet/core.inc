;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the core of a station with no stalk through it, vessels,
; ./vessel.inc, of hull with decks and compartments as a ship is, so all
; of it may be broken: its spindle, in two, that meet in the hub, the lower
; and the one up through the docks, each five sections end to end, red
; collars where they meet; and the hub, eight wedges round that, as the docks'
; modules are, ./dock.inc, which stand still, the spokes going round them.
; With a stalk they are the station's own, which nothing breaks,
; ./station.inc.
;
; The spindle's frame: x up the station's axis from its middle, y and z
; across; a wedge's: x out from the axis, y up it, z round it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")

;how many wedges the hub is of
(defq +wedges 8)

;module
(env-push)

;the form of the spindle, +hullform, near enough eight sided, and how high
;its decks are; the wedges: how far out they start, a little in the
;spindle, and end, past where the spokes start, half as wide as one is
;there, its bays and the height of its decks
(defq +core_form ''(42 42 7) +core_deck 12
	+wedge_in (n2d 42) +wedge_out (n2d 122) +wedge_half (* +wedge_out (- (sqrt +double_2) +double_1)) +wedge_ni 5 +wedge_nj 7 +wedge_deck (n2d 14))

(defun core-run (from to n rooms seed)
	; (core-run from to n rooms seed) -> (section ...)
	;so many sections of the spindle, end to end, from so far up the axis
	;to so far, a red collar where one meets the next
	(defq long (/ (- to from) n))
	(map! (lambda ()
			(hull-section (list (+ from (* long (!))) 0 0) (hull-block +core_form 6 long +core_deck +kind_windows rooms (+ seed (!))) :nil
				(hull-ends long +core_form 1 (> (!) 0) (< (!) (dec n)))))
		'() 0 n))

(defun core-low-sections (seed)
	; (core-low-sections seed) -> (section ...)
	;the spindle from its foot to its middle, in the hub
	(core-run -320 0 5 '(:stores :fuel :engine) seed))

(defun core-top-sections (seed)
	; (core-top-sections seed) -> (section ...)
	;and from there up through the docks
	(core-run 0 365 5 '(:quarters :desks :lounge :galley :stores) seed))

(defun wedge-sections (seed)
	; (wedge-sections seed) -> (section)
	;a wedge of the hub, narrower in toward the spindle
	(defq long (- +wedge_out +wedge_in) cut (/ (* +wedge_half +double_2) (n2d +wedge_nj)) tall (- (* +hub_half +double_2) (* cut +double_2))
		n (n2i (floor (/ tall +wedge_deck))))
	(list (vessel-section
		(block-make +wedge_ni +wedge_nj +wedge_half +hub_half long (const (n2d 0.4)) (map! (# (+ cut (* tall (/ (n2d (!)) (n2d n))))) '() 1 n)
			(const (n2d 0.4)) +double_0 +kind_windows '(1 1 1) '(1 1 1)
			(fit-rooms '(:waiting :stores :desks :lounge) seed) (const fit-strip) (const fit-deck) +kind_windows)
		(doubles +wedge_in +double_0 +double_0)
		(list (list +double_0 +double_1 (/ +wedge_in +wedge_out)) (list long +double_1 +double_1)))))

(defun core-held ()
	; (core-held) -> ((lo hi))
	;the box in the spindle's frame of where its two halves meet, in the
	;hub, which holds each
	(defq wide (const (n2d 60)))
	(list (list (doubles +double_-1/2 (neg wide) (neg wide)) (doubles +double_1/2 wide wide))))

(defun wedge-held ()
	; (wedge-held) -> ((lo hi))
	;the box in a wedge's frame of the spindle, which holds it
	(list (list (doubles +double_0 (neg +hub_half) (neg +wedge_half)) (doubles (+ +wedge_in +double_2) +hub_half +wedge_half))))

(defun core-place ((x y z))
	; (core-place frame) -> (at turn)
	;where the spindle is and how it is turned, as a ship is,
	;(vessel-frame), (x y z) the station's frame
	(list (doubles +double_0 +double_0 +double_0) (quat-frame (nums-scale z +double_-1) (nums-scale y +double_-1))))

(defun wedge-place ((x y z) k)
	; (wedge-place frame k) -> (at turn)
	;where wedge k of the hub is, as (dock-place)
	(defq a (* +double_2pi (/ (n2d k) (const (n2d +wedges)))) way (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))))
	(list (doubles +double_0 +double_0 +double_0) (quat-frame (nums-scale way +double_-1) z)))

;module
(export-symbols '(core-low-sections core-top-sections wedge-sections core-held wedge-held core-place wedge-place))
(env-pop)
