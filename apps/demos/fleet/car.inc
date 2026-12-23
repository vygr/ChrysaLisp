;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a car of the space elevator, a vessel, ./vessel.inc, of the
; yards' parts, ./yard.inc: a body between two tapered ends, and a skirt
; along each side of it that comes down past the corner of the stalk it
; rides, so that end on it is a chevron over that. Passengers' has rows
; of ports and cabins, cargo's is plain and all of it stores.
;
; Its frame, as a ship's: its nose at 0, up the stalk, x aft, down it, y
; out from the stalk, z across. Where each is by the clock is ./lift.inc's.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/yard.inc")

;module
(env-push)

;the forms of its body and of a skirt, +hullform: 80 m long, and none of
;it nearer the stalk than its corner nor out past the spindle's wall,
;+lift_out from the stalk's middle
(defq +car_form ''(12 8 5) +skirt_form ''(4 6 3))

(defun car-sections (sides rooms seed)
	; (car-sections sides rooms seed) -> (section ...)
	;a car's sections, its sides of a kind of face and its rooms of kinds:
	;its nose, its body, its tail and a skirt each side
	(cat (list
		(hull-section '(0 0 0) (hull-block +car_form 3 12 4 sides rooms seed)
			'((0 0.5 0.55) (12 1 1)) (hull-ends 12 +car_form 0.5 :nil :t))
		(hull-section '(12 0 0) (hull-block +car_form 10 56 4 sides rooms (+ seed 1)) :nil
			(hull-ends 56 +car_form 0.5 :t :t))
		(hull-section '(68 0 0) (hull-block +car_form 3 12 4 sides rooms (+ seed 2))
			'((0 1 1) (12 0.5 0.55)) (hull-ends 12 +car_form 0.5 :t :nil)))
		(map (# (hull-section (list 14 -5 %0) (hull-block +skirt_form 9 52 4 +kind_hull '(:stores) (+ seed 3 (!)))))
			'(16 -16))))

(defun lift-sections (seed)
	; (lift-sections seed) -> (section ...)
	;the passengers' car
	(car-sections +kind_windows '(:quarters :galley) seed))

(defun freight-sections (seed)
	; (freight-sections seed) -> (section ...)
	;the cargo's
	(car-sections +kind_hull '(:stores) seed))

;module
(export-symbols '(lift-sections freight-sections))
(env-pop)
