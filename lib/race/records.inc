;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the records of a race, as a game says them to any that watch it and as
; its drivers are kept in files, so all that read one, the game, its
; training and the Telemetry app, read it by the same names
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a race begun, :race_start: its circuit's name, its laps, 0 none, how
;long a lap is, metres, its plan, ./plan.inc, each car, (name argb), the
;car to look at first, and its code
(enums +race_start 0
	(enum what name laps lap_len plan cars look code))
;a frame of it, :race: the race's clock, ms, each car, a +racer, and the
;time of day, minutes past midnight, if it has one; and a car of its
;finish, :race_end
(enums +race_frame 0
	(enum what ms cars day))
(enums +finisher 0
	(enum place name time best touches))

;a car of a frame of a race, :race, all of them nums: its place, the lap
;it is on and how far through it, 1000ths; where it is on the plan,
;decimetres, and which way it goes; km/h; how far behind the leader, its
;last lap and its best, ms; its touches; how far across the road,
;decimetres; what its driver asks, across and along, 1000ths; 1 if it
;brakes; the metres it has gone; and how far round the circuit from its
;start, decimetres
(enums +racer 0
	(enum place lap part x z angle kmh gap last best touches across steer pace braking gone along))

;a driver as it is kept: its id, its shape, its network's description,
;kind and params, the steps it has learnt, its gain, its colour, and
;more: a training's own the logs of its spreads, a roster's who it came
;from, else none
(enums +entry 0
	(enum id hp description kind params learnt gain argb more))
;a file of drivers, the steps and rounds they were trained, the next id,
;each a +entry, and what was logged of them; and a training's own, with
;the drivers it last published
(enums +roster 0
	(enum step round next drivers history))
(enums +training +roster_size
	(enum published))
