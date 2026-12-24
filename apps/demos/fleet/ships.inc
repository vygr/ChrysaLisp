;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what carries batteries, ./battery.inc: each host its name, the
; table of its batteries, a row of it for each, its triangles, that its
; batteries are kept clear of, and its file, whose code makes them. Every
; battery of a host's row has its ways the host's, made the once by the
; farm, ./child.lisp, and kept, cache/fleet/, (battery-table).
;
; The designs of ship come first, then the station's: a module of its
; docks, armed, one with a clamp, and its berth, ./dock.inc, a spoke,
; ./spoke.inc, armed and bare, a solar wing, ./solar.inc, the cars of its
; elevator, ./car.inc, and with no stalk its core, ./core.inc. A vessel's
; design, of the same number in *designs*: what makes its sections,
; ./vessel.inc, by a seed; the box of it, in its
; vessel's frame; its middle, in its own, and how far from it all of it
; reaches, metres, for its own sun's map; its name plates, ./names.inc:
; where along it their middle is, how long a name may be and how high its
; letters at most, metres; and what makes its engines' mouths. And of the
; station's own: is it painted gloss white, does it turn with the ring,
; the pull it feels as it does, (pull place velocity), and the boxes in
; its frame where it is held by what is no vessel; and does it move, as
; the solar wings do after the sun.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/random.inc")
(import "apps/demos/fleet/craft.inc")
(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/destroyer.inc")
(import "apps/demos/fleet/carrier.inc")
(import "apps/demos/fleet/capital.inc")
(import "apps/demos/fleet/dock.inc")
(import "apps/demos/fleet/spoke.inc")
(import "apps/demos/fleet/solar.inc")
(import "apps/demos/fleet/car.inc")
(import "apps/demos/fleet/core.inc")
(import "apps/demos/fleet/lift.inc")

(enums +host 0
	(enum name guns host file))
(enums +design 0
	(enum sections box mid reach plate mouths white turns pull held moves))

(enums +ship 0
	(enum corvette destroyer carrier capital dock clamp berth spoke bare craft solar lift freight core_low core_top wedge))

(defq *hosts* (list
		(list "corvette" +corvette_guns (const corvette-host) "apps/demos/fleet/corvette.inc")
		(list "destroyer" *destroyer_guns* (const destroyer-host) "apps/demos/fleet/destroyer.inc")
		(list "carrier" *carrier_guns* (const carrier-host) "apps/demos/fleet/carrier.inc")
		(list "capital ship" *capital_guns* (const capital-host) "apps/demos/fleet/capital.inc")
		(list "dock" *dock_guns* (const dock-host) "apps/demos/fleet/dock.inc")
		(list "clamp" '() :nil :nil)
		(list "berth" '() :nil :nil)
		(list "spoke" *spoke_guns* (const spoke-host) "apps/demos/fleet/spoke.inc")
		(list "bare spoke" '() :nil :nil)
		(list "fighter" '() :nil :nil)
		(list "solar wing" '() :nil :nil)
		(list "elevator car" '() :nil :nil)
		(list "cargo car" '() :nil :nil)
		(list "lower spindle" '() :nil :nil)
		(list "upper spindle" '() :nil :nil)
		(list "hub" '() :nil :nil)))

(defun design-near? (design p far)
	; (design-near? design p far) -> :t | :nil
	;is a place in a vessel's frame less than so far from any of it, its
	;box, and not from where its frame is, a ship's nose, its engines a
	;kilometre and more from that
	(bind '(lo hi) (elem-get design +design_box))
	(< (box-far p lo hi) far))

(defun ship-design (sections plate mouths &optional white turns pull held moves)
	; (ship-design sections plate mouths [white turns pull held moves]) -> design
	;a design of vessel, +design, its box, its middle and its reach by what
	;it is made of
	(bind '(lo hi) (defq box (if (nempty? (sections 0)) (vec-bounds-box (vessel-corners (sections 0)) 3)
		(const `'(,(doubles +double_0 +double_0 +double_0) ,(doubles +double_0 +double_0 +double_0))))))
	(list sections box (frame-out (nums-scale (nums-add lo hi) +double_1/2) *vessel_own*)
		(* (vec-dist lo hi) +double_1/2) plate mouths white turns pull (ifn held '()) moves))

(defq *designs* (list
	(ship-design (const corvette-sections) (list (const (n2d 24)) (const (n2d 34)) +double_4) (const corvette-mouths))
	(ship-design (const destroyer-sections) (list (const (n2d 42)) (const (n2d 60)) +double_5) (const destroyer-mouths))
	(ship-design (const carrier-sections) (list (const (n2d 56)) (const (n2d 70)) +double_7) (const carrier-mouths))
	(ship-design (const capital-sections) (list (const (n2d 125)) (const (n2d 130)) (const (n2d 13))) (const capital-mouths))
	(ship-design (const dock-sections) :nil (const (lambda () '())) :nil :nil :nil (dock-held))
	(ship-design (const clamp-sections) :nil (const (lambda () '())) :nil :nil :nil (dock-held))
	(ship-design (const berth-sections) :nil (const (lambda () '())) :nil :nil :nil (berth-held))
	(defq _ (ship-design (const spoke-sections) :nil (const (lambda () '())) :t :t (const spoke-pull) (spoke-held)))
	_
	;what has come off the fighters, ./fighters.inc, of no sections
	(ship-design (const (lambda (&ignore) '())) :nil (const (lambda () '())))
	(ship-design (const solar-sections) :nil (const (lambda () '())) :nil :nil :nil (solar-held) :t)
	(ship-design (const lift-sections) :nil (const (lambda () '())))
	(ship-design (const freight-sections) :nil (const (lambda () '())))
	(ship-design (const core-low-sections) :nil (const (lambda () '())) :nil :nil :nil (core-held))
	(ship-design (const core-top-sections) :nil (const (lambda () '())) :nil :nil :nil (core-held))
	(ship-design (const wedge-sections) :nil (const (lambda () '())) :nil :nil :nil (wedge-held))))

;a fleet: how many corvettes are docked at the station, and the ships that
;stand off from it, each its design, where its frame is in the station's,
;metres, and which way its nose is round the station's axis, degrees, its
;back up that; the one of the first battle there was, *home_fleet*, and what
;the others are of, *contingents*, the seed of their name picks which and
;where each stands, (fleet-of)
(defq *home_fleet* `(5 ((,+ship_destroyer 1050 -420 560 100) (,+ship_carrier -1300 760 420 300) (,+ship_capital -1500 -1100 100 280)))
	*contingents* `((5 (,+ship_destroyer ,+ship_destroyer))
		(3 (,+ship_carrier ,+ship_destroyer ,+ship_destroyer))
		(4 (,+ship_capital ,+ship_destroyer))
		(2 (,+ship_carrier ,+ship_carrier ,+ship_destroyer))
		(3 (,+ship_destroyer ,+ship_destroyer ,+ship_destroyer ,+ship_destroyer))
		(5 (,+ship_capital ,+ship_carrier ,+ship_destroyer))
		(2 (,+ship_capital ,+ship_capital))
		(2 (,+ship_capital ,+ship_carrier ,+ship_destroyer ,+ship_destroyer)))
	;those of a world with no station: the first of each in the middle
	*squadrons* `((,+ship_capital ,+ship_carrier ,+ship_destroyer ,+ship_destroyer ,+ship_corvette ,+ship_corvette)
		(,+ship_carrier ,+ship_carrier ,+ship_destroyer ,+ship_corvette ,+ship_corvette ,+ship_corvette)
		(,+ship_destroyer ,+ship_destroyer ,+ship_destroyer ,+ship_destroyer ,+ship_corvette ,+ship_corvette ,+ship_corvette)
		(,+ship_capital ,+ship_destroyer ,+ship_destroyer ,+ship_corvette ,+ship_corvette)
		(,+ship_capital ,+ship_capital ,+ship_destroyer)
		(,+ship_carrier ,+ship_destroyer ,+ship_corvette ,+ship_corvette ,+ship_corvette ,+ship_corvette ,+ship_corvette))
	;how far off the ring's rim the nearest a ship may be to it is, and how
	;much more it may be, how far up or down the station's axis its middle,
	;metres; how much of its share of the way round it may be out of the
	;middle of that, and how far its nose off along that way, radians
	+berth_off_least (n2d 60) +berth_off_more (n2d 160) +berth_off_up (n2d 380) +berth_off_round (n2d 0.16) +berth_off_nose (n2d 0.45))

(defun fleet-stand (ship n of picks &optional lead)
	; (fleet-stand ship n of picks [lead]) -> (ship x y z angle)
	;where the n'th of so many ships that stand off does, by five picks: its
	;middle in its own share of the way round, all of it clear of the ring;
	;or with no station, of the first of them, lead how far that reaches,
	;which is in the middle itself
	(bind '(round far up nose way) picks)
	(enum-bind +design (elem-get *designs* ship) mid reach)
	(defq a (* +double_2pi (/ (+ (n2d n) (* (- (* round +double_2) +double_1) +berth_off_round)) (n2d of)))
		up (if (and lead (= n 0)) +double_1/2 up)
		r (if (and lead (= n 0)) +double_0 (+ (ifn lead (const (+ +ring_radius +ring_half_deep))) reach +berth_off_least (* far +berth_off_more)))
		b (+ a (if (< way +double_1/2) +double_hpi (neg +double_hpi)) (* (- (* nose +double_2) +double_1) +berth_off_nose))
		degrees (n2i (* b (const (/ (n2d 180) +double_pi)))) b (/ (* (n2d degrees) +double_pi) (const (n2d 180))))
	(cat (list ship) (map (const n2i) (nums-sub (doubles (* r (cos a)) (* r (sin a)) (* (- (* up +double_2) +double_1) +berth_off_up))
		(quat-vec3-rot (quat-frame (doubles (cos b) (sin b) +double_0) +station_z) mid))) (list degrees)))

(defun fleet-of (name &optional alone stalk)
	; (fleet-of name [alone stalk]) -> (docked (ship ...) [lifts])
	;the fleet of a battle's name, the same for anyone given it, of a world
	;with a station, or alone, with none; and if that has a stalk, how many
	;cars its elevator has, (fleet-lifts)
	(cat (cond
		((eql (rnd-name-key name) (const (rnd-name-key "home fleet"))) *home_fleet*)
		(:t (defq picks (rnd-picks (rnd-name-seed (cat name " fleet")) 40))
			(defq kinds (if alone *squadrons* *contingents*) row (elem-get kinds (n2i (* (first picks) (n2d (length kinds))))))
			(bind '(docked ships) (if alone (list 0 row) row))
			(defq lead (if alone (elem-get (elem-get *designs* (first ships)) +design_reach)))
			(list docked (map (# (fleet-stand %0 (!) (length ships) (slice picks (+ 1 (* (!) 5)) (+ 6 (* (!) 5))) lead)) ships))))
		(if stalk (list +lift_cars) '())))

(defun fleet-lifts (fleet)
	; (fleet-lifts fleet) -> num
	;how many cars its elevator has
	(if (> (length fleet) 2) (third fleet) 0))

(defun fleet-kinds (fleet)
	; (fleet-kinds fleet) -> (ship ...)
	;the design of each ship of a fleet, those docked at the station first,
	;the elevator's cars last, passengers' and cargo's by turns
	(cat (map! (const (lambda () +ship_corvette)) '() 0 (first fleet)) (map (const first) (second fleet))
		(map! (# (if (= (logand (!) 1) 0) +ship_lift +ship_freight)) '() 0 (fleet-lifts fleet))))

(defun fleet-places (frame fleet)
	; (fleet-places frame fleet) -> ((at turn) ...)
	;where each of those is and how it is turned, (x y z) the station's
	;frame in the world: at their berths, (corvette-berths), then those
	;that stand off, and for each car of the elevator the station's frame,
	;(at turn), which it goes by, (. lift :place)
	(bind '(x y z) frame)
	(cat (slice (corvette-berths frame) 0 (first fleet))
		(map (lambda ((kind px py pz angle))
				(defq a (* (n2d angle) (const (/ +double_pi (n2d 180)))))
				(list (reduce (const nums-add) (map (const nums-scale) frame (map (const n2d) (list px py pz))))
					(quat-frame (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))) z)))
			(second fleet))
		(map! (# (list (doubles +double_0 +double_0 +double_0) (quat-axes-turn x y z))) '() 0 (fleet-lifts fleet))))

(defun battery-ats (rows)
	; (battery-ats rows) -> (doubles ...)
	;where each battery of a ship's rows stands, a little into the hull,
	;in its vessel's frame
	(defq frame *vessel_own*)
	(map (lambda (row)
			(bind '(at up) (battery-mount row))
			(frame-in (nums-sub at (nums-scale up +double_1/5)) frame))
		rows))
