;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what carries batteries, ./battery.inc: each host its name, the
; table of its batteries, a row of it for each, its triangles, that its
; batteries are kept clear of, and its file, whose code makes them. Every
; battery of a host's row has its ways the host's, made the once by the
; farm, ./child.lisp, and kept, cache/fleet/, (battery-table).
;
; The designs of ship come first, then the station's: a module of its
; docks, armed, one with a clamp, and its berth, ./dock.inc, a spoke,
; ./spoke.inc, armed and bare, and a solar wing, ./solar.inc. A vessel's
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

(import "apps/demos/fleet/craft.inc")
(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/destroyer.inc")
(import "apps/demos/fleet/carrier.inc")
(import "apps/demos/fleet/capital.inc")
(import "apps/demos/fleet/dock.inc")
(import "apps/demos/fleet/spoke.inc")
(import "apps/demos/fleet/solar.inc")

(enums +host 0
	(enum name guns host file))
(enums +design 0
	(enum sections box mid reach plate mouths white turns pull held moves))

(enums +ship 0
	(enum corvette destroyer carrier capital dock clamp berth spoke bare craft solar))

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
		(list "solar wing" '() :nil :nil)))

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
	(ship-design (const solar-sections) :nil (const (lambda () '())) :nil :nil :nil (solar-held) :t)))

;the ships that stand off from the station, not docked at it: each its
;design, where it is in the station's frame, metres, and which way its
;nose is round the station's axis, degrees, its back up that
(defq +standing `'((,+ship_destroyer 1050 -420 560 100) (,+ship_carrier -1300 760 420 300) (,+ship_capital -1500 -1100 100 280)))

(defun fleet-kinds ()
	; (fleet-kinds) -> (ship ...)
	;the design of each ship of the fleet, those docked at the station first
	(cat (map (const (lambda (&ignore) +ship_corvette)) (corvette-berths (list +station_x +station_y +station_z))) (map (const first) +standing)))

(defun fleet-places (frame)
	; (fleet-places frame) -> ((at turn) ...)
	;where each of those is and how it is turned, (x y z) the station's
	;frame in the world: at their berths, (corvette-berths), then those
	;that stand off, +standing
	(bind '(x y z) frame)
	(cat (corvette-berths frame)
		(map (lambda ((& px py pz angle))
				(defq a (* (n2d angle) (const (/ +double_pi (n2d 180)))))
				(list (reduce (const nums-add) (map (const nums-scale) frame (map (const n2d) (list px py pz))))
					(quat-frame (nums-add (nums-scale x (cos a)) (nums-scale y (sin a))) z)))
			+standing)))

(defun battery-ats (rows)
	; (battery-ats rows) -> (doubles ...)
	;where each battery of a ship's rows stands, a little into the hull,
	;in its vessel's frame
	(defq frame *vessel_own*)
	(map (lambda (row)
			(bind '(at up) (battery-mount row))
			(frame-in (nums-sub at (nums-scale up +double_1/5)) frame))
		rows))
