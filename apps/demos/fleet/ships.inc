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

(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/dock.inc")
(import "apps/demos/fleet/spoke.inc")
(import "apps/demos/fleet/solar.inc")

(enums +host 0
	(enum name guns host file))
(enums +design 0
	(enum sections box mid reach plate mouths white turns pull held moves))

(enums +ship 0
	(enum corvette dock clamp berth spoke bare solar))

(defq *hosts* (list
		(list "corvette" +corvette_guns (const corvette-host) "apps/demos/fleet/corvette.inc")
		(list "dock" *dock_guns* (const dock-host) "apps/demos/fleet/dock.inc")
		(list "clamp" '() :nil :nil)
		(list "berth" '() :nil :nil)
		(list "spoke" *spoke_guns* (const spoke-host) "apps/demos/fleet/spoke.inc")
		(list "bare spoke" '() :nil :nil)
		(list "solar wing" '() :nil :nil)))

(defun ship-design (sections plate mouths &optional white turns pull held moves)
	; (ship-design sections plate mouths [white turns pull held moves]) -> design
	;a design of vessel, +design, its box, its middle and its reach by what
	;it is made of
	(bind '(lo hi) (defq box (vec-bounds-box (vessel-corners (sections 0)) 3)))
	(list sections box (frame-out (nums-scale (nums-add lo hi) +double_1/2) (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))
		(* (vec-dist lo hi) +double_1/2) plate mouths white turns pull (ifn held '()) moves))

(defq *designs* (list
	(ship-design (const corvette-sections) (list (const (n2d 24)) (const (n2d 34)) +double_4) (const corvette-mouths))
	(ship-design (const dock-sections) :nil (const (lambda () '())) :nil :nil :nil (dock-held))
	(ship-design (const clamp-sections) :nil (const (lambda () '())) :nil :nil :nil (dock-held))
	(ship-design (const berth-sections) :nil (const (lambda () '())) :nil :nil :nil (berth-held))
	(defq _ (ship-design (const spoke-sections) :nil (const (lambda () '())) :t :t (const spoke-pull) (spoke-held)))
	_
	(ship-design (const solar-sections) :nil (const (lambda () '())) :nil :nil :nil (solar-held) :t)))

(defun battery-ats (rows)
	; (battery-ats rows) -> (doubles ...)
	;where each battery of a ship's rows stands, a little into the hull,
	;in its vessel's frame
	(defq frame (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))
	(map (lambda (row)
			(bind '(at up) (battery-mount row))
			(frame-in (nums-sub at (nums-scale up +double_1/5)) frame))
		rows))
