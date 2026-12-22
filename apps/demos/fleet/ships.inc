;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what carries batteries, ./battery.inc: each host its name, the
; table of its batteries, a row of it for each, its triangles, that its
; batteries are kept clear of, and its file, whose code makes them. Every
; battery of a host's row has its ways the host's, made the once by the
; farm, ./child.lisp, and kept, cache/fleet/, (battery-table).
;
; The designs of ship come first, then the station's, ./station_guns.inc:
; its docks and a spoke armed. A design of ship has more, of the same
; number in *designs*: what makes its sections, ./vessel.inc, by a seed;
; the box of it, in its vessel's frame; its middle, in its own, and how far from it all of it reaches,
; metres, for its own sun's map; its name plates, ./names.inc: where
; along it their middle is, how long a name may be and how high its
; letters at most, metres; and what makes its engines' mouths.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/station_guns.inc")

(enums +host 0
	(enum name guns host file))
(enums +design 0
	(enum sections box mid reach plate mouths))

(enums +ship 0
	(enum corvette docks spoke))

(defq *hosts* (list
		(list "corvette" +corvette_guns (const corvette-host) "apps/demos/fleet/corvette.inc")
		(list "docks" *dock_guns* (const docks-host) "apps/demos/fleet/station_guns.inc")
		(list "spoke" *spoke_guns* (const spoke-host) "apps/demos/fleet/station_guns.inc")))

(defun ship-design (sections plate mouths)
	; (ship-design sections plate mouths) -> design
	;a design of ship, +design, its box, its middle and its reach by what
	;it is made of
	(bind '(lo hi) (defq box (vec-bounds-box (vessel-corners (sections 0)) 3)))
	(list sections box (frame-out (nums-scale (nums-add lo hi) +double_1/2) (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))
		(* (vec-dist lo hi) +double_1/2) plate mouths))

(defq *designs* (list
	(ship-design (const corvette-sections) (list (const (n2d 24)) (const (n2d 34)) +double_4) (const corvette-mouths))))

(defun battery-ats (rows)
	; (battery-ats rows) -> (doubles ...)
	;where each battery of a ship's rows stands, a little into the hull,
	;in its vessel's frame
	(defq frame (vessel-frame (list (doubles +double_0 +double_0 +double_0) (quat-unity))))
	(map (lambda (row)
			(bind '(at up) (battery-mount row))
			(frame-in (nums-sub at (nums-scale up +double_1/5)) frame))
		rows))
