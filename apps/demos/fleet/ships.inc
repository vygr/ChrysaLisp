;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, what carries batteries, ./battery.inc: each host its name, the
; table of its batteries, a row of it for each, its triangles, that its
; batteries are kept clear of, and its file, whose code makes them. Every
; battery of a host's row has its ways the host's, made the once by the
; farm, ./child.lisp, and kept, cache/fleet/, (battery-table).
;
; The designs of ship come first, then the station's, ./station_guns.inc:
; its docks and a spoke armed. A design of ship has more, of the same
; number in *designs*: its middle and how far from it all of it reaches,
; metres, for its own sun's map, and its name plates, ./names.inc: where
; along it their middle is, how long a name may be and how high its
; letters at most, metres.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/corvette.inc")
(import "apps/demos/fleet/station_guns.inc")

(enums +host 0
	(enum name guns host file))
(enums +design 0
	(enum mid reach plate))

(enums +ship 0
	(enum corvette docks spoke))

(defq *hosts* (list
		(list "corvette" +corvette_guns (const corvette-host) "apps/demos/fleet/corvette.inc")
		(list "docks" *dock_guns* (const docks-host) "apps/demos/fleet/station_guns.inc")
		(list "spoke" *spoke_guns* (const spoke-host) "apps/demos/fleet/station_guns.inc"))
	*designs* (list
		(list (doubles +double_0 +double_0 (* +double_1/2 (- +corvette_long +dock_long))) (const (n2d 140))
			(list (const (n2d 24)) (const (n2d 34)) +double_4))))
