;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the designs of ship: each its name, the table of its batteries,
; a row of it for each, ./battery.inc, its triangles, that its batteries
; are kept clear of, its file, whose code makes it, its middle and how
; far from it all of it reaches, metres, for its own sun's map, and its
; name plates, ./names.inc: where along it their middle is, how long a
; name may be and how high its letters at most, metres. Every ship of a
; design has its batteries' ways the design's, made the once by the
; farm, ./child.lisp, and kept, cache/fleet/, (battery-table).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/corvette.inc")

(enums +design 0
	(enum name guns host file mid reach plate))

(enums +ship 0
	(enum corvette))

;the designs, by +ship
(defq *designs* (list
	(list "corvette" +corvette_guns (const corvette-host) "apps/demos/fleet/corvette.inc"
		(doubles +double_0 +double_0 (* +double_1/2 (- +corvette_long +dock_long))) (const (n2d 140))
		(list (const (n2d 24)) (const (n2d 34)) +double_4))))
