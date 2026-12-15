;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Members: the straight pieces a structure is made of, a box section or a
; tube, from one place to another, its ends capped, a closed solid of
; lib/mesh/solid.inc, swept along a path of the two, lib/mesh/sweep.inc.
;
; Bridges, girders, legs, braces, masts and spokes are made of them. Each
; is faced with panels: a vertex is drawn with the app's attrs, (attrs
; along d kind), along how far from the member's start, d how far round its
; section, so the panels of a face are laid in metres both ways, the one
; way of a wall's.
;
;	(member-box s from to wide deep up kind attrs)
;	(member-tube s from to radius sides up kind attrs)
;
; up is the way its section's up is to be, square to its length; across is
; then length across up.
;
; The section is found by the scope of the sweep's call to it, so its name
; is not one the sweep has, (sweep-along)'s own section.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "./path.inc")
(import "./solid.inc")
(import "./sweep.inc")

;module
(env-push)

(defun member-spine (from to up)
	; (member-spine from to up) -> spine
	;the path of a member, its two ends, way along from to to, up made
	;square to it, across along across up
	(defq way (vec-norm (nums-sub to from)))
	;an up along the member's own way is no up: the world's x, or z, for it
	(if (> (abs (nums-dot (vec-norm up) way)) (const (n2d 0.999)))
		(setq up (if (< (abs (first way)) (const (n2d 0.9))) (const (doubles +double_1 +double_0 +double_0))
			(const (doubles +double_0 +double_0 +double_1)))))
	(defq up (vec-norm (nums-sub up (nums-scale way (nums-dot up way))))
		across (vec-cross-3d way up) under (nums-scale up +double_-1))
	(path-frames (list from to) (list across across) (list under under) (list way way) (list up up)
		(doubles +double_0 +double_0) +double_0 (doubles +double_0 (vec-length (nums-sub to from)))))

(defun member-round (pts kind)
	; (member-round pts kind) -> ((d drop kind from to) ...)
	;a section of points (d drop), counter clockwise across and up, each
	;its kind and how far round it its edge goes from and to
	(defq n (length pts) round +double_0)
	(map (lambda ((d drop))
			(bind '(d1 drop1) (elem-get pts (% (inc (!)) n)))
			(defq dd (- d1 d) dy (- drop1 drop) from round)
			(setq round (+ round (sqrt (+ (* dd dd) (* dy dy)))))
			(list d drop kind from round))
		pts))

(defun member-box (s from to wide deep up kind attrs)
	; (member-box s from to wide deep up kind attrs)
	;a box section from to to, so wide across and deep up, its ends capped,
	;into the solid s
	(defq hw (* wide +double_1/2) hd (* deep +double_1/2)
		member_section (member-round (list (list hw (neg hd)) (list (neg hw) (neg hd)) (list (neg hw) hd) (list hw hd)) kind))
	(sweep-along s (member-spine from to up) 0 1 (lambda (i) member_section) attrs))

(defun member-tube (s from to radius sides up kind attrs)
	; (member-tube s from to radius sides up kind attrs)
	;a tube from to to, of a section of so many sides round, its ends
	;capped, into the solid s
	(defq member_section (member-round (map! (lambda ()
				(defq a (/ (* +double_2pi (n2d (!))) (n2d sides)))
				(list (* radius (cos a)) (neg (* radius (sin a)))))
			'() 0 sides) kind))
	(sweep-along s (member-spine from to up) 0 1 (lambda (i) member_section) attrs))

;module
(export-symbols '(member-spine member-round member-box member-tube))
(env-pop)
