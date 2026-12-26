;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; track: the way of a track round its wheels, and where its links are along it,
; for a tank, a tracked robot, a conveyor. docs/lisp/mesh.md.
;
; It is all in the one plane, z along and y up, seen with z to the right. The
; way goes clockwise: over the top toward more z and back along the bottom, so a
; machine that goes toward more z has its links go on along the way just as far
; as its wheels have rolled, and those on the ground lie still.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a way: how long it is, its parts, and how far out from its wheels' middles; and
;a part: how far along it begins and how long it is, is it round a wheel, where
;it begins, or that wheel's middle, and the way it goes there
(enums +track_way 0
	(enum long parts out))
(enums +track_part 0
	(enum from far round z y az ay))

;module
(env-push)

(defun track-half (wheels)
	; (track-half wheels) -> wheels
	;those of them, in order along, that a track over them touches, but for the
	;last, that the other half begins with
	(defq out (list))
	(each (lambda (wheel)
			(bind '(z y) wheel)
			(while (and (> (length out) 1) (progn
					(bind '((z0 y0) (z1 y1)) (slice out -3 -1))
					(>= (- (* (- z1 z0) (- y y1)) (* (- y1 y0) (- z z1))) +double_0)))
				(pop out))
			(push out wheel)) wheels)
	(most out))
;module

(defun track-path (wheels out)
	; (track-path ((z y) ...) out) -> way
	;the way round some wheels, doubles, two or more, out from their middles. One
	;that is inside of the others is not touched
	(defq along (sort (cat wheels) (# (cond ((< (first %0) (first %1)) -1) ((> (first %0) (first %1)) 1) (0))))
		ws (cat (track-half along) (track-half (reverse along))) parts (list) all +double_0)
	(each (lambda ((z0 y0))
			(bind '(z1 y1) (elem-get ws (% (inc (!)) (length ws))))
			(bind '(z2 y2) (elem-get ws (% (+ (!) 2) (length ws))))
			(defq dz (- z1 z0) dy (- y1 y0) far (sqrt (+ (* dz dz) (* dy dy))) az (/ dz far) ay (/ dy far)
				ez (- z2 z1) ey (- y2 y1) e (sqrt (+ (* ez ez) (* ey ey)))
				;how far it turns round the next wheel
				turn (acos (max +double_-1 (min +double_1 (/ (+ (* az ez) (* ay ey)) e)))))
			;straight, then round the wheel it comes to
			(push parts (list all far :nil z0 y0 az ay) (list (+ all far) (* turn out) :t z1 y1 az ay))
			(setq all (+ all far (* turn out))))
		ws)
	(list all parts out))

(defun track-at (way s)
	; (track-at way s) -> (z y az ay)
	;where s along a way is, and the way it goes there. Out from the wheels is
	;(neg ay) of z and az of y
	(bind '(& parts out) way)
	(defq got (last parts))
	(some (# (when (< s (+ (first %0) (second %0))) (setq got %0))) parts)
	(bind '(from far round z y az ay) got)
	(defq t (- s from))
	(when round
		(defq a (/ t out) c (cos a) n (sin a))
		(setq az (+ (* (defq was az) c) (* ay n)) ay (- (* ay c) (* was n)) t +double_0))
	(list (+ z (* az t) (* (neg ay) out)) (+ y (* ay t) (* az out)) az ay))

(defun track-links (way many gone)
	; (track-links way many gone) -> ((z y az ay) ...)
	;the middles of so many links, spread evenly along a way, once they have gone
	;so far along it
	(defq all (first way) long (/ all (n2d many)) on (- gone (* long (floor (/ gone long)))))
	(map! (# (track-at way (+ on (* long (n2d (!)))))) '() 0 many))

;module
(export-symbols '(track-path track-at track-links))
(env-pop)
