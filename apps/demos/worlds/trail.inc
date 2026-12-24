;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the light a ball leaves behind it on a grid, in Worlds: a ribbon that
; stands on the floor all along its way, from the ball to where it was some
; seconds ago, and there goes down into it
;
; It is a list of the places it has been, no nearer to each other than they
; need be, each with when that was and is it joined to the one before: a ball
; that jumps leaves none between. What is drawn is an instance for each two
; that are joined, (trail-pieces), of the mesh (trail-mesh), by
; ./trail_vertex.shader.
;
; It is as tall as the ball where it leaves it and lower the older it is,
; as a ribbon is that is drawn along: so where the ball turns back over it, or
; goes across it, what is new lies over what is old.
;
;	(setq trail (trail-on trail at seconds))
;	(trail-pieces trail at seconds)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a place it has been: east and south, when, seconds, and is it joined to the
;one before; and a part of what is drawn, its light on the floor, a side of
;it, and its top
(enums +trailed 0
	(enum x z when joined))
(enums +trail_part 0
	(enum floor side top))

;module
(env-push)

(defq ;how long it lasts, seconds, how far apart its places are, and how far
	;is a jump
	+trail_life (n2d 6) +trail_apart +double_1/20 +trail_gap +double_1/2)

(defun trail-far (place at)
	; (trail-far place at) -> double
	;from a place of it to where the ball is
	(defq x (- (first at) (first place)) z (- (third at) (second place)))
	(sqrt (+ (* x x) (* z z))))

(defun trail-on (trail at seconds)
	; (trail-on trail at seconds) -> trail
	;the ball at a place now: one more, if it is far enough from the last,
	;and those that are too old, let go of
	(defq gone 0)
	(while (and (< gone (length trail)) (>= (- seconds (elem-get (elem-get trail gone) +trailed_when)) +trail_life)) (++ gone))
	(if (> gone 0) (setq trail (slice trail gone -1)))
	(defq far (if (nempty? trail) (trail-far (last trail) at) +trail_gap))
	(if (< far +trail_apart) trail
		(cat trail (list (list (first at) (third at) seconds (< far +trail_gap))))))

(defun trail-side (from to)
	; (trail-side from to) -> (x z)
	;the way to the side of what goes from a place to another
	(defq x (- (first to) (first from)) z (- (second to) (second from)) long (sqrt (+ (* x x) (* z z))))
	(if (< long (const (n2d 0.0001))) (list +double_1 +double_0) (list (/ (neg z) long) (/ x long))))

(defun trail-pieces (trail at seconds)
	; (trail-pieces trail at seconds) -> floats
	;an instance for each two places that are joined, and the ball the last of
	;them: the two, and the way to the side at each, the same for the next one
	;there, so it has no gap in it as it turns
	(defq places (if (and (nempty? trail) (< (trail-far (last trail) at) +trail_gap))
			(cat trail (list (list (first at) (third at) seconds :t))) trail)
		out (doubles) many (length places) was :nil was_side :nil)
	(each (lambda (place)
			(defq i (!) joined (and was (elem-get place +trailed_joined)) next (if (< (inc i) many) (elem-get places (inc i)))
				side (trail-side (if joined was place) (if (and next (elem-get next +trailed_joined)) next place)))
			(if joined (push out (first was) (second was) (third was) (first place) (second place) (third place)
				(first was_side) (second was_side) (first side) (second side)))
			(setq was place was_side side))
		places)
	(nums-convert out (floats)))

(defun trail-mesh (parts)
	; (trail-mesh parts) -> floats
	;the corners of parts of a piece of it: how far along it, to which side,
	;how high up it, and which part
	(defq out (doubles))
	(each (lambda ((part from to low high))
			(each (lambda ((along v))
					(push out (n2d along) (if (= v 0) (n2d from) (n2d to)) (if (= v 0) (n2d low) (n2d high)) (n2d part)))
				'((0 0) (1 0) (1 1) (0 0) (1 1) (0 1))))
		parts)
	(nums-convert out (floats)))

;module
(export-symbols '(trail-far trail-on trail-side trail-pieces trail-mesh +trail_life +trail_apart +trail_gap))
(env-pop)
