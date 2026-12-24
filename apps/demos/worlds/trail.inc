;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the light a ball leaves behind it on a grid, in Worlds: a ribbon that
; stands on the floor all along its way, some cells long, less if the ball is
; slow or stands, and at its end goes down into it
;
; It is a list of the places it has been, no nearer to each other than they
; need be, each with when that was, how far it had come and is it joined to the one before: a ball
; that jumps leaves none between. What is drawn is an instance for each two
; that are joined, (trail-pieces), of the mesh (trail-mesh), by
; ./trail_vertex.shader.
;
; It goes where the ball does, up over a bridge, down a pipe, and thrown
; through the air, held square to the way it goes. It is as tall as the ball, and comes up to the middle of it,
; where it leaves it, and lower the older it is,
; as a ribbon is that is drawn along: so where the ball turns back over it, or
; goes across it, what is new lies over what is old.
;
;	(setq trail (trail-on trail at seconds))
;	(trail-pieces trail at seconds)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a place it has been: east, up and south, when, seconds, how far it had come,
;cells, and is it joined to the one before; and a part of what is drawn, the
;glow about it, a side of it, and its top
(enums +trailed 0
	(enum x y z when gone joined))
(enums +trail_part 0
	(enum glow side top))

(import "lib/math/vector.inc")
(import "lib/consts/numbers.inc")

;module
(env-push)

(defq ;how long it lasts, seconds, how long it is, cells, how far apart its places are, and how far
	;is a jump
	+trail_life (n2d 6) +trail_long +double_4 +trail_apart +double_1/20 +trail_gap +double_1/2
	;how many of the last are smoothed, no further than the ball is big
	+trail_bent 4)

(defun trail-far (place at)
	; (trail-far place at) -> double
	;from a place of it to where the ball is
	(vec-length (nums-sub (slice at 0 3) (doubles (first place) (second place) (third place)))))

(defun trail-rest (place seconds gone)
	; (trail-rest place seconds gone) -> double
	;how much of a place is left now the ball has come so far, from 1 where
	;the ball is to 0 at its end, whichever of its time and its length is out
	;first
	(- +double_1 (max (/ (- seconds (elem-get place +trailed_when)) +trail_life)
		(/ (- gone (elem-get place +trailed_gone)) +trail_long))))

(defun trail-smooth (trail)
	; (trail-smooth trail) -> trail
	;the last places but the very last each moved a half of the way to the
	;middle of those by it, so a ball that is thrown back leaves a bend, not a
	;corner. They are still by the ball, so none is seen to move
	(defq i (dec (length trail)) least (max 1 (- i +trail_bent)))
	(while (> (-- i) least)
		(defq was (elem-get trail (dec i)) place (elem-get trail i) next (elem-get trail (inc i)))
		(and (elem-get place +trailed_joined) (elem-get next +trailed_joined)
			(elem-set trail i (cat (map! (lambda (a b c) (* +double_1/4 (+ a b b c))) (list was place next) 0 +trailed_when (list)) (slice place +trailed_when -1)))))
	trail)

(defun trail-on (trail at seconds)
	; (trail-on trail at seconds) -> trail
	;the ball at a place now: one more, if it is far enough from the last,
	;and those that are too old, let go of
	(defq old 0 far (if (nempty? trail) (trail-far (last trail) at) +trail_gap)
		gone (+ (if (nempty? trail) (elem-get (last trail) +trailed_gone) +double_0) (if (< far +trail_gap) far +double_0)))
	(while (and (< old (length trail)) (<= (trail-rest (elem-get trail old) seconds gone) +double_0)) (++ old))
	(if (> old 0) (setq trail (slice trail old -1)))
	(if (< far +trail_apart) trail
		(trail-smooth (cat trail (list (list (first at) (second at) (third at) seconds gone (< far +trail_gap)))))))

(defun trail-frame (from to frame)
	; (trail-frame from to frame) -> (side up)
	;how it is held where it goes from a place to another: a way level and to
	;its side, or the frame's if it goes all but up or down, and the way over
	;it, square to that and to the way it goes, as it is fixed to the ball
	(defq way (nums-sub (doubles (first to) (second to) (third to)) (doubles (first from) (second from) (third from))) long (vec-length way))
	(cond
		((< long (const (n2d 0.0001))) frame)
		(:t (defq side (doubles (neg (third way)) +double_0 (first way)) level (vec-length side)
				side (if (< level (* long +double_1/5)) (first frame) (nums-scale side (recip level))))
			(list side (vec-norm (vec-cross-3d side way))))))

(defun trail-ahead (places i frame)
	; (trail-ahead places i frame) -> frame
	;how it is to be held where it comes up from under the floor, as it is
	;where the ball then goes off along it, or the frame's if it has not yet
	(defq from (elem-get places i) many (length places) to :nil)
	(while (and (not to) (< (++ i) many) (elem-get (elem-get places i) +trailed_joined))
		(defq next (elem-get places i))
		(if (> (+ (abs (- (first next) (first from))) (abs (- (third next) (third from)))) +trail_apart) (setq to next)))
	(if to (trail-frame (list (first from) (second to) (third from)) to frame) frame))

(defun trail-pieces (trail at seconds)
	; (trail-pieces trail at seconds) -> floats
	;an instance for each two places that are joined, and the ball the last of
	;them: the two, with how much of each is left, and the way to the side and
	;the way up at each, the same for the next one there, so it has no gap in it
	;as it turns. However short it is it comes out of nothing where it begins,
	;and is whole at the ball
	(defq far (if (nempty? trail) (trail-far (last trail) at) +trail_gap)
		places (if (< far +trail_gap) (cat trail (list (list (first at) (second at) (third at) seconds (+ (elem-get (last trail) +trailed_gone) far) :t))) trail)
		gone (if (nempty? places) (elem-get (last places) +trailed_gone) +double_0)
		out (doubles) many (length places) was :nil was_rest +double_0 begun +double_0 was_frame (list (const (doubles +double_1 +double_0 +double_0)) (const (doubles +double_0 +double_1 +double_0))))
	(each (lambda (place)
			(defq i (!) joined (and was (elem-get place +trailed_joined)))
			(unless joined (setq begun (elem-get place +trailed_gone)))
			(defq next (if (< (inc i) many) (elem-get places (inc i)))
				rest (min (trail-rest place seconds gone) (/ (- (elem-get place +trailed_gone) begun) (max +trail_apart (- gone begun))))
				from (if joined was place) to (if (and next (elem-get next +trailed_joined)) next place)
				frame (trail-frame from to (if (> (- (second to) (second from)) +trail_apart) (trail-ahead places i was_frame) was_frame)))
			;turned right about in one, as by a wall: held as it is after
			(if (< (nums-dot (first was_frame) (first frame)) +double_0) (setq was_frame frame))
			(when joined (push out (first was) (second was) (third was) was_rest (first place) (second place) (third place) rest
				(first (first was_frame)) (third (first was_frame)) (first (first frame)) (third (first frame)))
				(each (# (push out (first %0) (second %0) (third %0))) (list (second was_frame) (second frame))))
			(setq was place was_rest rest was_frame frame))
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
(export-symbols '(trail-far trail-ahead trail-rest +trail_long trail-smooth +trail_bent trail-on trail-frame trail-pieces trail-mesh +trail_life +trail_apart +trail_gap))
(env-pop)
