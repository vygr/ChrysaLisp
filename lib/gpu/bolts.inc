;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; bolts of light and missiles, what a game's guns fire, and the trail
; a motor leaves
;
; A bolt is a box, or of any number of sides, 3 a triangle, 6 a hexagon,
; a unit out across and up, along from 0, its head, to minus 1, its tail,
; (bolt-verts), glowing of itself, white hot at its head, bolt_lit.shader:
; a laser's, an enemy's, a streak coming down. A missile is six sided, or
; as many as asked, its nose at 0, (missile-verts), white hot at its tail,
; its motor. (bolt-draw) places either along the way it flies, a side of
; it square to the eye, or turned about its way by an angle, so one rifled
; spins, clockwise or the other way as the angle grows or lessens. Behind
; a missile, or an engine, go specks of lib/gpu/particles.inc, seen
; through, +trail_files, the colour hot and most how much of what is
; behind one it hides. In a frame whose depth is reversed, (defreversed),
; the +..._reversed_files draw them. Either flies to its target straight,
; or lobbed on an arc that lands there, (arc-to), where it is and how
; fast (arc-at) and (arc-vel), its trail (arc-trail); at what moves it is
; sent to where that will be, (lead-at). What they hit is the app's.
;
;	(. render :mesh +mesh_bolt (bolt-verts 3) (first +bolt_files))
;	(. render :mesh +mesh_missile (missile-verts) (first +bolt_files))
;	(bolt-draw +mesh_bolt lens eye at way wide long colour +bolt_files (* spin age))
;	(bolt-draw +mesh_missile lens eye at way wide long colour +bolt_files (* spin age) +double_-1)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/matrix.inc")
(import "././mesh/member.inc")
(import "./particles.inc")

;module
(env-push)

(defq +bolt_files ''("lib/gpu/shaders/part_vertex.shader" "lib/gpu/shaders/bolt_lit.shader")
	+bolt_reversed_files ''("lib/gpu/shaders/part_reversed_vertex.shader" "lib/gpu/shaders/bolt_lit.shader")
	+trail_files `'(,+particle_vertex "lib/gpu/shaders/trail_lit.shader")
	+trail_reversed_files `'(,+particle_reversed_vertex "lib/gpu/shaders/trail_lit.shader")
	;where along a missile its body begins and ends, and how wide its tail is
	+missile_body (n2d -0.3) +missile_tail (n2d -0.85) +missile_end (n2d 0.55))

(defun streak-side (to way)
	; (streak-side to way) -> doubles
	;the unit side of a streak along way seen from the eye, square to both
	;the line to it and its way; any side square to way where the two are one
	;line, a bolt of your own seen from the cockpit
	(vec-unit (vec-cross-3d to way)
		(vec-unit (vec-cross-3d way (const (doubles +double_1 +double_0 +double_0)))
			(const (doubles +double_0 +double_1 +double_0)))))

(defun bolt-verts (&optional sides)
	; (bolt-verts [sides]) -> floats
	;a bolt, a box a unit out across and up, or of so many sides a unit
	;round, 3 a triangle, 6 a hexagon, along from 0 to minus 1, each
	;corner where it is, 1 and its normal, lib/mesh/member.inc's
	(defq s (solid-make) from (const (doubles +double_0 +double_0 +double_0)) to (const (doubles +double_0 +double_0 +double_-1))
		up (const (doubles +double_0 +double_1 +double_0)) bare (const (lambda (&ignore) (doubles))))
	(if sides
		(member-tube s from to +double_1 sides up +double_0 bare)
		(member-box s from to +double_2 +double_2 up +double_0 bare))
	(nums-convert (solid-verts s) (floats)))

(defun missile-verts (&optional sides)
	; (missile-verts [sides]) -> floats
	;a missile, six sided or as many as asked, a unit round, its nose's
	;point at 0, the body from +missile_body to +missile_tail and the tail
	;narrowed to +missile_end at minus 1, closed; each face flat, a corner
	;where it is, 1 and its normal, three to a triangle, counter clockwise
	;from outside
	(setd sides 6)
	(defq out (list) rings (list (list +double_0 +double_0) (list +missile_body +double_1)
			(list +missile_tail +double_1) (list +double_-1 +missile_end))
		ring (lambda ((z r) j) (defq a (+ (/ (* +double_2pi (n2d j)) (n2d sides)) (/ +double_pi (n2d sides))))
			(doubles (* r (cos a)) (* r (sin a)) z))
		tri (lambda (a b c)
			;the normal, turned out from the axis if it is not
			(defq n (vec-unit (vec-cross-3d (nums-sub b a) (nums-sub c a)) (const (doubles +double_0 +double_0 +double_-1)))
				mid (nums-scale (nums-add a (nums-add b c)) (const (/ +double_1 +double_3))))
			(defq order (list a b c))
			(when (< (nums-dot n (doubles (first mid) (second mid) (+ (third mid) +double_1/2))) +double_0)
				(setq n (nums-scale n +double_-1) order (list a c b)))
			(each (lambda (p) (push out (first p) (second p) (third p) +double_1 (first n) (second n) (third n))) order)))
	(each (lambda (r0 r1)
			(times sides
				(defq j (!) p0 (ring r0 j) p1 (ring r0 (inc j)) q0 (ring r1 j) q1 (ring r1 (inc j)))
				(if (> (second r0) +double_0) (tri p0 q0 p1))
				(tri p1 q0 q1)))
		(slice rings 0 3) (slice rings 1 -1))
	;the tail's end
	(times sides (tri (doubles +double_0 +double_0 +double_-1) (ring (last rings) (inc (!))) (ring (last rings) (!))))
	(nums-convert (apply (const doubles) out) (floats)))

(defun bolt-draw (mesh lens eye at way wide long colour files &optional angle tip)
	; (bolt-draw mesh lens eye at way wide long colour files [angle tip]) -> draw
	;a bolt or a missile, its head at a place, going along the unit way, so
	;wide and long: turned about its way by angle, so one rifled spins as
	;it flies, angle its rate by its age, clockwise seen from behind it if
	;more than 0 and the other way if less, or if none a side of it square
	;to the eye; white hot at its head, or at its tail, a missile's motor,
	;if tip is -1, nowhere if 0. Its own x y z are the world's way round,
	;so its faces are not turned inside out
	(defq side (streak-side (if angle (const (doubles +double_0 +double_0 +double_0)) (nums-sub at eye)) way) up (vec-cross-3d way side) half (* wide +double_1/2))
	(when angle
		(defq c (cos angle) s (sin angle) turned (nums-add (nums-scale side c) (nums-scale up s)))
		(setq up (nums-sub (nums-scale up c) (nums-scale side s)) side turned))
	(list mesh
		(list (list 'model (mat4x4-axes (nums-scale side half) (nums-scale up half) (nums-scale way long) at))
			(list 'lens lens))
		(list (list 'colour colour) (list 'eye eye) (list 'tip (ifn tip +double_1))) '() files))

(defun arc-to (from to speed &optional pull far)
	; (arc-to from to speed [pull far]) -> (vel took)
	;the flight from a place to another, how fast it is launched and how
	;long it takes: straight at a speed, or lobbed if pulled all the way by
	;pull, a velocity a second, launched so it lands there, the further the
	;higher; as long in the air as that is far, faster beyond far, if
	;given, by the root of how much further, so one sent a long way is not
	;lobbed too high nor long
	(defq way (nums-sub to from) how_far (vec-length way)
		took (max (const (n2d 0.01)) (/ how_far speed (if far (sqrt (max +double_1 (/ how_far far))) +double_1))))
	(if pull (setq way (nums-sub way (nums-scale pull (* +double_1/2 took took)))))
	(list (nums-scale way (/ +double_1 took)) took))

(defun lead-at (at vel from speed &optional far)
	; (lead-at at vel from speed [far]) -> doubles
	;where to send a shot from a place at what is somewhere, going so fast:
	;where it will be as the shot gets there, twice worked out, the second
	;from the first; as long in the air as (arc-to), straight or lobbed
	(defq to at)
	(times 2 (setq to (nums-add at (nums-scale vel (second (arc-to from to speed :nil far))))))
	to)

(defun arc-at (from vel pull t)
	; (arc-at from vel pull t) -> doubles
	;where one launched from a place is after t seconds, pull :nil if
	;straight
	(defq at (nums-add from (nums-scale vel t)))
	(if pull (nums-add at (nums-scale pull (* +double_1/2 t t))) at))

(defun arc-vel (vel pull t)
	; (arc-vel vel pull t) -> doubles
	;how fast it goes then
	(if pull (nums-add vel (nums-scale pull t)) vel))

(defun arc-trail (from vel pull t dt seconds long apart most size)
	; (arc-trail from vel pull t dt seconds long apart most size) -> pieces
	;the specks its motor leaves in the last dt of the t it has flown,
	;behind its tail, long from its nose, so far apart back along its arc,
	;no more than most, each born as it was there, so big
	(defq dt (min dt t) n (max 1 (min most (n2i (/ (* (vec-length (arc-vel vel pull t)) dt) apart)))) back (/ dt (n2d n)) out (list))
	(times n
		(defq b (* back (n2d (!))) bt (- t b))
		(push out (particle-piece (nums-sub (arc-at from vel pull bt) (nums-scale (vec-norm (arc-vel vel pull bt)) long))
			(const (doubles +double_0 +double_0 +double_0)) (const (doubles +double_0 +double_0 +double_1))
			+double_0 size (- seconds b))))
	out)

;module
(export-symbols '(+bolt_files +bolt_reversed_files +trail_files +trail_reversed_files))
(export-symbols '(streak-side bolt-verts missile-verts bolt-draw arc-to lead-at arc-at arc-vel arc-trail))
(env-pop)
