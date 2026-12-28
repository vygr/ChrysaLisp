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
; a missile go discs of exhaust, (particle-disc-mesh), and behind an
; engine puffs, (particle-puff-mesh), of lib/gpu/particles.inc, seen
; through, +puff_files, puff_lit.shader, the colour colour and most how
; much of what is behind one it hides. In a frame whose depth is reversed, (defreversed),
; the +..._reversed_files draw them. Either flies to its target straight,
; or lobbed on an arc that lands there, (arc-to), where it is and how
; fast (arc-at) and (arc-vel), its trail (arc-trail); at what moves it is
; sent to where that will be, (lead-at). A foe's is for show, most of
; them sent to somewhere just in front of the view, now and then one at
; it, (bolt-mark). What they hit is the app's.
;
;	(. render :mesh +mesh_bolt (bolt-verts 3) (first +bolt_files))
;	(. render :mesh +mesh_missile (missile-verts) (first +bolt_files))
;	(bolt-draw +mesh_bolt lens eye at way wide long colour +bolt_files (* spin age))
;	(bolt-draw +mesh_missile lens eye at way wide long colour +bolt_files (* spin age) +double_-1)
;
; Its glow, softening its edges, is a flat strip facing the eye, wider
; than it and past its ends, its colour fading out, seen through,
; (glow-verts) drawn by (bolt-glow) with +glow_files, after what is not
; seen through.
;
;	(. render :mesh +mesh_glow (glow-verts) (first +glow_files))
;	(bolt-glow +mesh_glow lens eye at way wide long colour +glow_files)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/random.inc")
(import "././math/matrix.inc")
(import "././mesh/member.inc")
(import "./particles.inc")

;module
(env-push)

(defq +bolt_files ''("lib/gpu/shaders/part_vertex.shader" "lib/gpu/shaders/bolt_lit.shader")
	+bolt_reversed_files ''("lib/gpu/shaders/part_reversed_vertex.shader" "lib/gpu/shaders/bolt_lit.shader")
	+puff_files `'(,+particle_vertex ,+particle_puff_lit)
	+puff_reversed_files `'(,+particle_reversed_vertex ,+particle_puff_lit)
	+glow_files ''("lib/gpu/shaders/part_vertex.shader" "lib/gpu/shaders/bolt_glow.shader")
	+glow_reversed_files ''("lib/gpu/shaders/part_reversed_vertex.shader" "lib/gpu/shaders/bolt_glow.shader")
	;how far a glow spreads past its bolt's sides and ends, so much of the
	;bolt's width as it is drawn, so as big as the bolt at any distance,
	;and how much of what is behind it it hides at the bolt's edge, fading
	;out
	+glow_more +double_1 +glow_most (n2d 0.6)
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

(defun glow-verts ()
	; (glow-verts) -> floats
	;a bolt's glow, a flat strip a unit out either side across, along from
	;0 to minus 1, both its faces, each corner where it is, 1 and its normal
	(defq c (lambda (x z y) (list x +double_0 z +double_1 +double_0 y +double_0)))
	(nums-convert (apply (const doubles) (cat
			(c +double_-1 +double_0 +double_1) (c +double_1 +double_-1 +double_1) (c +double_1 +double_0 +double_1)
			(c +double_-1 +double_0 +double_1) (c +double_-1 +double_-1 +double_1) (c +double_1 +double_-1 +double_1)
			(c +double_-1 +double_0 +double_-1) (c +double_1 +double_0 +double_-1) (c +double_1 +double_-1 +double_-1)
			(c +double_-1 +double_0 +double_-1) (c +double_1 +double_-1 +double_-1) (c +double_-1 +double_-1 +double_-1)))
		(floats)))

(defun bolt-glow (mesh lens eye at way wide long colour files &optional most)
	; (bolt-glow mesh lens eye at way wide long colour files [most]) -> draw
	;the glow about a bolt or a missile (bolt-draw) draws at a place, along
	;the unit way, so wide and long, the width it is drawn at that distance:
	;a strip from its tail to its head, each end where it is, so it is as
	;long as the bolt as it is seen, short end on, past each end square to
	;the eye, its colour fading out from the bolt's edge to +glow_more of
	;its width past it, round the line it is seen as, hiding most of what
	;is behind it at the bolt's edge, +glow_most if not said
	(defq mid (nums-sub at (nums-scale way (* long +double_1/2))) to (vec-norm (nums-sub mid eye))
		seen (nums-sub way (nums-scale to (nums-dot way to))) along (vec-length seen)
		inner (* wide +double_1/2) half (+ inner (* wide +glow_more)))
	(defq seg (* long +double_1/2 along) len (+ seg half)
		axis (if (> along (const (n2d 0.001))) (nums-scale seen (/ +double_1 along))
			(vec-norm (vec-cross-3d to (const (doubles +double_1 +double_0 +double_0)))))
		side (vec-norm (vec-cross-3d to axis)) up (vec-cross-3d axis side))
	(list mesh
		(list (list 'model (mat4x4-axes (nums-scale side half) (nums-scale up half)
				(nums-add (nums-scale way long) (nums-scale axis (* half +double_2))) (nums-add at (nums-scale axis half))))
			(list 'lens lens))
		(list (list 'colour colour) (list 'most (ifn most +glow_most)) (list 'half half) (list 'len len) (list 'seg seg) (list 'inner inner)) '() files))

(defun bolt-coming? (eye at way)
	; (bolt-coming? eye at way) -> :t | :nil
	;is a bolt at a place, flying along way, coming toward the eye: its
	;trail then is behind it, further off than its glow, so drawn before
	;it, and one going away the other way round
	(> (nums-dot way (nums-sub eye at)) +double_0))

(defun bolts-draws (shots lens eye files)
	; (bolts-draws shots lens eye files) -> draws
	;shots in flight, a list of (mesh at way wide long colour [angle tip]), each as
	;(bolt-draw) takes them
	(map (lambda ((mesh at way wide long colour &optional angle tip))
			(bolt-draw mesh lens eye at way wide long colour files angle tip)) shots))

(defun bolts-glows (shots mesh lens eye files)
	; (bolts-glows shots mesh lens eye files) -> (going coming)
	;the glow about each of those shots, (bolt-glow), of a mesh of (glow-verts),
	;seen through, so drawn after all that is not: those going away from the eye,
	;drawn before the trails, which are then nearer, and those coming toward it,
	;drawn after, (bolt-coming?)
	(defq going (list) coming (list))
	(each (lambda ((& at way wide long colour &ignore))
			(push (if (bolt-coming? eye at way) coming going) (bolt-glow mesh lens eye at way wide long colour files))) shots)
	(list going coming))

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

(defun arc-trail (out from vel pull t dt gone seconds long apart most size)
	; (arc-trail out from vel pull t dt gone seconds long apart most size) -> gone
	;the discs of exhaust its motor leaves in the last dt of the t it has
	;flown, put in out, (particle-trail) from where its tail was to where
	;it is, gone how far it had gone since the last, behind it long from
	;its nose and as far again as one is big, so seen from behind one is in
	;front of the tail, not in it; the arc of a frame is the line between
	;its ends to the eye. How far it has gone since the last, for the next
	(defq dt (min dt t) t0 (- t dt) back (+ long size))
	(particle-trail out (nums-sub (arc-at from vel pull t0) (nums-scale (vec-norm (arc-vel vel pull t0)) back))
		(nums-sub (arc-at from vel pull t) (nums-scale (vec-norm (arc-vel vel pull t)) back)) gone seconds dt apart most size))

;module
(defun bolt-near (spread)
	; (bolt-near spread) -> doubles
	;how far off a thing a shot at it goes, any way, so far at most
	(nums-scale (rnd-way) (* spread (rnd-unit))))

(defun bolt-past (way least more &optional wander)
	; (bolt-past way least more [wander]) -> doubles
	;how far off an eye that looks along the unit way a shot to be seen,
	;not felt, goes, so it streaks across the view: at random out along
	;the line it looks, least and up to more further, most of them near the
	;least, and about that line by wander at most, none if not said
	(defq r (rnd-unit) out (nums-scale way (+ least (* more r r))))
	(if wander (nums-add out (bolt-near wander)) out))

(defun bolt-mark (way true spread least more &optional wander)
	; (bolt-mark way true spread least more [wander]) -> doubles
	;how far off an eye that looks along the unit way a foe's next shot
	;goes: the share true of them at it, within spread, (bolt-near), the
	;rest across its view, (bolt-past). What moves is led as well, by
	;(lead-at) or the app
	(if (< (rnd-unit) true) (bolt-near spread) (bolt-past way least more wander)))

(export-symbols '(+bolt_files +bolt_reversed_files +puff_files +puff_reversed_files +glow_files +glow_reversed_files))
(export-symbols '(streak-side bolt-verts missile-verts bolt-draw glow-verts bolt-glow bolt-coming? bolts-draws bolts-glows arc-to lead-at arc-at arc-vel arc-trail
	bolt-near bolt-past bolt-mark))
(env-pop)
