;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the black hole bomb: what the energy cells you gather go to.
; Charged, held on what you would hit till it goes, it is a hole a few
; metres across, one at once.
;
; It goes for the section it is fired at, (:locks), of a ship or of the
; station, and goes with that as the ring turns. Fired at nothing it is
; pulled by all that stands, a section at a time, the bigger the more, and
; by nothing that has gone. Once it has met one it goes right through and
; out, swings round and comes back, +hole_each times through each section,
; biting as it goes; then on to the next, +hole_passes in all, and the last
; time what is left of that section falls in after it, (:spent),
; (. wreck :crush), and it closes and goes off. It goes slowly, so it is
; somewhere to aim: what is shot past it is turned in to it, and to what of
; a ship is between. What is loose falls in, round and in,
; (. wreck :draw_in). It begins small and hot; what it eats makes it
; bigger and cooler.
;
; What flies by it, a bolt or a missile, goes round it, (:bend), as fast
; as it was.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/math/vector.inc")
(import "lib/math/random.inc")
(import "lib/class/struct.inc")
(import "apps/demos/fleet/frame.inc")

;what pulls it, a section of a ship: its middle in the world; how hard,
;its size, a cube's side, by how much of it is left; its box, and the
;frame that is in, (frame-in); how far its corners are from its middle;
;the ship and which section of it; how hard as it was built, and how many
;parts it had, 0 till that is asked
(enums +pull 0
	(enum at big lo hi frame reach ship sect built parts))

;module
(env-push)

(defq ;how big the hole is as it goes, how big it may get, and how big it is
	;as it goes off, metres from its middle to its edge; what a part eaten
	;adds; how fast it burns away, a metre big, and however big, and how
	;much faster with nothing to eat; and how
	;fast it closes once it is done, metres a second
	+hole_first +double_3 +hole_most (n2d 14) +hole_least +double_1 +hole_fed (n2d 0.002)
	+hole_burn (n2d 0.0125) +hole_fade (n2d 0.005) +hole_starved (n2d 16) +hole_close +double_8
	;with nothing it was fired at: how hard a section pulls it, a metre of
	;its size, how near is no nearer; how slow is at rest, and how little
	;pull, metres a second squared, is none
	+hole_pull (n2d 9000) +hole_soft (n2d 60) +hole_slow (n2d 4) +hole_even +double_3
	;how fast it may go, and through a section, slowing to that from so far
	;off, a metre a second more a metre; how long between bites, or as long as it takes to
	;fly as far as one reaches, and how far that is past its edge
	+hole_fast (n2d 260) +hole_through (n2d 55) +hole_ease (n2d 120) +hole_bite (n2d 0.3) +hole_smash (n2d 15)
	;how many times it goes through in all, and through each section; how
	;hard it is swung round to the one it is to go through next, metres a
	;second squared, and the share a second of how fast it goes wide of
	;that it loses as it comes in, so it does not miss, more of it the
	;first time, at what it was fired at; how far past the middle of one it
	;goes before the next; and how fast it swerves wide as it goes on to
	;that, any way, so it comes out of a long ship
	+hole_passes 14 +hole_each 7 +hole_swing (n2d 14) +hole_true (n2d 1.2) +hole_truer +double_4 +hole_past (n2d 110) +hole_swerve (n2d 32)
	;how far off the next may be, and how near is no nearer as it picks one
	+hole_next (n2d 500) +hole_near (n2d 15)
	;how near the box of a section what it is fired at is, to be of it
	+hole_lock (n2d 40)
	;how far off a shot is turned, of its size, and how hard
	+hole_bends (n2d 40) +hole_turns (n2d 9000))

(defun hole-pull (box frame ship sect)
	; (hole-pull box frame ship sect) -> pull
	;what a section of a ship, whole, is to a hole, by its box, (lo hi)
	(bind '(lo hi) box)
	(defq d (nums-sub hi lo) half (nums-scale d +double_1/2) big (exp (/ (log (* (first d) (second d) (third d))) +double_3)))
	(list (frame-out (nums-add lo half) frame) big lo hi frame (vec-length half) ship sect big 0))

(defun hole-pull-moved (pull now)
	; (hole-pull-moved pull now) -> pull
	;its ship's frame where it is now: its middle is the one doubles still,
	;so a hole that has gone for it, (:goes), goes after it
	(enum-bind +pull pull at lo hi)
	(nums-add (frame-out (nums-scale (nums-add lo hi) +double_1/2) now) (const (doubles +double_0 +double_0 +double_0)) at)
	(elem-set pull +pull_frame now)
	pull)

(defclass Hole (at vel) :nil
	; (Hole at vel) -> hole
	;a hole at a place in the world, flying so fast
	(def this :at at :vel vel :size +hole_first :bite +double_0 :goal :nil :been (list) :passes +hole_passes :leg :to :was :nil :clear +double_0 :spent :nil)

	(defmethod :heat ()
		; (. hole :heat) -> double
		;how hot it is, 1 as it goes, less as it grows
		(min +double_1 (/ +hole_first (get :size this))))

	(defmethod :eaten (n)
		; (. hole :eaten n) -> hole
		;so many parts gone into it
		(def this :size (min +hole_most (+ (get :size this) (* +hole_fed (n2d n)))))
		this)

	(defmethod :within (pulls far)
		; (. hole :within pulls far) -> :t | :nil
		;is it in the box of any of what pulls it, or so near one
		(defq at (get :at this))
		(some (lambda ((mid big lo hi frame reach &ignore))
				(and (> big +double_0) (< (vec-dist at mid) (+ reach far))
					(< (vec-dist (defq p (frame-in at frame)) (nums-max lo (nums-min hi p))) far)))
			pulls))

	(defmethod :locks (pulls to)
		; (. hole :locks pulls to) -> :t | :nil
		;as it is fired: the section a place is on is what it goes for, of
		;those whose box is no further than +hole_lock from it the nearest;
		;or if there is none, straight there, pulled by nothing till then
		(defq best +hole_lock goal :nil)
		(each (lambda ((mid big lo hi frame reach &ignore))
				(and (> big +double_0) (< (vec-dist to mid) (+ reach best))
					(< (defq far (vec-dist (defq p (frame-in to frame)) (nums-max lo (nums-min hi p)))) best)
					(setq best far goal mid)))
			pulls)
		(cond
			(goal (push (get :been this) goal) (def this :goal goal) :t)
			(:t (def this :clear (vec-dist to (get :at this))) :nil)))

	(defmethod :step (dt pulls)
		; (. hole :step dt pulls) -> :bites | :flies | :gone
		;it moved on: through what it goes for, out and round, or pulled by
		;what stands, (pull ...), (hole-pull), till it meets one; and burnt
		;away a little; does it bite now, in one, or is it so small it goes
		;off
		(defq at (get :at this) vel (get :vel this) size (get :size this) inside (. this :within pulls size) goal (get :goal this)
			;how fast what it goes for goes itself, as the ring turns: all the
			;rest is as seen from that
			flow (if (and goal (defq was_at (get :was this))) (nums-scale (nums-sub goal was_at) (/ +double_1 dt)) (const (doubles +double_0 +double_0 +double_0)))
			vel (nums-sub vel flow))
		(def this :clear (max +double_0 (- (get :clear this) (* dt (vec-length vel)))))
		;met the first of it: the first pass
		(and inside (not goal) (. this :goes pulls) (setq goal (get :goal this)))
		(cond
			((= (get :passes this) 0))
			(goal
				;through the section it is at, and past it, the next
				(defq way (nums-sub goal at) far (vec-length way) way (vec-norm way) closing (nums-dot vel way))
				(if (> closing +double_0)
					(setq vel (nums-add (nums-scale way closing)
						(nums-scale (nums-sub vel (nums-scale way closing)) (max +double_0 (- +double_1 (* dt (if (= (get :passes this) +hole_passes) +hole_truer +hole_true))))))))
				(setq vel (nums-add vel (nums-scale way (* dt +hole_swing))))
				;the pass is over once it is far enough past, or turns back
				(case (get :leg this)
					(:to (if (> closing +double_0) (def this :leg :in)))
					(:in (when (< closing +double_0)
						(def this :leg :out)
						;at the middle of the last the last time: the rest of it falls in
						(if (= (get :passes this) 1) (def this :spent (some (# (if (eql (first %0) goal) %0)) pulls)))))
					(:t (when (or (> far +hole_past) (> closing +double_0))
						(def this :passes (dec (get :passes this)) :leg :to)
						(and (> (get :passes this) 0) (= (% (get :passes this) +hole_each) 0) (. this :goes pulls))
						(defq side (vec-cross-3d (vec-norm (nums-sub (get :goal this) at)) (rnd-way)))
						(setq vel (nums-add vel (nums-scale side +hole_swerve)))))))
			((> (get :clear this) +double_0))
			(:t (defq was vel)
				(each (lambda ((mid big &ignore))
						(defq way (nums-sub mid at) far2 (+ (nums-dot way way) (const (* +hole_soft +hole_soft))))
						(setq vel (nums-add vel (nums-scale way (/ (* dt +hole_pull big) (* far2 (sqrt far2)))))))
					pulls)
				;at rest where all that pulls it is even
				(and (< (vec-length vel) +hole_slow) (< (vec-dist vel was) (* dt +hole_even)) (. this :goes pulls))))
		(defq fast (vec-length vel) most (if goal (min +hole_fast (+ +hole_through (max +double_0 (- (vec-dist goal at) +hole_ease)))) +hole_fast))
		(if (> fast most) (setq vel (nums-scale vel (/ most fast)) fast most))
		(setq size (- size (* dt (if (= (get :passes this) 0) +hole_close (* (if goal +double_1 +hole_starved) (+ +hole_fade (/ +hole_burn (* size size))))))))
		(def this :at (nums-add at (nums-scale (nums-add vel flow) dt)) :vel (nums-add vel flow) :size size
			:was (if (eql goal (get :goal this)) (if goal (cat goal))) :bite (- (get :bite this) (/ dt +hole_bite) (/ (* dt fast) (+ size +hole_smash))))
		(cond
			((<= size +hole_least) :gone)
			((and (<= (get :bite this) +double_0) (> (get :passes this) 0) (. this :within pulls size))
				(def this :bite +double_1)
				:bites)
			(:flies)))

	(defmethod :goes (pulls)
		; (. hole :goes pulls) -> :t | :nil
		;off to the section that pulls it the most, no further than
		;+hole_next, and none it has been through; or it is done
		(defq at (get :at this) best +double_0 been (get :been this) to :nil)
		(each (lambda ((mid big &ignore))
				(and (> (defq pull (/ big (max +hole_near (defq far (vec-dist mid at))))) best) (< far +hole_next)
					(not (some (# (eql %0 mid)) been))
					(setq best pull to mid)))
			pulls)
		(cond
			(to (push been to) (def this :goal to) :t)
			(:t (def this :passes 0) :nil)))

	(defmethod :spent ()
		; (. hole :spent) -> :nil | pull
		;what it has just gone through for the last time, once
		(defq pull (get :spent this))
		(def this :spent :nil)
		pull)

	(defmethod :reach ()
		; (. hole :reach) -> double
		;how far a bite of it reaches
		(+ (get :size this) +hole_smash))

	(defmethod :bend (at vel dt)
		; (. hole :bend at vel dt) -> :nil | vel | :in
		;the velocity of a shot at a place after it has flown on past it so
		;long, turned toward it, as fast as it was; :nil if it is too far
		;off to be turned; :in if it has gone in
		(defq way (nums-sub (get :at this) at) far (vec-length way) size (get :size this))
		(cond
			((> far (* size +hole_bends)) :nil)
			((< far size) :in)
			(:t (defq fast (vec-length vel))
				(nums-scale (vec-norm (nums-add vel (nums-scale way (/ (* dt +hole_turns size fast) (* far far far))))) fast))))
	)

;module
(export-symbols '(hole-pull hole-pull-moved +hole_first +hole_most +hole_passes +hole_each))
(export-classes '(Hole))
(env-pop)
