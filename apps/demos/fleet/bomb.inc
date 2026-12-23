;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the black hole bomb: what the energy cells you gather go to.
; Charged, held on what you would hit till it goes, it is a hole a few
; metres across, one at once.
;
; It is pulled by all that stands of each ship, a section at a time, the
; bigger the more, and by nothing that has gone. Once it has met one it
; goes right through and out, swings round and comes back through another
; section, +hole_passes times, what it has broken loose drawn after it;
; then, slowed by all it goes through, it stays, and moves on to what is
; left. It bites as it goes,
; +hole_bite apart, and what it has broken loose falls in, round and in,
; (. wreck :draw_in). It begins small and hot; each piece it eats makes it
; bigger and cooler; and it burns away, the smaller the faster, till it
; goes off.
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
	;as it goes off, metres from its middle to its edge; what a piece eaten
	;adds; and how fast it burns away, a metre big, and however big
	+hole_first +double_3 +hole_most (n2d 12) +hole_least +double_1 +hole_fed (n2d 0.004)
	+hole_burn (n2d 0.2) +hole_fade (n2d 0.08)
	;how hard a section pulls it, a metre of its size, how near is no
	;nearer, how fast it may go, and the share of that a second it loses
	;in what it goes through
	+hole_pull (n2d 9000) +hole_soft (n2d 60) +hole_fast (n2d 220) +hole_drag (n2d 1.0)
	;how long between bites, or as long as it takes to fly as far as one
	;reaches, and how far that is past its edge
	+hole_bite (n2d 0.3) +hole_reach +double_8
	;how much further the next reaches after one that broke nothing, and
	;the most, so it eats out all round it till a section has gone
	+hole_hunger +double_3 +hole_hungry (n2d 24)
	;how hungry it goes on to another section, how hard, metres a second
	;squared, less this near its middle, and how near is no nearer as it
	;picks one; and how many pieces eaten between two bites is not little
	+hole_restless (n2d 18) +hole_goes (n2d 30) +hole_there (n2d 20) +hole_near (n2d 15) +hole_meal 4
	;how many times it goes through before it stays; how hard it is swung
	;round to the section it is to go through next, metres a second
	;squared, and the share a second of how fast it goes wide of that it
	;loses as it comes in, so it does not miss; how far past the middle
	;of one it goes before the next; and how fast it swerves wide as it
	;goes on to that, any way, so it comes out of a long ship
	+hole_passes 8 +hole_swing (n2d 110) +hole_true (n2d 0.8) +hole_past (n2d 150) +hole_swerve (n2d 110)
	;how slow is at rest, and how little pull, metres a second squared, is
	;none
	+hole_slow (n2d 4) +hole_even +double_3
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
	(def this :at at :vel vel :size +hole_first :bite +double_0 :hunger +double_0 :fed 0 :goal :nil :been (list) :passes +hole_passes :leg :to)

	(defmethod :heat ()
		; (. hole :heat) -> double
		;how hot it is, 1 as it goes, less as it grows
		(min +double_1 (/ +hole_first (get :size this))))

	(defmethod :eaten (n)
		; (. hole :eaten n) -> hole
		;so many pieces gone into it
		(def this :fed (+ (get :fed this) n) :size (min +hole_most (+ (get :size this) (* +hole_fed (n2d n)))))
		this)

	(defmethod :within (pulls far)
		; (. hole :within pulls far) -> :t | :nil
		;is it in the box of any of what pulls it, or so near one
		(defq at (get :at this))
		(some (lambda ((mid big lo hi frame reach &ignore))
				(and (> big +double_0) (< (vec-dist at mid) (+ reach far))
					(< (vec-dist (defq p (frame-in at frame)) (nums-max lo (nums-min hi p))) far)))
			pulls))

	(defmethod :step (dt pulls)
		; (. hole :step dt pulls) -> :bites | :flies | :gone
		;it moved on, pulled by what stands, (pull ...), (hole-pull), slowed
		;in it, and burnt away a little; does it bite now, in one, or
		;settled, or is it so small it goes off
		(defq at (get :at this) vel (get :vel this) size (get :size this) inside (. this :within pulls size) passing (> (get :passes this) 0))
		;met the first of it: the first pass
		(and passing inside (not (get :goal this)) (. this :goes pulls))
		(cond
			((and passing (defq goal (get :goal this)))
				;through the section it is at, and past it, the next
				(defq way (nums-sub goal at) far (vec-length way) way (vec-norm way) closing (nums-dot vel way))
				(if (> closing +double_0)
					(setq vel (nums-add (nums-scale way closing)
						(nums-scale (nums-sub vel (nums-scale way closing)) (max +double_0 (- +double_1 (* dt +hole_true)))))))
				(setq vel (nums-add vel (nums-scale way (* dt +hole_swing))))
				;the pass is over once it is far enough past, or turns back
				(case (get :leg this)
					(:to (if (> closing +double_0) (def this :leg :in)))
					(:in (if (< closing +double_0) (def this :leg :out)))
					(:t (when (or (> far +hole_past) (> closing +double_0))
						(def this :passes (dec (get :passes this)) :leg :to)
						(. this :goes pulls)
						(defq side (vec-cross-3d (vec-norm (nums-sub (get :goal this) at)) (rnd-way)))
						(setq vel (nums-add vel (nums-scale side +hole_swerve)))))))
			((defq goal (get :goal this))
				;settled in a ship, at the section it went for
				(defq way (nums-sub goal at))
				(setq vel (nums-scale (nums-add vel (nums-scale way (/ (* dt +hole_goes) (max +hole_there (vec-length way)))))
					(max +double_0 (- +double_1 (* dt +hole_drag))))))
			(:t (defq was vel)
				(each (lambda ((mid big &ignore))
						(defq way (nums-sub mid at) far2 (+ (nums-dot way way) (const (* +hole_soft +hole_soft))))
						(setq vel (nums-add vel (nums-scale way (/ (* dt +hole_pull big) (* far2 (sqrt far2)))))))
					pulls)
				;at rest where all that pulls it is even
				(and (< (vec-length vel) +hole_slow) (< (vec-dist vel was) (* dt +hole_even)) (. this :goes pulls))))
		(and inside (not passing) (setq vel (nums-scale vel (max +double_0 (- +double_1 (* dt +hole_drag))))))
		(if (> (defq fast (vec-length vel)) +hole_fast) (setq vel (nums-scale vel (/ +hole_fast fast))))
		(setq size (- size (* dt (+ +hole_fade (/ +hole_burn (* size size))))))
		(def this :at (nums-add at (nums-scale vel dt)) :vel vel :size size :hunger (max +double_0 (- (get :hunger this) (* dt (vec-length vel)))) :bite (- (get :bite this) (/ dt +hole_bite) (/ (* dt (vec-length vel)) (+ size +hole_reach))))
		(cond
			((<= size +hole_least) :gone)
			((and (<= (get :bite this) +double_0) (or (and (get :goal this) (not passing)) (. this :within pulls size)))
				(def this :bite +double_1)
				:bites)
			(:flies)))

	(defmethod :goes (pulls)
		; (. hole :goes pulls) -> hole
		;off to the section that pulls it the most, but none it has been to
		;till it has been to them all
		(defq at (get :at this) best +double_0 been (get :been this) to :nil)
		(each (lambda ((mid big &ignore))
				(and (> (defq pull (/ big (max +hole_near (vec-dist mid at)))) best)
					(not (some (# (eql %0 mid)) been))
					(setq best pull to mid)))
			pulls)
		(if to (push been to) (def this :been (list)))
		(def this :goal (ifn to (get :goal this)) :hunger +double_0)
		this)

	(defmethod :reach ()
		; (. hole :reach) -> double
		;how far a bite of it reaches
		(+ (get :size this) +hole_reach (get :hunger this)))

	(defmethod :bitten (pulls)
		; (. hole :bitten pulls) -> hole
		;a bite done: with but little eaten since the last, the next reaches
		;further, till it has flown as far on; and with little for long, it
		;goes for another section, (:goes), and stays there while it eats
		(when (< (get :fed this) +hole_meal)
			(def this :hunger (min +hole_hungry (+ (get :hunger this) +hole_hunger)))
			(and (= (get :passes this) 0) (>= (get :hunger this) +hole_restless) (. this :goes pulls)))
		(def this :fed 0)
		this)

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
(export-symbols '(hole-pull hole-pull-moved +hole_first +hole_most +hole_passes))
(export-classes '(Hole))
(env-pop)
