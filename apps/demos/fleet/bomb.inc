;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the black hole bomb: what the energy cells you gather go to.
; Charged, held on what you would hit till it goes, it is a hole a few
; metres across, one at once.
;
; It goes for the first ship there is along the line it is fired, or the
; station, a big section of it, (:locks), and goes with that as the ring turns.
; Fired at nothing it is pulled by all that stands, a section at a time,
; the bigger the more, and by nothing that has gone. Once it has met one it
; stays with it: to and fro through it, each time by another place in it,
; biting as it goes, +hole_passes in all, and the last time what is left of
; the section falls in after it, (:spent), (. wreck :crush), and it closes
; and goes off. Only if it has eaten most of one does it go for another, of
; the same ship while there is any. It goes slowly, so it is somewhere to
; aim: what is shot past it is turned in to it, and to what of a ship is
; between. What is loose falls in, round and in, (. wreck :draw_in). It
; begins small and hot; what it eats makes it bigger and cooler.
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
;parts it had, 0 till that is asked; and what ship it was built as part
;of, whatever it has come off as
(enums +pull 0
	(enum at big lo hi frame reach ship sect built parts home))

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
	+hole_fast (n2d 260) +hole_through (n2d 32) +hole_ease (n2d 50) +hole_bite (n2d 1.2) +hole_smash (n2d 15)
	;a bite that brought fewer than so many has it reach so much further
	;the next, and the most of that; and with that much it is starved, and
	;goes for another section, so it is never still in what it has eaten
	+hole_meal 70 +hole_hunger +double_3 +hole_hungry (n2d 25)
	;how many times it goes through; how hard it is swung round to the
	;place it is to go by next, metres a second squared, and the share a
	;second of how fast it goes wide of that it loses as it comes in, so it
	;does not miss, more of it the first time, at what it was fired at; how
	;far past that it goes before the next, and how far from the middle of
	;the section that is, of its half size; and what share is left of one
	;as it goes for another, and how much of one there must be for it to be
	;gone for
	+hole_passes 12 +hole_swing (n2d 14) +hole_true (n2d 1.2) +hole_truer +double_4 +hole_past (n2d 45)
	+hole_stray (n2d 0.55) +hole_left +double_1/2 +hole_whole +double_1/2
	;how far off the next may be, a small ship's length, and how near is no
	;nearer as it picks one
	+hole_next (n2d 250) +hole_near (n2d 15)
	;how near the line it is fired along the box of a section is, to be on
	;it, and how far past the first it meets a bigger of that ship may be;
	;and what share of one is left for it to be there at all
	+hole_lock (n2d 15) +hole_deep (n2d 100) +hole_scrap (n2d 0.1)
	;how far off a shot is turned, of its size, and how hard
	+hole_bends (n2d 40) +hole_turns (n2d 9000))

(defun hole-pull (box frame ship sect &optional home)
	; (hole-pull box frame ship sect [home]) -> pull
	;what a section of a ship, whole, is to a hole, by its box, (lo hi); home
	;the ship it was built as part of, if not that one
	(bind '(lo hi) box)
	(defq d (nums-sub hi lo) half (nums-scale d +double_1/2) big (exp (/ (log (* (first d) (second d) (third d))) +double_3)))
	(list (frame-out (nums-add lo half) frame) big lo hi frame (vec-length half) ship sect big 0 (ifn home ship)))

(defun hole-pull-moved (pull now)
	; (hole-pull-moved pull now) -> pull
	;its ship's frame where it is now: its middle is the one doubles still,
	;so a hole that has gone for it, (:goes), goes after it
	(enum-bind +pull pull at lo hi)
	(nums-add (frame-out (nums-scale (nums-add lo hi) +double_1/2) now) (const (doubles +double_0 +double_0 +double_0)) at)
	(elem-set pull +pull_frame now)
	pull)

(defun hole-whole? (pull)
	; (hole-whole? pull) -> :t | :nil
	;does enough of a section stand for it to be gone for, not only the
	;scraps of one
	(>= (elem-get pull +pull_big) (* +hole_whole (elem-get pull +pull_built))))

(defun hole-there? (pull)
	; (hole-there? pull) -> :t | :nil
	;is there more of a section than scraps
	(>= (elem-get pull +pull_big) (* +hole_scrap (elem-get pull +pull_built))))

(defun hole-along (pull from to)
	; (hole-along pull from to) -> :nil | along
	;how far along the line from a place to one it meets a section's box,
	;+hole_lock bigger each way, 0 to 1, or :nil if it does not
	(enum-bind +pull pull at big lo hi frame)
	(defq a (frame-in from frame) d (nums-sub (frame-in to frame) a) in +double_0 out +double_1)
	(each (lambda (p v l h)
			(setq l (- l +hole_lock) h (+ h +hole_lock))
			(cond
				((>= (abs v) (const (n2d 0.001)))
					(defq t0 (/ (- l p) v) t1 (/ (- h p) v))
					(setq in (max in (min t0 t1)) out (min out (max t0 t1))))
				((not (< l p h)) (setq out +double_-1))))
		a d lo hi)
	(if (<= in out) in))

(defclass Hole (at vel) :nil
	; (Hole at vel) -> hole
	;a hole at a place in the world, flying so fast
	(def this :meal +hole_meal :hunger +double_0 :at at :vel vel :size +hole_first :bite +double_0 :goal :nil :pull :nil :by :nil :been (list) :passes +hole_passes :leg :to :was :nil :clear +double_0 :spent :nil)

	(defmethod :heat ()
		; (. hole :heat) -> double
		;how hot it is, 1 as it goes, less as it grows
		(min +double_1 (/ +hole_first (get :size this))))

	(defmethod :eaten (n)
		; (. hole :eaten n) -> hole
		;so many parts gone into it
		(def this :meal (+ (get :meal this) n) :size (min +hole_most (+ (get :size this) (* +hole_fed (n2d n)))))
		this)

	(defmethod :within (pulls far)
		; (. hole :within pulls far) -> :t | :nil
		;is it in the box of any of what pulls it, or so near one
		(defq at (get :at this))
		(some (lambda ((mid big lo hi frame reach &ignore))
				(and (> big +double_0) (< (vec-dist at mid) (+ reach far))
					(< (vec-dist (defq p (frame-in at frame)) (nums-max lo (nums-min hi p))) far)))
			pulls))

	(defmethod :locks (pulls from to)
		; (. hole :locks pulls from to) -> :t | :nil
		;as it is fired: what it goes for is of the first ship there is on the
		;line from a place to one, or no further than +hole_lock from it, and
		;never what is behind that, however big: the biggest section of it,
		;most of it standing, met by +hole_deep past the first, so not a
		;collar with a hull behind it; if only what is left of some is, the
		;nearest of that ship that is whole. If there is none, straight
		;there, pulled by nothing till then
		(defq met (list) far (max +double_1 (vec-dist from to)))
		(each (lambda (pull)
				(and (hole-there? pull) (defq along (hole-along pull from to))
					(push met (list (* along far) pull))))
			pulls)
		(defq goal :nil)
		;the ships there are on it, the nearest first, till one has a whole one
		(while (and (not goal) (nempty? met))
			(defq first_in (reduce (# (min %0 (first %1))) met far) ship (some (# (if (= (first %0) first_in) (elem-get (second %0) +pull_ship))) met)
				of_it (# (= (elem-get %0 +pull_ship) ship)) at (nums-add from (nums-scale (nums-sub to from) (/ first_in far))) best +double_0 near (const (* +hole_next +double_2)))
			(each (lambda ((along pull))
					(and (of_it pull) (hole-whole? pull) (<= along (+ first_in +hole_deep)) (> (elem-get pull +pull_big) best)
						(setq best (elem-get pull +pull_big) goal pull)))
				met)
			(unless goal
				(each (lambda (pull)
						(and (of_it pull) (hole-whole? pull) (< (defq off (vec-dist at (elem-get pull +pull_at))) near)
							(setq near off goal pull)))
					pulls))
			(setq met (filter (# (not (of_it (second %0)))) met)))
		(cond
			(goal (. this :for goal) :t)
			(:t (def this :clear (vec-dist to (get :at this))) :nil)))

	(defmethod :for (pull)
		; (. hole :for pull) -> hole
		;a section to go for, by the middle of it the first time
		(push (get :been this) (first pull))
		(def this :pull pull :goal (first pull) :was :nil
			:by (nums-scale (nums-add (elem-get pull +pull_lo) (elem-get pull +pull_hi)) +double_1/2))
		this)

	(defmethod :stray ()
		; (. hole :stray) -> hole
		;another place in the section it is at to go by the next time
		(enum-bind +pull (get :pull this) at big lo hi)
		(defq u (lambda () (rnd-between (neg +hole_stray) +hole_stray)))
		(def this :was :nil :by (nums-add (nums-scale (nums-add lo hi) +double_1/2)
			(nums-mul (nums-scale (nums-sub hi lo) +double_1/2) (doubles (u) (u) (u)))))
		this)

	(defmethod :step (dt pulls)
		; (. hole :step dt pulls) -> :bites | :flies | :gone
		;it moved on: through what it goes for, out and round, or pulled by
		;what stands, (pull ...), (hole-pull), till it meets one; and burnt
		;away a little; does it bite now, in one, or is it so small it goes
		;off
		(defq at (get :at this) vel (get :vel this) size (get :size this) inside (. this :within pulls size) pull (get :pull this) by (get :by this)
			goal (if pull (frame-out by (elem-get pull +pull_frame)))
			;how fast what it goes for goes itself, as the ring turns: all the
			;rest is as seen from that
			flow (if (and goal (defq was_at (get :was this))) (nums-scale (nums-sub goal was_at) (/ +double_1 dt)) (const (doubles +double_0 +double_0 +double_0)))
			vel (nums-sub vel flow))
		(def this :clear (max +double_0 (- (get :clear this) (* dt (vec-length vel)))))
		;met the first of it: the first pass
		(and inside (not goal) (. this :goes pulls) (setq goal (cat (get :goal this))))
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
						;by it the last time: the rest of it falls in
						(if (= (get :passes this) 1) (def this :spent pull))))
					(:t (when (or (> far +hole_past) (> closing +double_0))
						(def this :passes (dec (get :passes this)) :leg :to)
						;most of it eaten, or nothing of it left near, another, and
						;the rest of it falls in; or if there is none that still,
						;unless that is gone too, when it is done
						(cond
							((= (get :passes this) 0))
							((and (or (. this :starved?) (< (elem-get pull +pull_big) (* +hole_left (elem-get pull +pull_built)))) (. this :goes pulls))
								(def this :spent pull))
							((hole-there? pull) (. this :stray))
							(:t (. this :ends)))))))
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
			:was (and by (eql by (get :by this)) goal) :bite (- (get :bite this) (/ dt +hole_bite) (/ (* dt fast) (+ size +hole_smash))))
		(cond
			((<= size +hole_least) :gone)
			((and (<= (get :bite this) +double_0) (> (get :passes this) 0) (. this :within pulls size))
				(def this :bite +double_1)
				:bites)
			(:flies)))

	(defmethod :goes (pulls)
		; (. hole :goes pulls) -> :t | :nil
		;off to the section that pulls it the most, no further than
		;+hole_next: of the ship it is at, or of what has come off that, and
		;never another's: a whole one, or if there is none, any there is more
		;than scraps of, none it has been through. If it is at none yet, the
		;most of all there are
		(defq at (get :at this) been (get :been this) pull (get :pull this) home (if pull (elem-get pull +pull_home))
			hardest (lambda (ok)
				(defq best +double_0 to :nil)
				(each (lambda (p)
						(defq mid (elem-get p +pull_at) big (elem-get p +pull_big))
						(and (> (defq hard (/ big (max +hole_near (defq far (vec-dist mid at))))) best) (< far +hole_next)
							(or (not home) (= (elem-get p +pull_home) home)) (ok p)
							(notany (# (eql %0 mid)) been)
							(setq best hard to p)))
					pulls)
				to))
		(when (defq to (ifn (hardest (const hole-whole?)) (if home (hardest (const hole-there?)))))
			(. this :for to)
			:t))

	(defmethod :ends ()
		; (. hole :ends) -> hole
		;done where it is: it closes, and goes off as it is gone, (:step)
		(def this :passes 0)
		this)

	(defmethod :spent ()
		; (. hole :spent) -> :nil | pull
		;what it has just gone through for the last time, or left, once
		(defq pull (get :spent this))
		(def this :spent :nil)
		pull)

	(defmethod :reach ()
		; (. hole :reach) -> double
		;how far a bite of it reaches, the hungrier the further
		(+ (get :size this) +hole_smash (get :hunger this)))

	(defmethod :bit (near)
		; (. hole :bit near) -> hole
		;it bites, with so many things loose near it: how far it reaches as
		;it does, (:reach), by what the last bite brought
		(def this :hunger (if (< (+ near (get :meal this)) +hole_meal) (min +hole_hungry (+ (get :hunger this) +hole_hunger)) +double_0) :meal 0)
		this)

	(defmethod :starved? ()
		; (. hole :starved?) -> :t | :nil
		;has it had next to nothing for so many bites that it reaches as far
		;as it can
		(>= (get :hunger this) +hole_hungry))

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
