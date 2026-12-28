;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, a squad: each robot is given its mates, a kernel, an index for each
; robot, those of a squad one after another, ./school.inc and ./mind.inc.
;
; Each is stepped on its own, lib/physics/jointed.shader, so its nearest mate
; is put in with it, as parts that nothing moves and that go as the mate is
; going: it runs into that and is stopped by it, and so is the mate by it.
; Where its nearest are is kept for it to sense. One just put down, in the
; same place as another perhaps, meets no one till it is clear of them all.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/chance.shader")
(import "lib/gpu/shaders/quat.shader")
(import "lib/physics/jointed_rows.inc")
(import "./rows.inc")

;lib/physics/jointed.shader's, a +thing_part each
(defbuffer state :float :write)
(defbuffer middles :float :read)
;the pieces of all the courses, a +tell each, and what each robot keeps, a +keep
(defbuffer pieces :float :read)
(defbuffer minds :float :write)
;which kind each robot is; where in the design of a crowd each kind is with each
;kind of mate, so many kinds a row; and where that is told, a +ground_row each
(defbuffer kinds :int :read)
(defbuffer designs :int :read)
(defbuffer grounds :int :write)
;what each kind is, a +plan
(defbuffer plans :float :read)

;how many are in a squad, 1 for each alone
(definput :int squad 1)
(definput :int kinds_many 1)
(definput :int seed 1)
;1 for robots each on a way of its own over one ground, 0 for those of a course:
;where one is of another is then by how that looks, not by how far along it is
(definput :int own_ways 0)
;how many pieces there are before those same ones as they are to one that goes over
;them the other way, 0 for none: two of one ground and not one way are as those on
;ways of their own are
(definput :int turned_from 0)

(defconst
	;how near a mate is put in with it, and how near it is sensed
	meet_far 3.0 see_far 6.0
	;how near one is too near, to be pushed from
	near_far 2.0
	;how much room there is to be between two, over how far each reaches, for the
	;one not to be in the way of the other as it is put down, and how much higher
	;or lower one is that is not
	clear_room 0.05 clear_up 1.0
	;what how fast a mate goes is times, to be about 1 at most; and where one that
	;is not there is put, under it all
	vel_part 0.5 gone -100.0
	;how far ahead a mate is in the way of a lane, and how much room there is to be
	;beside it; and how much of the trot of the one behind it gets on at that is in
	;no one's way
	pass_far 5.0 pass_room 0.2 pass_rate 0.8)

(defun at3 :vec3 (:int i)
	(vec3 (elem-get state i) (elem-get state (+ i 1)) (elem-get state (+ i 2))))

(defun middle3 :vec3 (:int i)
	(vec3 (elem-get middles i) (elem-get middles (+ i 1)) (elem-get middles (+ i 2))))

;where a robot is, in the world
(defun robot-at :vec3 (:int which)
	(defq p (* which +thing_part_size +state_row_size))
	(+ (middle3 (* which +middle_row_size)) (at3 p) (at3 (+ p +state_row_on))))

;the course a robot is on, by the first piece of it
(defun course-of :int (:int which)
	(if (= own_ways 1) (return 0))
	(int (elem-get pieces (+ (* (int (floor (/ (elem-get minds (+ (* which +keep_size) +keep_far)) +piece_metres))) +tell_size) +tell_course_first))))

;the ground that course is over, the same of both the ways over it
(defun ground-of :int (:int course)
	(if (>= course turned_from) (- course turned_from) course))

(defun main :void (:int thing)
	(defq first (* thing +thing_part_size +state_row_size) m (* thing +keep_size) plan (* (elem-get kinds thing) +plan_size) mates_from (* squad (/ thing squad)) body (robot-at thing) course (course-of thing)
		ahead (quatw-turn (vec4 (elem-get state (+ first +state_row_turn)) (at3 (+ first +state_row_turn 1))) (vec3 0.0 0.0 1.0)) facing (atan2 (:x ahead) (:z ahead))
		side (vec3 (cos facing) 0.0 (- (sin facing))) on (vec3 (sin facing) 0.0 (cos facing))
		vel (at3 (+ first +state_row_vel)) o (+ m +keep_seen) meets -1 meets_far meet_far crowded 0.0
		far_on (elem-get minds (+ m +keep_far)) quick (* pass_rate (elem-get plans (+ plan +plan_quick))) taken (+ m +keep_taken)
		one_far see_far one_off (vec3 0.0) one_goes (vec3 0.0) many 0.0 middle (vec3 0.0) goes (vec3 0.0) push (vec3 0.0))
	(for (k 0 +lanes_many) (elem-set minds (+ taken k) 0.0))
	(for (k 0 +squad_most)
		(when (>= k squad) (break))
		(defq other (+ mates_from k))
		(defq its_course (course-of other))
		(when (and (/= other thing) (= (ground-of its_course) (ground-of course)))
			(defq by_looks (or (= own_ways 1) (/= its_course course)))
			(defq off (- (robot-at other) body) far (length off) its (- (at3 (+ (* other +thing_part_size +state_row_size) +state_row_vel)) vel))
			(when (< far see_far)
				(setq many (+ many 1.0) middle (+ middle off) goes (+ goes its))
				(if (< far one_far) (setq one_far far one_off off one_goes its))
				;the more the nearer, 1 at a touch
				(if (< far near_far) (setq push (- push (* off (/ (- 1.0 (/ far near_far)) (max far 0.01)))))))
			;the one that is there reaches as far as it does as it is turned
			(defq theirs (* (elem-get kinds other) +plan_size) q (* other +thing_part_size +state_row_size)
				looks (quatw-turn (vec4 (elem-get state (+ q +state_row_turn)) (at3 (+ q +state_row_turn 1))) (vec3 0.0 0.0 1.0)) flat (/ (vec2 (abs (dot looks side)) (abs (dot looks on))) (max 0.01 (length (:xz looks))))
				wide (+ (* (:y flat) (elem-get plans (+ theirs +plan_wide))) (* (:x flat) (elem-get plans (+ theirs +plan_long))))
				long (+ (* (:x flat) (elem-get plans (+ theirs +plan_wide))) (* (:y flat) (elem-get plans (+ theirs +plan_long)))))
			(if (and (< (abs (dot off side)) (+ (elem-get plans (+ plan +plan_wide)) wide clear_room)) (< (abs (dot off on)) (+ (elem-get plans (+ plan +plan_long)) long clear_room)) (< (abs (:y off)) clear_up)) (setq crowded 1.0))
			;the lanes it takes: all of those it is beside, and of those behind it the
			;more the nearer and the slower it gets on
			(defq mind (* other +keep_size) long_both (+ (elem-get plans (+ plan +plan_long)) long) room (+ (elem-get plans (+ plan +plan_wide)) wide pass_room) before (if by_looks (dot off on) (- (elem-get minds (+ mind +keep_far)) far_on))
				rate (if by_looks (dot (+ its vel) on) (elem-get minds (+ mind +keep_rate))) beside (if by_looks (+ (elem-get minds (+ m +keep_beside)) (dot off side)) (elem-get minds (+ mind +keep_beside))))
			(when (and (> before (- long_both)) (< before pass_far) (< (abs (:y off)) clear_up))
				(defq much (if (< before long_both) 1.0 (* (- 1.0 (/ (- before long_both) pass_far)) (clamp (* 2.0 (- 1.0 (/ rate quick))) 0.0 1.0))))
				(for (l 0 +lanes_many)
					(defq apart (abs (- (* +lane_apart (float (- l (/ +lanes_many 2)))) beside)))
					(elem-set minds (+ taken l) (+ (elem-get minds (+ taken l)) (* much (clamp (* 2.0 (- 1.0 (/ apart room))) 0.0 1.0))))))
			(when (and (< far meets_far) (> (elem-get minds (+ (* other +keep_size) +keep_solid)) 0.0))
				(setq meets other meets_far far))))
	(if (= (elem-get minds (+ m +keep_solid)) 0.0) (setq meets -1))
	(elem-set minds (+ m +keep_crowded) crowded)
	(for (k 0 +mates_size) (elem-set minds (+ o k) 0.0))
	(when (> many 0.0)
		(setq middle (/ middle many) goes (/ goes many))
		(elem-set minds (+ o +mates_near) (- 1.0 (/ one_far see_far)))
		(elem-set minds (+ o +mates_side) (/ (dot one_off side) see_far))
		(elem-set minds (+ o +mates_ahead) (/ (dot one_off on) see_far))
		(elem-set minds (+ o +mates_side_vel) (* vel_part (dot one_goes side)))
		(elem-set minds (+ o +mates_ahead_vel) (* vel_part (dot one_goes on)))
		(elem-set minds (+ o +mates_many) (/ many (float (- squad 1))))
		(elem-set minds (+ o +mates_mid_side) (/ (dot middle side) see_far))
		(elem-set minds (+ o +mates_mid_ahead) (/ (dot middle on) see_far))
		(elem-set minds (+ o +mates_mid_side_vel) (* vel_part (dot goes side)))
		(elem-set minds (+ o +mates_mid_ahead_vel) (* vel_part (dot goes on)))
		(elem-set minds (+ o +mates_push_side) (dot push side))
		(elem-set minds (+ o +mates_push_ahead) (dot push on)))
	;how far along one of its mates is, for it to join as it is put down again
	(defq who (+ mates_from (int (* (chance seed thing +chance_join) (float squad)))))
	(elem-set minds (+ m +keep_join) (if (= who thing) -1.0 (elem-get minds (+ (* who +keep_size) +keep_far))))
	(elem-set minds (+ m +keep_mate) (float meets))
	(elem-set grounds (+ (* thing +ground_row_size) +ground_row_design) (elem-get designs (+ (* (elem-get kinds thing) kinds_many) (if (>= meets 0) (elem-get kinds meets) 0))))
	;the one it meets, as it is now, by its own middle
	(defq off_middle (if (>= meets 0) (- (middle3 (* meets +middle_row_size)) (middle3 (* thing +middle_row_size))) (vec3 0.0)))
	(for (k 0 +robot_part_size)
		(defq to (+ first (* (+ +thing_part_mate k) +state_row_size)) from (* (+ (* meets +thing_part_size) k) +state_row_size))
		(for (j 0 +state_row_size) (elem-set state (+ to j) (if (>= meets 0) (elem-get state (+ from j)) 0.0)))
		(if (>= meets 0) (for (j 0 4) (elem-set state (+ to +state_row_was j) (elem-get state (+ from +state_row_turn j))))
			(progn
				(elem-set state (+ to +state_row_turn) 1.0)
				(elem-set state (+ to +state_row_was) 1.0)))
		(elem-set state to (+ (elem-get state to) (:x off_middle)))
		(elem-set state (+ to 1) (+ (elem-get state (+ to 1)) (:y off_middle) (if (>= meets 0) 0.0 gone)))
		(elem-set state (+ to 2) (+ (elem-get state (+ to 2)) (:z off_middle)))))
