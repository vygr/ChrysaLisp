;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Robots, what a robot senses, and in training what it earned, a kernel, an
; index for each robot, ./school.inc. It is where it is on its course, how
; it leans and goes, its legs, how hard its feet are pressed, and how high
; the ground is about it. In training one that is fallen, stuck or done is
; put on its feet at another piece of the courses
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/chance.shader")
(import "lib/gpu/shaders/quat.shader")
(import "lib/physics/jointed_rows.inc")
(import "lib/nn/rl_rows.inc")
(import "./rows.inc")

;lib/physics/jointed.shader's
(defbuffer state :float :write)
(defbuffer middles :float :write)
(defbuffer near :int :write)
(defbuffer grounds :int :write)
(defbuffer solids :float :read)
;the pieces of all the courses, a +tell each
(defbuffer pieces :float :read)
;the kinds, a +plan each
(defbuffer plans :float :read)
;what each robot keeps, a +keep
(defbuffer minds :float :write)
;what each did, its first numbers an +act, what each senses, a +sense, and what
;it earned, an +rl_earned, lib/nn/rl_gpu.inc's
(defbuffer told :float :read)
(defbuffer obs :float :write)
(defbuffer earned :float :write)

;where in told, obs and earned the first robot's row is, and how long a row
;of told is
(definput :int told_from 0)
(definput :int told_row 0)
(definput :int obs_from 0)
(definput :int paid_from 0)
;the kind these are, the first of them and how far apart they are, of all there
;are: the rows of told, obs and earned are of these alone
(definput :int kind 0)
(definput :int thing_from 0)
(definput :int thing_step 1)
;what it is asked, a +how; and the exam it is, a +sit, a piece each in turn and no
;chance in it; and how many pieces there are before those same ones as they are to
;one that goes over them the other way, course by course, 0 for none of those
(definput :int how 0)
(definput :int exam 0)
(definput :int turned_from 0)
(definput :int seed 1)
;the pieces to start on, from and up to
(definput :int piece_from 0)
(definput :int piece_to 1)
;how long an act is, seconds
(definput :float dt 0.0333)

(defconst near_size (+ +near_row_size (* +thing_part_size +beside_row_size))
	;how far ahead it is steered for, and looks; how far under the floor it has
	;fallen; how long it may be stuck, and
	;how long a try is, seconds
	look_ahead 1.2 look_on 3.0 fallen_deep 0.9 stuck_most 5.0 age_most 24.0
	;how near the end of a course it has done it
	near_end 1.0
	;what a piece cleared earns, a fall costs, and each act for how far it
	;leans and how much it is not the act before
	;how much an act is with a mate touched, or as good as
	;and how much each metre it is out of its lane is, up to stray_most
	;and how fast a trot is that a metre is paid as a metre for, a slower one's
	;more, else it earns less by going than its falls cost it, and stands
	treat 1.0 fall 2.0 trot_paid 1.4 touch_cost 0.03 lean_cost 0.02 change_cost 0.004 stray_cost 0.01 stray_most 1.5
	;how it is started: how near the start of a course and of any other piece,
	;how far to the side and turned at most, and how far on it
	;is looked where that is; and how far on it is looked for at a
	;time, and how often at most
	;and how often it is turned much further than that, up to how far
	start_on 1.0 start_in 0.25 start_side 1.0 start_turn 0.4 start_far_odds 0.3 start_far 2.6 far_step 0.1 look_step 0.05 looks 20
	;round the inside of a corner the way out of it is the nearer before the way in is
	;all gone: how far on that is looked for, so many steps of so much
	cut_step 0.4 cut_looks 14
	;how often it joins a mate as it is put down, and not on a piece by itself
	join_odds 0.75
	;in an exam among its mates: how many pieces one is to clear and not fall, how many
	;from its end of the course the last of them are, and how far to a side of the
	;middle each of two abreast is
	sit_pieces 4.0 sit_from 2 sit_side 0.7
	;how often it is shoved, an act, and how hard at most, metres a second
	shove_odds 0.01 shove_most 0.8
	;where what it carries is, and what hits it, over its body's middle, and how
	;easily that turns it, a metre a second there to radians a second
	load_up 0.25 load_ease 15.0 load_most 0.4 load_odds 0.5 gravity 9.81
	;how often it is asked for something else, an act; how often that is to hold,
	;to go slower and to back, else to go all it can; how fast slower is, the
	;least and the most; what doing just as it is asked earns, as a metre a second
	;does, how much of that is to face as it is to, how far off the speed it is
	;asked for earns nothing, metres a second, and the most that loses, for less
	;far off is always better; and how near the start of a course it backs
	ask_odds 0.0133 ask_hold 0.2 ask_slow 0.35 ask_back 0.5 ask_least 0.25 ask_most 0.75
	ask_pay 2.5 ask_facing 0.3 ask_wide 0.7 ask_worst 4.0 back_near 1.5
	;how far over its body it feels down for the ground from, how far under it,
	;how far apart each way, and how far behind its middle the first are; and how
	;far over a floor under none is taken to be
	see_over 0.25 feel_side 0.26 feel_step 0.3 feel_back 0.45 feel_deep 4.0
	;what each of what it senses is times, to be about 1 at most: a spin, how
	;fast a joint turns and how high the ground is; the most a press is and any of
	;them is sensed as; how fast it goes that has been flung, and is as good as
	;fallen; and how far a knee is bent as it stands
	spin_part 0.25 rate_part 0.1 press_top 2.0 sense_most 4.0 burst 60.0 ground_part 2.0 knee_rests 0.8
	;how it chooses a lane: how far on it looks along each, so many places so far
	;apart; what a mate in it costs, a metre of up and down, that much at most a
	;place, a metre from the one it is in and one from the middle; how fast it goes
	;over to another, metres a second; and how soon how fast it gets on is known
	lane_looks 5 lane_step 0.6 lane_mate 2.0 lane_rough 3.0 lane_drop 1.5 lane_change 0.25 lane_out 0.1 lane_rate 1.5 rate_soon 2.0
	;what one costs that goes under a bridge too low for it, more than all else, and
	;how much of the bridge's piece is behind it as it is clear of that
	lane_shut 100.0 bridge_past 0.95
	;how far under the course's line there is no floor to go on, deeper than a pit is,
	;and what each such place of a lane costs, more than any mates in the way
	void_deep 1.2 lane_void 30.0
	;what a metre to a side of the next charge pack costs, for one that has all it can
	;take, and how far ahead that is looked for; what all of what it can take given
	;back earns; how often one is hurt as it is put down in its school, and how much
	;at most, and as it goes, an act, and how much then, the least and the most; and
	;how hurt all are in an exam
	pack_pull 5.0 pack_far 10.0 pack_paid 4.0 hurt_odds 0.5 hurt_most 0.8 knock_odds 0.003 knock_least 0.1 knock_most 0.35 hurt_exam 0.5
	;how far ahead of the middle of a foot, and behind it, the ground is felt for its
	;slope, how far over it from, how far off straight that may be and be a slope, not
	;a step, and how steep at most, radians
	sole_half 0.12 sole_over 0.15 sole_flat 0.015 sole_most 0.6
	pi "3.1415926536" near_most 256 tiny "0.000001")

(defun at3 :vec3 (:int i)
	(vec3 (elem-get state i) (elem-get state (+ i 1)) (elem-get state (+ i 2))))

(defun at4 :vec4 (:int i)
	(vec4 (elem-get state i) (elem-get state (+ i 1)) (elem-get state (+ i 2)) (elem-get state (+ i 3))))

(defun solid3 :vec3 (:int i)
	(vec3 (elem-get solids i) (elem-get solids (+ i 1)) (elem-get solids (+ i 2))))

(defun solid4 :vec4 (:int i)
	(vec4 (elem-get solids i) (elem-get solids (+ i 1)) (elem-get solids (+ i 2)) (elem-get solids (+ i 3))))

(defun middle3 :vec3 (:int i)
	(vec3 (elem-get middles i) (elem-get middles (+ i 1)) (elem-get middles (+ i 2))))

(defun stand3 :vec3 (:int i)
	(vec3 (elem-get plans i) (elem-get plans (+ i 1)) (elem-get plans (+ i 2))))

(defun set3 :int (:int i :vec3 v)
	(elem-set state i (:x v))
	(elem-set state (+ i 1) (:y v))
	(elem-set state (+ i 2) (:z v))
	i)

(defun set4 :int (:int i :vec4 v)
	(elem-set state i (:x v))
	(elem-set state (+ i 1) (:y v))
	(elem-set state (+ i 2) (:z v))
	(elem-set state (+ i 3) (:w v))
	i)

(defun sense3 :int (:int i :vec3 v)
	(elem-set obs i (:x v))
	(elem-set obs (+ i 1) (:y v))
	(elem-set obs (+ i 2) (:z v))
	i)

;the place so far along the pieces: into one to its middle, and out of it the
;way of the next, and round by a clear way that bends, (course-at) of ./course.inc
(defun course-at :vec3 (:float far)
	(defq i (int (floor (/ far +piece_metres))) off (- far (* (float i) +piece_metres) (* 0.5 +piece_metres)) p (* i +tell_size) w (+ p (if (> off 0.0) +tell_out +tell_into)) c (cos (/ (* off pi) +piece_metres)) side (* (elem-get pieces (+ p +tell_bend)) c c))
	(vec3 (+ (elem-get pieces p) (* off (elem-get pieces w)) (* side (elem-get pieces (+ w 1)))) (+ (elem-get pieces (+ p 1)) (* (/ off +piece_metres) (elem-get pieces (+ p +tell_rise))))
		(- (+ (elem-get pieces (+ p 2)) (* off (elem-get pieces (+ w 1)))) (* side (elem-get pieces w)))))

;to the side of the course, so far along the pieces
(defun course-side :vec3 (:float far)
	(defq i (int (floor (/ far +piece_metres))) w (+ (* i +tell_size) (if (> (- far (* (float i) +piece_metres)) (* 0.5 +piece_metres)) +tell_out +tell_into)))
	(vec3 (elem-get pieces (+ w 1)) 0.0 (- (elem-get pieces w))))

;how high the first solid under a place is, feel_deep under it for none so near
(defun ground-under :float (:vec3 from :int first many)
	(defq best feel_deep)
	(for (k 0 near_most)
		(when (>= k many) (break))
		(defq s (* (+ first k) +solid_row_size) lo (solid3 (+ s +solid_row_low)) hi (solid3 (+ s +solid_row_high)))
		(when (and (< (:x lo) (:x from)) (< (:x from) (:x hi)) (< (:z lo) (:z from)) (< (:z from) (:z hi)) (< (:y lo) (:y from)))
			(defq q (solid4 (+ s +solid_row_turn))
				o (quatw-back q (- from (solid3 s))) d (quatw-back q (vec3 0.0 -1.0 0.0)) half (solid3 (+ s +solid_row_half)))
			;a way along a face is taken as a hair off it
			(if (< (abs (:x d)) tiny) (setq (:x d) tiny))
			(if (< (abs (:y d)) tiny) (setq (:y d) tiny))
			(if (< (abs (:z d)) tiny) (setq (:z d) tiny))
			(defq mid (- (/ o d)) wide (abs (/ half d)) enters (- mid wide) leaves (+ mid wide)
				on (max (max (:x enters) (:y enters)) (:z enters)) off_it (min (min (:x leaves) (:y leaves)) (:z leaves)))
			(if (and (<= on off_it) (>= off_it 0.0)) (setq best (min best (max on 0.0))))))
	(- (:y from) best))

(defun least-of :int (:int a b)
	(if (< a b) a b))

(defun most-of :int (:int a b)
	(if (> a b) a b))

;has a piece a bridge a kind is too tall to go under
(defun shut-at :bool (:int p plan)
	(< (elem-get pieces (+ p +tell_head)) (+ (elem-get plans (+ plan +plan_tall)) +head_room)))

;how much up and down there is along a lane, from the floor it is on, and no floor
;at all, off the side of a beam, is worse than any of that
(defun rough-of :float (:float far beside floor_at high :int first many)
	(defq was floor_at all 0.0)
	(for (k 0 lane_looks)
		(defq to (+ far (* lane_step (float (+ k 1)))) at (+ (course-at to) (* beside (course-side to))) now (ground-under (vec3 (:x at) high (:z at)) first many))
		(setq all (+ all (min lane_drop (abs (- now was))) (if (< now (- (:y at) void_deep)) lane_void 0.0)) was now))
	all)

;the piece from one on up to another whose charge pack is there for one to go to, a
;place it has not gone by, or -1
(defun pack-on :int (:int here up_to had :vec3 body)
	(for (k 0 +packs_told)
		(when (> (+ here k) up_to) (break))
		(defq row (* (+ here k) +tell_size) ahead (vec2 (elem-get pieces (+ row +tell_into)) (elem-get pieces (+ row +tell_into 1)))
			off (- (vec2 (elem-get pieces (+ row +tell_pack)) (elem-get pieces (+ row +tell_pack 2))) (:xz body)))
		(if (and (> (elem-get pieces (+ row +tell_there)) 0.0) (/= had (+ here k 1)) (> (dot off ahead) (- +pack_near)) (< (length off) pack_far)) (return (+ here k))))
	-1)

;a turn as the least it is, up to half round either way
(defun turned-by :float (:float a)
	(- a (* 2.0 pi (floor (+ (/ a (* 2.0 pi)) 0.5)))))

;how far off the way it faces a place is, radians, left or right
(defun astray-of :float (:vec3 body to :float facing)
	(turned-by (- (atan2 (- (:x to) (:x body)) (- (:z to) (:z body))) facing)))

;the way it faces, radians
(defun heading-of :float (:vec4 q)
	(defq ahead (quatw-turn q (vec3 0.0 0.0 1.0)))
	(atan2 (:x ahead) (:z ahead)))

;how far part b is turned about x from part a, and how fast
(defun bend-of :vec2 (:int a b)
	(defq qa (at4 (+ a +state_row_turn)) v (quatw-back qa (quatw-turn (at4 (+ b +state_row_turn)) (vec3 0.0 0.0 1.0))))
	(vec2 (atan2 (- (:y v)) (:z v)) (dot (- (at3 (+ b +state_row_spin)) (at3 (+ a +state_row_spin))) (quatw-turn qa (vec3 1.0 0.0 0.0)))))

;put on its feet so far along the pieces, near the middle, much as the course
;goes, nothing it met before met now
(defun put-at :int (:int thing :float far off round)
	(defq place (course-at far) way (- (course-at (+ far far_step)) place) heading (+ (atan2 (:x way) (:z way)) round)
		q (vec4 (cos (* 0.5 heading)) 0.0 (sin (* 0.5 heading)) 0.0) first (* thing +thing_part_size +state_row_size) m (* thing +middle_row_size) n (* thing near_size) i 0)
	(setq place (+ place (vec3 (* off (cos heading)) +put_up (- (* off (sin heading))))))
	(elem-set middles m (:x place))
	(elem-set middles (+ m 1) (:y place))
	(elem-set middles (+ m 2) (:z place))
	(for (k 0 +robot_part_size)
		(defq p (+ first (* k +state_row_size)))
		(for (j 0 +state_row_size) (elem-set state (+ p j) 0.0))
		(setq i (set3 p (quatw-turn q (stand3 (+ (* kind +plan_size) +plan_stand (* k 3))))))
		(setq i (set4 (+ p +state_row_turn) q))
		(setq i (set4 (+ p +state_row_was) q)))
	(for (j 0 +near_row_keys) (elem-set near (+ n j) 0))
	0)

;a chance of a robot at a step, from -1 to 1
(defun piece-first :int (:int piece)
	(int (elem-get pieces (+ (* piece +tell_size) +tell_course_first))))

(defun piece-last :int (:int piece)
	(int (elem-get pieces (+ (* piece +tell_size) +tell_course_last))))

;the same piece as it is to one that goes the other way
(defun piece-over :int (:int piece)
	(defq ends (+ (piece-first piece) (piece-last piece)))
	(if (< piece turned_from) (- (+ ends turned_from) piece) (- ends turned_from piece)))

(defun either-way :float (:int thing which)
	(- (* 2.0 (chance seed thing which)) 1.0))

;hit where it carries things, a change of its speed there
(defun hit-at :int (:int first_at :vec4 q :vec3 by)
	(defq i (set3 (+ first_at +state_row_spin) (+ (at3 (+ first_at +state_row_spin)) (* load_ease (cross (quatw-turn q (vec3 0.0 load_up 0.0)) by)))))
	(set3 (+ first_at +state_row_vel) (+ (at3 (+ first_at +state_row_vel)) by)))

;asked for something, facing as it does: all it can, or to hold and face
;another way, to go slower, or to back
(defun ask-of :float (:int thing :float facing)
	(defq m (* thing +keep_size) which (chance seed thing +chance_asks) part (mix ask_least ask_most (chance seed thing +chance_ask_pace)))
	(elem-set minds (+ m +keep_face) (+ facing (* pi (either-way thing +chance_ask_face))))
	(cond ((< which ask_hold) 0.0) ((< which ask_slow) part) ((< which ask_back) (- part)) (:t 1.0)))

(defun main :void (:int row_of)
	(defq thing (+ thing_from (* row_of thing_step)) plan (* kind +plan_size) first_at (* thing +thing_part_size +state_row_size) m (* thing +keep_size) t (+ told_from (* row_of told_row)) g (* thing +middle_row_size) o (+ obs_from (* row_of +sense_size)) e (+ paid_from (* row_of +rl_earned_size))
		body (+ (middle3 g) (at3 first_at) (at3 (+ first_at +state_row_on)))
		q (at4 (+ first_at +state_row_turn)) far (elem-get minds (+ m +keep_far)) fresh (= how +how_start) ended +rl_end_on i 0)
	(when (not fresh)
		;how far along it is: on from where it was while that is nearer
		(defq was far off (length (- (course-at far) body)) last (+ (elem-get pieces (+ (* (int (floor (/ far +piece_metres))) +tell_size) +tell_course_last)) 1.0))
		(for (k 0 looks)
			(defq off_next (length (- (course-at (+ far look_step)) body)))
			(if (or (>= off_next off) (>= (+ far far_step) (* last +piece_metres))) (break))
			(setq far (+ far look_step) off off_next))
		(defq cut_from far)
		(when (>= (elem-get minds (+ m +keep_pace)) 0.0)
			(for (k 1 cut_looks)
				(defq cut_to (+ cut_from (* cut_step (float k))))
				(if (>= (+ cut_to far_step) (* last +piece_metres)) (break))
				(defq off_cut (length (- (course-at cut_to) body)))
				(if (< off_cut off) (setq far cut_to off off_cut))))
		;or back, as it is asked to
		(defq pace (elem-get minds (+ m +keep_pace)) back_to (+ (* (elem-get pieces (+ (* (int (floor (/ far +piece_metres))) +tell_size) +tell_course_first)) +piece_metres) back_near))
		(when (< pace 0.0)
			(for (k 0 looks)
				(defq off_next (length (- (course-at (- far look_step)) body)))
				(if (or (>= off_next off) (<= (- far look_step) back_to)) (break))
				(setq far (- far look_step) off off_next)))
		(elem-set minds (+ m +keep_far) far)
		(defq way_side (course-side far))
		(elem-set minds (+ m +keep_rate) (mix (elem-get minds (+ m +keep_rate)) (dot (at3 (+ first_at +state_row_vel)) (vec3 (- (:z way_side)) 0.0 (:x way_side))) (min 1.0 (* dt rate_soon))))
		;clear of its mates it is solid to them from then on
		(if (= (elem-get minds (+ m +keep_crowded)) 0.0) (elem-set minds (+ m +keep_solid) 1.0))
		(when (= how +how_pay)
			(defq gain (- far was) free (= pace 1.0) flung (not (< (length (at3 (+ first_at +state_row_vel))) burst)) up (:y (quatw-turn q (vec3 0.0 1.0 0.0))) change 0.0
				cleared (if (and (> pace 0.0) (> (floor (/ far +piece_metres)) (floor (/ was +piece_metres)))) 1.0 0.0)
				stuck (if (or (> gain 0.0) (<= pace 0.0)) 0.0 (+ (elem-get minds (+ m +keep_stuck)) dt)) age (+ (elem-get minds (+ m +keep_age)) dt)
				fallen (or flung (< up (elem-get plans (+ plan +plan_upright))) (< (:y body) (- (:y (course-at far)) fallen_deep))))
			(for (k 0 +act_size)
				(defq now (clamp (elem-get told (+ t k)) (- +act_most) +act_most) step (- now (elem-get minds (+ m +keep_acts k))))
				(setq change (+ change (* step step)))
				(elem-set minds (+ m +keep_acts k) now))
			(cond
				((or fallen (> stuck stuck_most)) (setq ended +rl_end_good))
				((or (>= (+ far near_end) (* last +piece_metres)) (> age age_most)) (setq ended +rl_end_short)))
			;asked for less than all it can, it earns by how near it is to that: how
			;fast it is to go, and the way it is to face
			(defq earns (* gain (max 1.0 (/ trot_paid (elem-get plans (+ plan +plan_quick))))))
			(when (not free)
				(defq way (- (course-at (+ far far_step)) (course-at far)) to (* pace (elem-get plans (+ plan +plan_quick)) (normalize (vec3 (:x way) 0.0 (:z way)))) goes (at3 (+ first_at +state_row_vel))
					near_it (- 1.0 (/ (length (- (vec3 (:x goes) 0.0 (:z goes)) to)) ask_wide)) does (mix (max near_it (- ask_worst)) (cos (elem-get minds (+ m +keep_astray))) ask_facing)
					ask (cond ((= pace 0.0) +ask_hold) ((> pace 0.0) +ask_slow) (:t +ask_back)))
				(setq earns (* dt ask_pay does))
				(elem-set minds (+ m +keep_asked ask) (+ (elem-get minds (+ m +keep_asked ask)) 1.0))
				(elem-set minds (+ m +keep_obeyed ask) (+ (elem-get minds (+ m +keep_obeyed ask)) (max does 0.0))))
			;a charge pack come to, for one that is hurt, and what that is worth is what
			;it had back; and one it went by
			(defq hurt (elem-get minds (+ m +keep_hurt)) back 0.0 on_piece (int (floor (/ far +piece_metres))) had (int (elem-get minds (+ m +keep_had))) row_was (* (int (floor (/ was +piece_metres))) +tell_size) row_on (* on_piece +tell_size))
			(when (and (> hurt +pack_hurt) (> (elem-get pieces (+ row_on +tell_there)) 0.0) (/= had (+ on_piece 1))
					(< (length (- (vec2 (elem-get pieces (+ row_on +tell_pack)) (elem-get pieces (+ row_on +tell_pack 2))) (:xz body))) +pack_near))
				(setq back (min hurt +pack_mends) hurt (- hurt back))
				(elem-set minds (+ m +keep_had) (float (+ on_piece 1)))
				(elem-set minds (+ m +keep_charges) (+ (elem-get minds (+ m +keep_charges)) 1.0)))
			(if (and (> cleared 0.0) (> hurt +pack_hurt) (> (elem-get pieces (+ row_was +tell_there)) 0.0) (/= had on_piece))
				(elem-set minds (+ m +keep_missed) (+ (elem-get minds (+ m +keep_missed)) 1.0)))
			(if (and (= exam +sit_none) (< (chance seed thing +chance_knock) knock_odds))
				(setq hurt (+ hurt (mix knock_least knock_most (chance seed thing +chance_knocks)))))
			(elem-set minds (+ m +keep_hurt) hurt)
			;all it can take, and that is the end of it, as a fall is
			(if (and (>= hurt 1.0) (= ended +rl_end_on)) (setq ended +rl_end_good))
			(elem-set earned (+ e +rl_earned_paid) (- (+ earns (* treat cleared) (* pack_paid back)) (if (= ended +rl_end_good) fall 0.0) (* lean_cost (- 1.0 up)) (* change_cost change) (* touch_cost (elem-get minds (+ m +keep_crowded)) (elem-get minds (+ m +keep_solid)))
				(if (> pace 0.0) (* stray_cost (min stray_most (abs (- (dot (- body (course-at far)) (course-side far)) (elem-get minds (+ m +keep_lane)))))) 0.0)))
			(elem-set earned (+ e +rl_earned_end) (float ended))
			(elem-set minds (+ m +keep_stuck) stuck)
			(elem-set minds (+ m +keep_age) age)
			(elem-set minds (+ m +keep_metres) (+ (elem-get minds (+ m +keep_metres)) gain))
			(elem-set minds (+ m +keep_treats) (+ (elem-get minds (+ m +keep_treats)) cleared))
			(if fallen (elem-set minds (+ m +keep_falls) (+ (elem-get minds (+ m +keep_falls)) 1.0))
				(if (= ended +rl_end_good) (elem-set minds (+ m +keep_stucks) (+ (elem-get minds (+ m +keep_stucks)) 1.0))))
			;an exam is of the first piece it is put on, or of so many from there on among
			;its mates, and the piece it is on is kept till it is over
			(defq passed (and (> cleared 0.0) (or (/= exam +sit_among) (>= (elem-get minds (+ m +keep_treats)) sit_pieces))) sat (int (floor (/ was +piece_metres))))
			(when (= (int (elem-get minds (+ m +keep_exam))) +exam_none)
				(elem-set minds (+ m +keep_sat) (float (if (and (> turned_from 0) (>= sat turned_from)) (piece-over sat) sat)))
				(if (or passed (/= ended +rl_end_on)) (elem-set minds (+ m +keep_exam) (float (if passed +exam_cleared (if fallen +exam_fell +exam_stuck)))))
				(elem-set minds (+ m +keep_took) age))
			;now and then it is shoved
			(when (and (= exam +sit_none) (= ended +rl_end_on) (< (chance seed thing +chance_shove) shove_odds))
				(setq i (hit-at first_at q (* shove_most (vec3 (either-way thing +chance_shove_x) 0.0 (either-way thing +chance_shove_z))))))
			;what it carries bears down on it, and it is asked for something else
			(when (and (= exam +sit_none) (= ended +rl_end_on))
				(setq i (hit-at first_at q (vec3 0.0 (- (* dt gravity (elem-get minds (+ m +keep_load)))) 0.0)))
				(if (or (< (chance seed thing +chance_ask) ask_odds) (and (< pace 0.0) (<= far (+ back_to look_step))))
					(elem-set minds (+ m +keep_pace) (ask-of thing (heading-of q)))))))
	(when (or fresh (/= ended +rl_end_on))
		;half of a squad go the other way, others of the next squad's, but none where each
		;sits by itself
		(defq wide (- piece_to piece_from) back (if (or (= turned_from 0) (= exam +sit_alone)) 0 (logand (+ row_of kind) 1))
			piece (+ piece_from (if (= exam +sit_none) (least-of (- wide 1) (int (* (float wide) (chance seed thing +chance_piece)))) (- row_of (* wide (/ row_of wide))))))
		;those of an exam sat together are all on one course, half from each end of it, two
		;abreast, so all of the one half meet all of the other
		(defq pair (/ kind 2) rank (+ sit_from (/ pair 2)))
		(if (= exam +sit_among) (setq piece (if (= back 1) (- (piece-last piece) rank) (+ (piece-first piece) rank))))
		;the last of a course is where it ends, and the first where it does the other way
		(cond
			((= back 1) (setq piece (piece-over (most-of piece (+ (piece-first piece) 1)))))
			(:t (setq piece (least-of piece (- (piece-last piece) 1)))))
		;or where a mate of its is, or on the next piece, to meet it, if that goes the other way
		(defq join (elem-get minds (+ m +keep_join)) join_piece (int (floor (/ join +piece_metres))) join_back (if (and (> turned_from 0) (>= join_piece turned_from)) 1 0) join_level (- join_piece (* join_back turned_from)))
		(when (and (= exam +sit_none) (not fresh) (>= join 0.0) (>= join_level piece_from) (< join_level piece_to) (< (chance seed thing +chance_joins) join_odds))
			(setq piece (if (= join_back back) join_piece (- (piece-over join_piece) 1)))
			(setq piece (most-of (piece-first piece) (least-of piece (- (piece-last piece) 1)))))
		(defq at_first (piece-first piece))
		;at the start of a course there is nothing behind it to stand on
		(setq far (+ (* (float piece) +piece_metres) (if (= piece at_first) start_on start_in)))
		;before a bridge it is too tall for, at the foot of a ramp of it
		(defq side_by (either-way thing +chance_side) over (if (shut-at (* piece +tell_size) plan) (* +lane_apart (float (/ +lanes_many 2)) (if (< side_by 0.0) -1.0 1.0)) 0.0))
		(setq i (put-at thing far (cond ((/= over 0.0) over) ((= exam +sit_alone) 0.0) ((= exam +sit_among) (if (= (logand pair 1) 0) sit_side (- sit_side))) (:t (* start_side side_by))) (if (/= exam +sit_none) 0.0 (* (if (< (chance seed thing +chance_turns) start_far_odds) start_far start_turn) (either-way thing +chance_turn)))))
		(for (k +keep_try_first +keep_school_first) (elem-set minds (+ m k) 0.0))
		(elem-set minds (+ m +keep_hurt) (cond ((/= exam +sit_none) hurt_exam) ((< (chance seed thing +chance_hurt) hurt_odds) (* hurt_most (chance seed thing +chance_hurts))) (:t 0.0)))
		(for (k 0 +act_size) (elem-set minds (+ m +keep_acts k) 0.0))
		(if fresh (for (k +keep_school_first +keep_acts) (elem-set minds (+ m k) 0.0)))
		(if (= exam +sit_none) (elem-set minds (+ m +keep_phase) (chance seed thing +chance_phase)))
		(elem-set minds (+ m +keep_far) far)
		(elem-set minds (+ m +keep_lane) over)
		(setq q (at4 (+ first_at +state_row_turn)) body (+ (middle3 g) (at3 first_at)))
		(elem-set minds (+ m +keep_pace) (if (= exam +sit_none) (ask-of thing (heading-of q)) 1.0))
		(if (and (= exam +sit_none) (< (chance seed thing +chance_loads) load_odds)) (elem-set minds (+ m +keep_load) (* load_most (chance seed thing +chance_load)))))
	;what it stands on is the piece it is on, and the one each side of that
	(defq here (int (floor (/ far +piece_metres))) row (* here +tell_size) course_first (int (elem-get pieces (+ row +tell_course_first))) course_last (int (elem-get pieces (+ row +tell_course_last)))
		one (* (most-of course_first (- here 1)) +tell_size) two (* (least-of course_last (+ here 1)) +tell_size)
		;those of a course gone over the other way are in the order they are to one that
		;is not
		one_first (int (elem-get pieces (+ one +tell_solid_first))) two_first (int (elem-get pieces (+ two +tell_solid_first))) solid_first (least-of one_first two_first)
		solid_many (- (most-of (+ one_first (int (elem-get pieces (+ one +tell_solids)))) (+ two_first (int (elem-get pieces (+ two +tell_solids))))) solid_first))
	(elem-set grounds (+ (* thing +ground_row_size) +ground_row_first) solid_first)
	(elem-set grounds (+ (* thing +ground_row_size) +ground_row_many) solid_many)
	;how it leans, goes and spins, as it is to itself
	(defq facing (heading-of q) up_in (quatw-back q (vec3 0.0 1.0 0.0)) vel (quatw-back q (at3 (+ first_at +state_row_vel))) spin (quatw-back q (at3 (+ first_at +state_row_spin)))
		end (- (* (float (+ course_last 1)) +piece_metres) far_step) lane (elem-get minds (+ m +keep_lane)) to_lane 0.0)
	;the next charge pack there is, how far off that is, and how far to a side of its way
	(defq hurt (elem-get minds (+ m +keep_hurt)) pack (pack-on here course_last (int (elem-get minds (+ m +keep_had))) body) pack_row (* (most-of pack 0) +tell_size)
		pack_off (if (< pack 0) (vec3 0.0) (- (vec3 (elem-get pieces (+ pack_row +tell_pack)) (:y body) (elem-get pieces (+ pack_row +tell_pack 2))) body))
		pack_beside (if (< pack 0) 0.0 (dot (- (+ body pack_off) (course-at (+ far (length pack_off)))) (course-side (+ far (length pack_off))))) pull (if (or (< pack 0) (<= hurt +pack_hurt)) 0.0 (* pack_pull hurt)))
	;the lane it is to be in, that which costs least, the middle as it holds or backs
	(elem-set minds (+ m +keep_beside) (dot (- body (course-at far)) (course-side far)))
	(when (> (elem-get minds (+ m +keep_pace)) 0.0)
		(defq floor_now (- (:y body) (elem-get plans (+ plan +plan_up))) high (+ (:y body) see_over) least 1000.0 on_far (min far (- end (* lane_step (float lane_looks))))
			;too tall for a bridge here, or on the next piece, it goes over by the outer lanes
			shut (or (and (< (- far (* (float here) +piece_metres)) (* bridge_past +piece_metres)) (shut-at row plan)) (and (< here course_last) (shut-at (+ row +tell_size) plan)))
			;and half a square to one and a half ahead, the middle of a square, where a lane
			;with no floor is left in good time
			mid_far (* +piece_metres (+ 0.5 (float (least-of course_last (int (floor (+ (/ far +piece_metres) 0.5))))))) mid_at (course-at mid_far) mid_side (course-side mid_far)
			out (* +lane_apart (float (+ (/ +lanes_many 2) 1))) before (rough-of on_far (- out) floor_now high solid_first solid_many) its (rough-of on_far (- +lane_apart out) floor_now high solid_first solid_many))
		(for (l 0 +lanes_many)
			(defq x (* +lane_apart (float (- l (/ +lanes_many 2)))) after (rough-of on_far (+ x +lane_apart) floor_now high solid_first solid_many)
				cost (+ (* lane_mate (elem-get minds (+ m +keep_taken l))) (* lane_rough (+ its (* 0.5 (max before after)))) (* lane_change (abs (- x lane))) (* lane_out (abs x)) (* pull (abs (- x pack_beside))) (if (and shut (< (abs x) +lane_over)) lane_shut 0.0)
					(if (< (ground-under (vec3 (+ (:x mid_at) (* x (:x mid_side))) (+ (:y mid_at) see_over) (+ (:z mid_at) (* x (:z mid_side)))) solid_first solid_many) (- (:y mid_at) void_deep)) lane_void 0.0)))
			(if (< cost least) (setq least cost to_lane x))
			(setq before its its after)))
	(setq lane (+ lane (clamp (- to_lane lane) (- (* dt lane_rate)) (* dt lane_rate))))
	(elem-set minds (+ m +keep_lane) lane)
	(defq near_at (min end (+ far look_ahead)) later_at (min end (+ far look_on))
		astray (astray-of body (+ (course-at near_at) (* lane (course-side near_at))) facing) later (astray-of body (+ (course-at later_at) (* lane (course-side later_at))) facing) phase (* 2.0 pi (elem-get minds (+ m +keep_phase))))
	;holding, it is to face as it is asked
	(when (= (elem-get minds (+ m +keep_pace)) 0.0)
		(setq astray (turned-by (- (elem-get minds (+ m +keep_face)) facing)) later astray))
	(elem-set minds (+ m +keep_astray) astray)
	;what one on two feet keeps them under it by
	(elem-set minds (+ m +keep_tip) (- (:z up_in)))
	(elem-set minds (+ m +keep_tip_by) (:x spin))
	(elem-set minds (+ m +keep_along) (:z vel))
	(setq i (sense3 (+ o +sense_up) up_in))
	(setq i (sense3 (+ o +sense_vel) (clamp vel (vec3 (- sense_most)) (vec3 sense_most))))
	(setq i (sense3 (+ o +sense_spin) (clamp (* spin_part spin) (vec3 (- sense_most)) (vec3 sense_most))))
	(elem-set obs (+ o +sense_near_sin) (sin astray))
	(elem-set obs (+ o +sense_near_cos) (cos astray))
	(elem-set obs (+ o +sense_later_sin) (sin later))
	(elem-set obs (+ o +sense_later_cos) (cos later))
	(elem-set obs (+ o +sense_phase_sin) (sin phase))
	(elem-set obs (+ o +sense_phase_cos) (cos phase))
	;its legs
	(for (k +sense_hip +sense_acts) (elem-set obs (+ o k) 0.0))
	(for (leg 0 +legs_most)
		(if (>= leg (int (elem-get plans (+ plan +plan_legs)))) (break))
		(defq limb (+ first_at (* (+ +robot_part_legs (* leg +leg_part_size)) +state_row_size))
			upper (+ limb (* +leg_part_upper +state_row_size)) lower (+ limb (* +leg_part_lower +state_row_size)) foot (+ limb (* +leg_part_foot +state_row_size)) hip (bend-of first_at upper) knee (bend-of upper lower))
		(elem-set obs (+ o +sense_hip leg) (:x hip))
		(elem-set obs (+ o +sense_knee leg) (- (:x knee) knee_rests))
		(elem-set obs (+ o +sense_hip_rate leg) (clamp (* rate_part (:y hip)) (- sense_most) sense_most))
		(elem-set obs (+ o +sense_knee_rate leg) (clamp (* rate_part (:y knee)) (- sense_most) sense_most))
		(elem-set obs (+ o +sense_press leg) (min press_top (* (elem-get plans (+ plan +plan_press_part)) (elem-get state (+ foot +state_row_press))))))
	;the slope under each foot of one on two legs, that lays them flat on it
	(when (= (elem-get plans (+ plan +plan_legs)) 2.0)
		(for (leg 0 2)
			(defq foot (+ first_at (* (+ +robot_part_legs (* leg +leg_part_size) +leg_part_foot) +state_row_size))
				from (+ (middle3 g) (at3 foot) (at3 (+ foot +state_row_on)) (vec3 0.0 sole_over 0.0)) by (* sole_half (vec3 (sin facing) 0.0 (cos facing)))
				toe (ground-under (+ from by) solid_first solid_many) heel (ground-under (- from by) solid_first solid_many) mid (ground-under from solid_first solid_many))
			(elem-set minds (+ m +keep_slope leg) (if (< (abs (- (+ toe heel) (* 2.0 mid))) sole_flat) (clamp (atan2 (- toe heel) (* 2.0 sole_half)) (- sole_most) sole_most) 0.0))))
	(for (k 0 +act_size) (elem-set obs (+ o +sense_acts k) (elem-get minds (+ m +keep_acts k))))
	;how high the ground is about it, a row across at a time, from just behind its
	;back feet on
	(defq side (vec3 (cos facing) 0.0 (- (sin facing))) on (vec3 (sin facing) 0.0 (cos facing)) floor_at (- (:y body) (elem-get plans (+ plan +plan_up))))
	(for (k 0 +feel_places)
		(defq along (/ k +feel_across) across (- k (* along +feel_across))
			from (+ body (* side (* feel_side (float (- across (/ +feel_across 2))))) (* on (- (* feel_step (float along)) feel_back)) (vec3 0.0 see_over 0.0)))
		(elem-set obs (+ o +sense_ground k) (* ground_part (clamp (- (ground-under from solid_first solid_many) floor_at) -1.0 1.0))))
	(for (k 0 +mates_size) (elem-set obs (+ o +sense_mates k) (elem-get minds (+ m +keep_seen k))))
	(elem-set obs (+ o +sense_pace) (elem-get minds (+ m +keep_pace)))
	(elem-set obs (+ o +sense_load) (elem-get minds (+ m +keep_load)))
	(elem-set obs (+ o +sense_hurt) hurt)
	(elem-set obs (+ o +sense_pack_near) (if (< pack 0) 0.0 (- 1.0 (/ (length pack_off) pack_far))))
	(elem-set obs (+ o +sense_pack_side) (/ (dot pack_off side) pack_far))
	(elem-set obs (+ o +sense_pack_ahead) (/ (dot pack_off on) pack_far)))
