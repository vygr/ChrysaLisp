;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Things made of parts held together by joints, a step of them, a
; kernel: each index is one thing, a robot, all of a run made alike, and
; each on its own among the same solids. ./jointed.inc says what is done,
; and ./jointed_rows.inc has the rows of the buffers.
;
; A float is good to one part in some eight million, and a small step is a
; thousandth of a second, so a place is kept as where the part was as the
; small step began and how far it has gone since, that small and so exact,
; and all of a thing's places are from a middle of its own near it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/quat.shader")
(import "./jointed_rows.inc")

;the way two boxes are least in each other: an axis of the first, one of the
;second, or across an edge of each; and which place of two that meet a meet is,
;so one is known again: of a face, a corner of it, where an edge of it comes in
;over the other and where it goes out, a corner of the other under it; or the
;one of two edges
(enums +least 0
	(erange first 3)
	(erange second 3)
	(erange edges 9))
(enums +place 0
	(erange corner 4)
	(erange comes_in 4)
	(erange goes_out 4)
	(erange under 4)
	(erange edges 9)
	(erange spare 7))

;each part of each thing, a +state_row
(defbuffer state :float :write)
;where the middle of each thing is, in the world
(defbuffer middles :float :write)
;what each thing meets, whole numbers, a +near_row and a +beside_row for each of
;its parts. It starts as 0, and is kept from step to step
(defbuffer near :int :write)
;the meets themselves, a +meets_row
(defbuffer meets :float :write)
;how the things are made, each a +made_row, its parts, a +part_row, its joints,
;a +joint_row, the shapes of its parts, a +shape_row, and the pairs of parts that
;may meet, a +pair_row
(defbuffer design :float :read)
;what each joint's motor is told, a +aim_row
(defbuffer aims :float :read)
;what there is to stand on, a +solid_row, and which of them each thing is
;among and how it is made, a +ground_row: a course of its own, or all of them
(defbuffer solids :float :read)
(defbuffer grounds :int :read)

;how many parts and joints a thing has room for in state and in aims, and how
;many small steps to do
(definput :int parts 9)
(definput :int joints 8)
(definput :int steps 16)
;how long a small step is, seconds, and the pull on all
(definput :float h 0.001)
(definput :vec3 pull)

(defconst
	;how near two are looked at as if they met; the small steps they are not
	;looked for again in, bits of the count; how much lower than the top of a
	;solid a sole may be and be on it, not against its side; how much worse a
	;face must be for an edge to be taken; how far a place may be from where it
	;was and be the one place; how much of a press is kept, a small step;
	;and how much of what a wheel's motor was short by it goes on turning harder
	;by, a small step, as has a heavy body on light wheels held and not rocked; and how
	;fast what was in another as a small step began is brought out of it, metres a
	;second, out of a solid and out of another part: all of it at once is thrown out,
	;as fast as it was deep
	meet_near 0.01 look_mask 3 step_up 0.003 edge_worse 0.002 same_place 0.01 press_kept 0.7 motor_learns 0.016 out_most 2.0 apart_most 0.5
	;the key of a meet: which of its shape, and which solid or, own and up, which
	;shape of its own, by its place on that, a +place
	key_shape 65536 key_own 32768
	reach_more 0.1 square 8.0 square_far 6.0 tiny "0.000000001"
	;a ball joint that twists as far as this goes all the way round, radians
	twist_all 3.14)

(defun at3 :vec3 (:int i)
	(vec3 (elem-get state i) (elem-get state (+ i 1)) (elem-get state (+ i 2))))

(defun at4 :vec4 (:int i)
	(vec4 (elem-get state i) (elem-get state (+ i 1)) (elem-get state (+ i 2)) (elem-get state (+ i 3))))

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

(defun made3 :vec3 (:int i)
	(vec3 (elem-get design i) (elem-get design (+ i 1)) (elem-get design (+ i 2))))

(defun made4 :vec4 (:int i)
	(vec4 (elem-get design i) (elem-get design (+ i 1)) (elem-get design (+ i 2)) (elem-get design (+ i 3))))

(defun solid3 :vec3 (:int i)
	(vec3 (elem-get solids i) (elem-get solids (+ i 1)) (elem-get solids (+ i 2))))

(defun solid4 :vec4 (:int i)
	(vec4 (elem-get solids i) (elem-get solids (+ i 1)) (elem-get solids (+ i 2)) (elem-get solids (+ i 3))))

;turns are quaternions, w x y z in the four
(defun turn-after :vec4 (:vec4 a b)
	(defq u (:yzw a) v (:yzw b))
	(vec4 (- (* (:x a) (:x b)) (dot u v)) (+ (* v (:x a)) (* u (:x b)) (cross u v))))

;a part is known by where it is in state, p, and in design, d; the first of a
;thing's, in design, is parts_at

;where a part is now
(defun part-at :vec3 (:int p)
	(+ (at3 p) (at3 (+ p +state_row_on))))

;a way or an arm of a part's own as it is in the world, and one of the
;world's as it is to the part
(defun part-out :vec3 (:int p :vec3 v)
	(quatw-turn (at4 (+ p +state_row_turn)) v))

(defun part-in :vec3 (:int p :vec3 v)
	(quatw-back (at4 (+ p +state_row_turn)) v))

;how much a part is turned by a twist, its inertia turned as it is
(defun part-ease :vec3 (:int p d :vec3 v)
	(defq q (at4 (+ p +state_row_turn)))
	(quatw-turn q (* (quatw-back q v) (made3 (+ d +part_row_ease)))))

;a part turned by v, the axis as long as the angle, small
(defun part-spun :int (:int p :vec3 v)
	(defq q (at4 (+ p +state_row_turn)))
	(set4 (+ p +state_row_turn) (normalize (+ q (* 0.5 (turn-after (vec4 0.0 v) q))))))

;a part pushed at arm from its middle
(defun part-moved :int (:int p d :vec3 arm push)
	(defq i (set3 (+ p +state_row_on) (+ (at3 (+ p +state_row_on)) (* push (elem-get design d)))))
	(part-spun p (part-ease p d (cross arm push))))

;how easily a part is moved a way at arm from its middle
(defun part-light :float (:int p d :vec3 arm way)
	(defq twist (cross arm way))
	(+ (elem-get design d) (dot twist (part-ease p d twist))))

;the two places of a joint brought to one
(defun joint-close :int (:int pa da pb db :vec3 on_a on_b)
	(defq arm_a (part-out pa on_a) arm_b (part-out pb on_b)
		off (+ (- (at3 pb) (at3 pa)) (- (at3 (+ pb +state_row_on)) (at3 (+ pa +state_row_on))) (- arm_b arm_a)) long (length off) i 0)
	(when (> long tiny)
		(defq way (/ off long) push (* way (/ long (+ (part-light pa da arm_a way) (part-light pb db arm_b way)))))
		(setq i (part-moved pa da arm_a push))
		(setq i (part-moved pb db arm_b (- push))))
	i)

;the first part turned from the second, by angle about way, soft how much
;it gives, and most the most it may be turned by
(defun joint-turn :int (:int pa da pb db :vec3 way :float angle soft most)
	(defq ease_a (part-ease pa da way) ease_b (part-ease pb db way)
		push (clamp (/ angle (+ (dot way ease_a) (dot way ease_b) soft)) (- most) most)
		i (part-spun pa (* ease_a push)))
	(part-spun pb (* ease_b (- push))))

(defun joint-angle :float (:int pa pb j)
	(defq qa (at4 (+ pa +state_row_turn)) axis (quatw-turn qa (made3 (+ j +joint_row_axis_a))) ra (quatw-turn qa (made3 (+ j +joint_row_ref_a))) rb (part-out pb (made3 (+ j +joint_row_ref_b))))
	(atan2 (dot (cross ra rb) axis) (dot ra rb)))

;how far the second part of a ball joint leans from a way of the first's own,
;and about which way, none if it is that way
(defun ball-lean :vec4 (:int pa pb j :vec3 way)
	(defq way_a (part-out pa way) way_b (part-out pb (made3 (+ j +joint_row_axis_b))) off (cross way_a way_b) long (length off))
	(vec4 (/ off (max long tiny)) (if (> long tiny) (atan2 long (dot way_a way_b)) 0.0)))

;the way a ball joint's motor is to have its second part, the first's own: the
;straight way, leant about the way across it and about the way ahead
(defun ball-way :vec3 (:int j :float across ahead)
	(defq axis (made3 (+ j +joint_row_axis_a)) ref (made3 (+ j +joint_row_ref_a)) about (+ (* ref across) (* (cross ref axis) ahead)) long (length about))
	(+ (* axis (cos long)) (* (cross about axis) (if (> long 0.0001) (/ (sin long) long) 1.0))))

;a ball joint that does not twist all the way round for one small step: its motor
;brings it to a twist too, and it goes no further than it may, off the way that
;is straight of the first part's own
(defun ball-twist :int (:int pa da pb db j aim :float most far)
	(defq way (part-out pa (made3 (+ j +joint_row_axis_a))) angle (joint-angle pa pb j) i 0)
	(if (> most 0.0) (setq i (joint-turn pa da pb db way (- angle (elem-get aims (+ aim +aim_row_twist))) (/ 1.0 (* (elem-get aims (+ aim +aim_row_stiff)) h h)) (* most h h))))
	(cond
		((< angle (- far)) (setq i (joint-turn pa da pb db way (+ angle far) 0.0 1000000.0)))
		((> angle far) (setq i (joint-turn pa da pb db way (- angle far) 0.0 1000000.0))))
	i)

;a ball joint for one small step: its motor, how far it goes, and its place
(defun ball-hold :int (:int pa da pb db j aim)
	(defq most (elem-get aims (+ aim +aim_row_most)) high (elem-get design (+ j +joint_row_high)) far (elem-get design (+ j +joint_row_low)) lean (vec4 0.0) i 0)
	(if (< far twist_all) (setq i (ball-twist pa da pb db j aim most far)))
	(when (> most 0.0)
		(setq lean (ball-lean pa pb j (ball-way j (elem-get aims aim) (elem-get aims (+ aim +aim_row_b)))))
		(if (> (:w lean) 0.0) (setq i (joint-turn pa da pb db (:xyz lean) (:w lean) (/ 1.0 (* (elem-get aims (+ aim +aim_row_stiff)) h h)) (* most h h)))))
	(setq lean (ball-lean pa pb j (made3 (+ j +joint_row_axis_a))))
	(if (> (:w lean) high) (setq i (joint-turn pa da pb db (:xyz lean) (- (:w lean) high) 0.0 1000000.0)))
	(joint-close pa da pb db (made3 (+ j +joint_row_arm_a)) (made3 (+ j +joint_row_arm_b))))

;a hinge for one small step: its motor, its ends, its axis and its place
(defun joint-hold :int (:int first parts_at j aim)
	(defq a (int (elem-get design j)) b (int (elem-get design (+ j +joint_row_b))) pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size))
		da (+ parts_at (* a +part_row_size)) db (+ parts_at (* b +part_row_size)))
	(if (> (elem-get design (+ j +joint_row_ball)) 0.0) (return (ball-hold pa da pb db j aim)))
	(defq angle (joint-angle pa pb j) way (part-out pa (made3 (+ j +joint_row_axis_a)))
		most (elem-get aims (+ aim +aim_row_most)) low (elem-get design (+ j +joint_row_low)) high (elem-get design (+ j +joint_row_high)) i 0)
	(if (and (> most 0.0) (> (elem-get aims (+ aim +aim_row_stiff)) 0.0))
		(setq i (joint-turn pa da pb db way (- angle (elem-get aims aim)) (/ 1.0 (* (elem-get aims (+ aim +aim_row_stiff)) h h)) (* most h h))))
	(cond
		((< angle low) (setq i (joint-turn pa da pb db way (- angle low) 0.0 1000000.0)))
		((> angle high) (setq i (joint-turn pa da pb db way (- angle high) 0.0 1000000.0))))
	(defq off (cross (part-out pa (made3 (+ j +joint_row_axis_a))) (part-out pb (made3 (+ j +joint_row_axis_b)))) long (length off))
	(if (> long tiny) (setq i (joint-turn pa da pb db (/ off long) long 0.0 1000000.0)))
	(joint-close pa da pb db (made3 (+ j +joint_row_arm_a)) (made3 (+ j +joint_row_arm_b))))

;how fast a part goes changed by a push at arm from its middle
(defun part-pushed :int (:int p d :vec3 arm push)
	(defq i (set3 (+ p +state_row_vel) (+ (at3 (+ p +state_row_vel)) (* push (elem-get design d)))))
	(set3 (+ p +state_row_spin) (+ (at3 (+ p +state_row_spin)) (part-ease p d (cross arm push)))))

;how fast a place of a part goes, at arm from its middle
(defun part-goes :vec3 (:int p :vec3 arm)
	(+ (at3 (+ p +state_row_vel)) (cross (at3 (+ p +state_row_spin)) arm)))

;the turning of a joint slowed, never turned round; or a wheel's motor, that
;brings it to how fast it is to turn, as hard as it may, and is kept in meets:
;the ground turns a wheel again as soon as it is stopped, so what held it has to
;be there before it does, or it creeps down a slope with its brakes on
(defun joint-slow :int (:int first parts_at j aim motor)
	(defq damp (elem-get aims (+ aim +aim_row_damp)) most (elem-get aims (+ aim +aim_row_most)) wheel (and (> most 0.0) (<= (elem-get aims (+ aim +aim_row_stiff)) 0.0)) i 0)
	(when (or wheel (> damp 0.0))
		(defq a (int (elem-get design j)) b (int (elem-get design (+ j +joint_row_b))) pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size))
			way (part-out pa (made3 (+ j +joint_row_axis_a))))
		;a ball's is whichever way it is turning
		(when (> (elem-get design (+ j +joint_row_ball)) 0.0)
			(setq way (- (at3 (+ pb +state_row_spin)) (at3 (+ pa +state_row_spin))))
			(if (< (length way) tiny) (return i))
			(setq way (normalize way)))
		(defq ease_a (part-ease pa (+ parts_at (* a +part_row_size)) way) ease_b (part-ease pb (+ parts_at (* b +part_row_size)) way)
			light (+ (dot way ease_a) (dot way ease_b)) spin_a (at3 (+ pa +state_row_spin)) spin_b (at3 (+ pb +state_row_spin))
			by (dot (- spin_b spin_a) way) push (/ (* by (min 1.0 (* damp h light))) light))
		(when wheel
			(defq short (/ (- by (elem-get aims aim)) light) kept (elem-get meets motor) hardest (* most h))
			(setq push (clamp (+ short kept) (- hardest) hardest))
			(elem-set meets motor (clamp (+ kept (* motor_learns short)) (- hardest) hardest)))
		(setq i (set3 (+ pa +state_row_spin) (+ spin_a (* ease_a push))))
		(setq i (set3 (+ pb +state_row_spin) (- spin_b (* ease_b push)))))
	i)

;is a solid in a box that goes from least up to most
(defun solid-by :bool (:int s :vec3 most least)
	(defq low (- (solid3 (+ s +solid_row_low)) most) top (- least (solid3 (+ s +solid_row_high))))
	(<= (max (max (:x low) (max (:y low) (:z low))) (max (:x top) (max (:y top) (:z top)))) 0.0))

;is a solid within reach of a place, each way
(defun solid-near :bool (:int s :vec3 at reach)
	(solid-by s (+ at reach) (- at reach)))

;what is in meets, and in the room to work in: the two boxes that are looked
;at, where each is, its turn and half its size, then the parts they are of,
;the solid and the grip
(defun meet3 :vec3 (:int i)
	(vec3 (elem-get meets i) (elem-get meets (+ i 1)) (elem-get meets (+ i 2))))

(defun meet4 :vec4 (:int i)
	(vec4 (elem-get meets i) (elem-get meets (+ i 1)) (elem-get meets (+ i 2)) (elem-get meets (+ i 3))))

(defun meet-set3 :int (:int i :vec3 v)
	(elem-set meets i (:x v))
	(elem-set meets (+ i 1) (:y v))
	(elem-set meets (+ i 2) (:z v))
	i)

(defun meet-set4 :int (:int i :vec4 v)
	(elem-set meets i (:x v))
	(elem-set meets (+ i 1) (:y v))
	(elem-set meets (+ i 2) (:z v))
	(elem-set meets (+ i 3) (:w v))
	i)

(defun box-set :int (:int r :vec3 at :vec4 q :vec3 half)
	(defq i (meet-set3 r at))
	(setq i (meet-set4 (+ r +box_row_turn) q))
	(meet-set3 (+ r +box_row_half) half))

(defun unit :vec3 (:int i)
	(vec3 (if (= i 0) 1.0 0.0) (if (= i 1) 1.0 0.0) (if (= i 2) 1.0 0.0)))

(defun along :float (:vec3 v :int i)
	(if (= i 0) (:x v) (if (= i 1) (:y v) (:z v))))

(defun side :float (:float v)
	(if (< v 0.0) -1.0 1.0))

(defun sides :vec3 (:vec3 v)
	(vec3 (side (:x v)) (side (:y v)) (side (:z v))))

;the way two boxes are least in each other, or furthest apart: -1 if they are
;not near, 0 to 2 an axis of the first, 3 to 5 of the second, from 6 one across
;an edge of each. A face that is up, the second's, that the first is on or
;hardly under is taken whatever is nearer: a floor of many boxes has no seams
(defun boxes-way :int (:int one two :vec3 up)
	(defq qa (meet4 (+ one +box_row_turn)) ha (meet3 (+ one +box_row_half)) hb (meet3 (+ two +box_row_half)) qb (meet4 (+ two +box_row_turn))
		q (turn-after (vec4 (:x qa) (- (:yzw qa))) qb) d (quatw-back qa (- (meet3 two) (meet3 one)))
		b0 (quatw-turn q (unit 0)) b1 (quatw-turn q (unit 1)) b2 (quatw-turn q (unit 2)) db (vec3 (dot d b0) (dot d b1) (dot d b2))
		out_a (- (abs d) ha (+ (* (:x hb) (abs b0)) (* (:y hb) (abs b1)) (* (:z hb) (abs b2))))
		out_b (- (abs db) hb (vec3 (dot ha (abs b0)) (dot ha (abs b1)) (dot ha (abs b2)))) best -1000000.0 way -1)
	(if (> (max (max (:x out_a) (max (:y out_a) (:z out_a))) (max (:x out_b) (max (:y out_b) (:z out_b)))) meet_near) (return -1))
	(defq rise (* (quatw-back qb up) (- (sides db))))
	(for (i 0 3)
		(if (and (> (along rise i) 0.7) (> (along out_b i) (- step_up))) (return (+ i +least_second)))
		(when (> (along out_b i) best) (setq best (along out_b i) way (+ i +least_second))))
	(for (i 0 3)
		(when (> (along out_a i) (+ best 0.0005)) (setq best (along out_a i) way i)))
	(setq best (+ best edge_worse))
	(for (i 0 3)
		(for (j 0 3)
			(defq across (cross (unit i) (if (= j 0) b0 (if (= j 1) b1 b2))) long (length across))
			(when (> long 0.05)
				(setq across (/ across long))
				(defq out (- (abs (dot d across)) (+ (dot ha (abs across)) (* (:x hb) (abs (dot b0 across))) (* (:y hb) (abs (dot b1 across))) (* (:z hb) (abs (dot b2 across))))))
				(if (> out meet_near) (return -1))
				(when (> out best) (setq best out way (+ +least_edges (* i 3) j))))))
	way)

;a meet put in the bank to be, a place on each of the two and the way from the
;second to the first. One that was in the bank that is, by its key, is still
;held to where it took its grip
(defun meet-add :int (:int first base room id :vec3 at_a at_b way middle)
	(defq bank (- 1 (elem-get near base)) many (elem-get near (+ base +near_row_many bank)))
	(if (>= many +jointed_meets_most) (return 0))
	(defq w (+ room +meets_row_work) a (int (elem-get meets (+ w +work_row_part))) b (int (elem-get meets (+ w +work_row_other))) s (int (elem-get meets (+ w +work_row_solid)))
		pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size)) key (+ (elem-get near (+ base +near_row_word)) id)
		on (part-in pa (- at_a (at3 pa) (at3 (+ pa +state_row_on)))) other (vec3 0.0) out way press 0.0
		old (+ room (* (- 1 bank) +meets_bank)) m (+ room (* bank +meets_bank) (* many +meet_row_size)) i 0)
	(if (< b 0) (setq other (- at_b (- (solid3 (* s +solid_row_size)) middle)))
		(setq other (part-in pb (- at_b (at3 pb) (at3 (+ pb +state_row_on)))) out (part-in pb way)))
	(for (k 0 +jointed_meets_most)
		(when (>= k (elem-get near (+ base +near_row_many_last (- bank)))) (break))
		(when (= (elem-get near (+ base +near_row_keys (* (- 1 bank) +jointed_meets_most) k)) key)
			(defq o (+ old (* k +meet_row_size)) was (meet3 (+ o +meet_row_on)) held (meet3 (+ o +meet_row_held)))
			(when (< (length (- on was)) same_place)
				(setq on was other (+ held (* out (dot (- other held) out))) press (elem-get meets (+ o +meet_row_press))))
			(break)))
	(elem-set meets m (float a))
	(elem-set meets (+ m +meet_row_other) (float b))
	(elem-set meets (+ m +meet_row_solid) (float s))
	(setq i (meet-set3 (+ m +meet_row_way) out))
	(setq i (meet-set3 (+ m +meet_row_on) on))
	(setq i (meet-set3 (+ m +meet_row_held) other))
	(elem-set meets (+ m +meet_row_grip) (elem-get meets (+ w +work_row_grip)))
	(elem-set meets (+ m +meet_row_press) press)
	(elem-set meets (+ m +meet_row_now) 0.0)
	(elem-set near (+ base +near_row_keys (* bank +jointed_meets_most) many) key)
	(elem-set near (+ base +near_row_many bank) (+ many 1))
	1)

;a place of the one face, so far out from the other, the one it is held by,
;put in as a meet if it is near enough
(defun face-add :int (:int first base room id :bool second :vec3 at way :float out :vec3 middle)
	(if (> out meet_near) (return 0))
	(if second (meet-add first base room id at (- at (* way out)) way middle)
		(meet-add first base room id (- at (* way out)) at (- way) middle)))

;a corner of a face from its middle, by its number: + +, - +, - - and + -
(defun face-corner :vec3 (:int e :vec3 eu ev)
	(+ (if (or (= e 0) (= e 3)) eu (- eu)) (if (< e 2) ev (- ev))))

;two boxes that meet by a face, axis k of the box at ref, of the one at inc:
;the face of inc that looks at it, cut to the sides of it: its corners that are
;over the face, where its edges cross the sides, and the corners of the face
;that are under it
(defun faces-meet :int (:int first base room ref inc k :bool second :vec3 middle)
	(defq q (meet4 (+ ref +box_row_turn)) half (meet3 (+ ref +box_row_half)) at (meet3 ref) qi (meet4 (+ inc +box_row_turn)) hi (meet3 (+ inc +box_row_half))
		d (quatw-back q (- (meet3 inc) at)) sign (side (along d k)) way (quatw-turn q (* sign (unit k)))
		u (if (= k 2) 0 (+ k 1)) v (if (= u 2) 0 (+ u 1)) far_u (along half u) far_v (along half v) far (along half k)
		looks (quatw-back qi way) size (abs looks)
		m (if (and (>= (:x size) (:y size)) (>= (:x size) (:z size))) 0 (if (>= (:y size) (:z size)) 1 2))
		m1 (if (= m 2) 0 (+ m 1)) m2 (if (= m1 2) 0 (+ m1 1))
		;the middle of that face and half its sides, in the space of ref
		mid (+ d (quatw-back q (quatw-turn qi (* (unit m) (- (* (side (along looks m)) (along hi m)))))))
		eu (quatw-back q (quatw-turn qi (* (unit m1) (along hi m1)))) ev (quatw-back q (quatw-turn qi (* (unit m2) (along hi m2)))) i 0)
	(for (e 0 4)
		(defq from (+ mid (face-corner e eu ev)) gone (- (+ mid (face-corner (logand (+ e 1) 3) eu ev)) from) t0 0.0 t1 1.0)
		(for (s 0 4)
			(defq sign_s (if (= (logand s 1) 0) 1.0 -1.0) by (* sign_s (if (< s 2) (along gone u) (along gone v)))
				left (- (if (< s 2) far_u far_v) (* sign_s (if (< s 2) (along from u) (along from v)))))
			(cond
				((> by tiny) (setq t1 (min t1 (/ left by))))
				((< by (- tiny)) (setq t0 (max t0 (/ left by))))
				((< left 0.0) (setq t1 -1.0))))
		(when (<= t0 t1)
			;where it comes in, a corner if it begins in there, and where it goes out
			(for (s 0 2)
				(if (and (= s 1) (>= t1 1.0)) (break))
				(defq p (+ from (* gone (if (= s 0) t0 t1))))
				(setq i (face-add first base room (if (= s 1) (+ e +place_goes_out) (if (> t0 0.0) (+ e +place_comes_in) e)) second (+ at (quatw-turn q p)) way (- (* sign (along p k)) far) middle)))))
	(defq face (cross eu ev) lean (along face k))
	(when (> (abs lean) tiny)
		(for (c 0 4)
			(defq flat (+ (* (unit u) (if (= (logand c 1) 0) far_u (- far_u))) (* (unit v) (if (< c 2) far_v (- far_v))) (* (unit k) (* sign far)))
				;along k from the corner to that face
				up (/ (dot (- mid flat) face) lean) p (+ flat (* (unit k) up)) off (- p mid))
			(if (and (< (abs (dot off eu)) (dot eu eu)) (< (abs (dot off ev)) (dot ev ev)))
				(setq i (face-add first base room (+ c +place_under) second (+ at (quatw-turn q p)) way (* sign up) middle)))))
	i)

;two boxes that meet edge to edge, axis i of the first and j of the second:
;the one place, where the two edges are nearest
(defun edges-meet :int (:int first base room one two i j :vec3 middle)
	(defq qa (meet4 (+ one +box_row_turn)) qb (meet4 (+ two +box_row_turn)) ha (meet3 (+ one +box_row_half)) hb (meet3 (+ two +box_row_half)) at_a (meet3 one) at_b (meet3 two)
		ea (quatw-turn qa (unit i)) eb (quatw-turn qb (unit j)) way (normalize (cross ea eb)))
	(if (< (dot way (- at_a at_b)) 0.0) (setq way (- way)))
	(defq pa (+ at_a (quatw-turn qa (* ha (sides (quatw-back qa (- way))) (- (vec3 1.0) (unit i)))))
		pb (+ at_b (quatw-turn qb (* hb (sides (quatw-back qb way)) (- (vec3 1.0) (unit j)))))
		d (- pb pa) c (dot ea eb) s (- 1.0 (* c c)) ta (/ (- (dot d ea) (* c (dot d eb))) s) tb (/ (- (* c (dot d ea)) (dot d eb)) s)
		on_a (+ pa (* ea (clamp ta (- (along ha i)) (along ha i)))) on_b (+ pb (* eb (clamp tb (- (along hb j)) (along hb j)))))
	(meet-add first base room (+ +place_edges (* i 3) j) on_a on_b way middle))

;the two boxes in the room to work in looked at, and what meets put in
(defun boxes-meet :int (:int first base room :vec3 up middle)
	(defq one (+ room +meets_row_work) two (+ one +box_row_size) way (boxes-way one two up))
	(if (< way 0) (return 0))
	(if (< way +least_second) (return (faces-meet first base room one two way :nil middle)))
	(if (< way +least_edges) (return (faces-meet first base room two one (- way +least_second) :t middle)))
	(edges-meet first base room one two (/ (- way +least_edges) 3) (- way +least_edges (* 3 (/ (- way +least_edges) 3))) middle))

;a shape of a part put in the room to work in, as the first of the two or the
;second
(defun shape-set :int (:int first room which shape)
	(defq p (+ first (* (int (elem-get design shape)) +state_row_size)) q (at4 (+ p +state_row_turn)))
	(box-set (+ room +meets_row_work (* which +box_row_size)) (+ (at3 p) (at3 (+ p +state_row_on)) (quatw-turn q (made3 (+ shape +shape_row_at))))
		(turn-after q (made4 (+ shape +shape_row_turn))) (made3 (+ shape +shape_row_half))))

;all that a thing's shapes meet, looked for again: the solids near each part,
;and its own parts, each pair that may and is near
(defun look-close :int (:int first parts_at base room :vec3 middle)
	(defq bank (- 1 (elem-get near base)) made (- parts_at +made_row_size) shapes (int (elem-get design (+ made +made_row_shapes))) pairs (int (elem-get design (+ made +made_row_pairs)))
		shape_first (+ parts_at (* (int (elem-get design made)) +part_row_size) (* (int (elem-get design (+ made +made_row_joints))) +joint_row_size)) pair_first (+ shape_first (* shapes +shape_row_size)) w (+ room +meets_row_work) i 0)
	(elem-set near (+ base +near_row_many bank) 0)
	(for (k 0 +jointed_shapes_most)
		(when (>= k shapes) (break))
		(defq shape (+ shape_first (* k +shape_row_size)) a (int (elem-get design shape)) beside (+ base +near_row_about +about_row_size (* a +beside_row_size)) many (elem-get near beside))
		(when (> many 0)
			(setq i (shape-set first room 0 shape))
			(defq at (+ (meet3 w) middle) r (vec3 (+ (elem-get design (+ shape +shape_row_reach)) meet_near)))
			(for (n 0 +jointed_beside_most)
				(when (>= n many) (break))
				(defq s (elem-get near (+ beside +beside_row_which n)) solid (* s +solid_row_size))
				(when (solid-near solid at r)
					(setq i (box-set (+ w +work_row_two) (- (solid3 solid) middle) (solid4 (+ solid +solid_row_turn)) (solid3 (+ solid +solid_row_half))))
					(elem-set meets (+ w +work_row_part) (float a))
					(elem-set meets (+ w +work_row_other) -1.0)
					(elem-set meets (+ w +work_row_solid) (float s))
					(elem-set meets (+ w +work_row_grip) (elem-get design (+ shape +shape_row_grip)))
					(elem-set near (+ base +near_row_word) (* +place_size (+ (* k key_shape) s)))
					(setq i (boxes-meet first base room (vec3 0.0 1.0 0.0) middle))))))
	(for (n 0 +jointed_pairs_most)
		(when (>= n pairs) (break))
		(defq a (int (elem-get design (+ pair_first (* n +pair_row_size)))) b (int (elem-get design (+ pair_first (* n +pair_row_size) +pair_row_b))) pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size))
			far (+ (elem-get design (+ parts_at (* a +part_row_size) +part_row_reach)) (elem-get design (+ parts_at (* b +part_row_size) +part_row_reach)) meet_near))
		(when (< (length (- (part-at pa) (at3 pb) (at3 (+ pb +state_row_on)))) far)
			(defq from_a (int (elem-get design (+ parts_at (* a +part_row_size) +part_row_shape_first))) from_b (int (elem-get design (+ parts_at (* b +part_row_size) +part_row_shape_first)))
				many_a (int (elem-get design (+ parts_at (* a +part_row_size) +part_row_shapes))) many_b (int (elem-get design (+ parts_at (* b +part_row_size) +part_row_shapes))))
			(for (ka 0 +jointed_shapes_most)
				(when (>= ka many_a) (break))
				(defq sa (+ shape_first (* (+ from_a ka) +shape_row_size)))
				(setq i (shape-set first room 0 sa))
				(for (kb 0 +jointed_shapes_most)
					(when (>= kb many_b) (break))
					(defq sb (+ shape_first (* (+ from_b kb) +shape_row_size)))
					(setq i (shape-set first room 1 sb))
					(when (< (length (- (meet3 w) (meet3 (+ w +work_row_two)))) (+ (elem-get design (+ sa +shape_row_reach)) (elem-get design (+ sb +shape_row_reach)) meet_near))
						(elem-set meets (+ w +work_row_part) (float a))
						(elem-set meets (+ w +work_row_other) (float b))
						(elem-set meets (+ w +work_row_solid) 0.0)
						(elem-set meets (+ w +work_row_grip) (min (elem-get design (+ sa +shape_row_grip)) (elem-get design (+ sb +shape_row_grip))))
						(elem-set near (+ base +near_row_word) (* +place_size (+ (* (+ from_a ka) key_shape) key_own from_b kb)))
						(setq i (boxes-meet first base room (vec3 0.0) middle)))))))
	(elem-set near base bank)
	i)

;how easily the two of a meet are moved apart a way
(defun meet-light :float (:int pa da pb db b :vec3 arm_a arm_b way)
	(+ (part-light pa da arm_a way) (if (< b 0) 0.0 (part-light pb db arm_b way))))

;a meet for one small step: its two brought out of each other, and held where
;they took their grip, by as much as they are pressed; past that they slide,
;and what they are held to goes with them
(defun meet-hold :int (:int first parts_at m :vec3 middle)
	(defq a (int (elem-get meets m)) b (int (elem-get meets (+ m +meet_row_other))) pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size)) da (+ parts_at (* a +part_row_size)) db (+ parts_at (* b +part_row_size))
		on (meet3 (+ m +meet_row_on)) other (meet3 (+ m +meet_row_held)) way (meet3 (+ m +meet_row_way)) from (vec3 0.0) arm_a (part-out pa on) arm_b other i 0)
	(if (< b 0) (setq from (- (solid3 (* (int (elem-get meets (+ m +meet_row_solid))) +solid_row_size)) middle))
		(setq way (part-out pb way) arm_b (part-out pb other) from (part-at pb)))
	(defq out (dot (- (+ (part-at pa) arm_a) from arm_b) way) press 0.0 kept (* press_kept (elem-get meets (+ m +meet_row_press))))
	(when (< out 0.0)
		;how deep it was already, by where the two were as the step began
		(defq was (dot (- (+ (at3 pa) (quatw-turn (at4 (+ pa +state_row_was)) on)) (if (< b 0) (+ from arm_b) (+ (at3 pb) (quatw-turn (at4 (+ pb +state_row_was)) other)))) way) to (min 0.0 (+ was (* (if (< b 0) out_most apart_most) h))))
		(when (< out to)
			(setq press (/ (- to out) (meet-light pa da pb db b arm_a arm_b way)))
			(setq i (part-moved pa da arm_a (* way press)))
			(if (>= b 0) (setq i (part-moved pb db arm_b (* way (- press)))))
			(if (>= b 0) (setq arm_b (part-out pb other) from (part-at pb)))
			(setq arm_a (part-out pa on))))
	(elem-set meets (+ m +meet_row_now) press)
	(setq press (max press kept))
	(if (< press tiny) (setq press 0.0))
	(elem-set meets (+ m +meet_row_press) press)
	(defq off (- (+ (part-at pa) arm_a) from arm_b) flat (- off (* way (dot off way))) long (length flat))
	(when (> long tiny)
		(defq slip (/ flat long) grip (* press (elem-get meets (+ m +meet_row_grip))) left long)
		(when (> grip 0.0)
			(defq light (meet-light pa da pb db b arm_a arm_b slip) hold (min (/ long light) grip))
			(setq left (- long (* hold light)))
			(setq i (part-moved pa da arm_a (* slip (- hold))))
			(if (>= b 0) (setq i (part-moved pb db arm_b (* slip hold)))))
		(when (> left tiny)
			(setq slip (* slip left))
			(setq i (meet-set3 (+ m +meet_row_held) (+ other (if (< b 0) slip (part-in pb slip)))))))
	i)

;what was brought out of another is not to fly off from it, and how hard it is
;pressed, newtons, is for the part to feel
(defun meet-rest :int (:int first parts_at m)
	(defq i 0 now (elem-get meets (+ m +meet_row_now)))
	(if (<= now 0.0) (return 0))
	(defq a (int (elem-get meets m)) b (int (elem-get meets (+ m +meet_row_other))) pa (+ first (* a +state_row_size)) pb (+ first (* b +state_row_size)) da (+ parts_at (* a +part_row_size)) db (+ parts_at (* b +part_row_size))
		way (meet3 (+ m +meet_row_way)) arm_a (part-out pa (meet3 (+ m +meet_row_on))) arm_b (vec3 0.0) goes (part-goes pa arm_a))
	(when (>= b 0)
		(setq way (part-out pb way) arm_b (part-out pb (meet3 (+ m +meet_row_held)))
			goes (- goes (part-goes pb arm_b))))
	(defq away (dot goes way) felt (/ now (* h h (float steps))))
	(when (> away 0.0)
		(defq push (* way (/ (- away) (meet-light pa da pb db b arm_a arm_b way))))
		(setq i (part-pushed pa da arm_a push))
		(if (>= b 0) (setq i (part-pushed pb db arm_b (- push)))))
	(elem-set state (+ pa +state_row_press) (+ (elem-get state (+ pa +state_row_press)) felt))
	(if (>= b 0) (elem-set state (+ pb +state_row_press) (+ (elem-get state (+ pb +state_row_press)) felt)))
	i)

;how fast a part goes and turns, by how far it was moved
(defun part-rates :int (:int p)
	(defq q (at4 (+ p +state_row_turn)) was (at4 (+ p +state_row_was)) gone (turn-after q (vec4 (:x was) (- (:yzw was))))
		i (set3 (+ p +state_row_vel) (/ (at3 (+ p +state_row_on)) h)))
	(set3 (+ p +state_row_spin) (* (:yzw gone) (/ (if (< (:x gone) 0.0) -2.0 2.0) h))))

;the solids near a thing, and of those the ones near each part of it
(defun look-round :int (:int first parts_at all from count :vec3 middle)
	(defq low (vec3 1000000.0) top (vec3 -1000000.0) many 0 own (int (elem-get design (- parts_at +made_row_size))))
	(for (i 0 +jointed_parts_most)
		(when (>= i own) (break))
		;one that nothing moves, or is of another world, stands on nothing
		(when (> (elem-get design (+ parts_at (* i +part_row_size) +part_row_stands)) 0.0)
			(defq at (+ (at3 (+ first (* i +state_row_size))) (at3 (+ first (* i +state_row_size) +state_row_on)) middle) r (vec3 (+ (elem-get design (+ parts_at (* i +part_row_size) +part_row_reach)) reach_more)))
			(setq low (min low (- at r)) top (max top (+ at r)))))
	(defq centre (* 0.5 (+ low top)) half (* 0.5 (- top low)) near_low (+ centre half) near_top (- centre half))
	(for (n 0 +jointed_solids_most)
		(when (or (>= n count) (>= many +jointed_about_most)) (break))
		(when (solid-by (* (+ from n) +solid_row_size) near_low near_top)
			(elem-set near (+ all +about_row_which many) (+ from n))
			(setq many (+ many 1))))
	(elem-set near all many)
	(for (i 0 +jointed_parts_most)
		(when (>= i own) (break))
		(defq at (+ (at3 (+ first (* i +state_row_size))) (at3 (+ first (* i +state_row_size) +state_row_on)) middle) r (vec3 (+ (elem-get design (+ parts_at (* i +part_row_size) +part_row_reach)) reach_more))
			beside (+ all +about_row_size (* i +beside_row_size)) some (if (> (elem-get design (+ parts_at (* i +part_row_size) +part_row_stands)) 0.0) 0 +jointed_beside_most))
		(for (n 0 +jointed_about_most)
			(when (or (>= n many) (>= some +jointed_beside_most)) (break))
			(defq s (elem-get near (+ all +about_row_which n)))
			(when (solid-near (* s +solid_row_size) at r)
				(elem-set near (+ beside +beside_row_which some) s)
				(setq some (+ some 1))))
		(elem-set near beside (if (> (elem-get design (+ parts_at (* i +part_row_size) +part_row_stands)) 0.0) some 0)))
	many)

;is a part one that is there: one that stands on nothing and has no shape is not
(defun part-there :bool (:int parts_at k)
	(defq d (+ parts_at (* k +part_row_size)))
	(> (+ (elem-get design (+ d +part_row_stands)) (elem-get design (+ d +part_row_shapes))) 0.0))

(defun main :void (:int thing)
	(defq first (* thing parts +state_row_size) m (* thing +middle_row_size) base (* thing (+ +near_row_about +about_row_size (* parts +beside_row_size))) room (* thing +meets_row_size) aim_first (* thing joints +aim_row_size)
		made (elem-get grounds (+ (* thing +ground_row_size) +ground_row_design)) parts_at (+ made +made_row_size) own (int (elem-get design made)) hold (int (elem-get design (+ made +made_row_joints)))
		joint_first (+ parts_at (* (int (elem-get design made)) +part_row_size)) middle (vec3 (elem-get middles m) (elem-get middles (+ m 1)) (elem-get middles (+ m 2))) body (at3 first) i 0)
	;its middle brought near it again, a square at a time, exact
	(when (> (max (abs (:x body)) (abs (:z body))) square_far)
		(defq to (* square (floor (+ (/ body square) (vec3 0.5)))))
		(setq (:y to) 0.0)
		(for (k 0 +jointed_parts_most)
			(when (>= k own) (break))
			(setq i (set3 (+ first (* k +state_row_size)) (- (at3 (+ first (* k +state_row_size))) to))))
		(setq middle (+ middle to))
		(elem-set middles m (:x middle))
		(elem-set middles (+ m 1) (:y middle))
		(elem-set middles (+ m 2) (:z middle)))
	(setq i (look-round first parts_at (+ base +near_row_about) (elem-get grounds (* thing +ground_row_size)) (elem-get grounds (+ (* thing +ground_row_size) +ground_row_many)) middle))
	(for (k 0 +jointed_parts_most)
		(when (>= k own) (break))
		(elem-set state (+ first (* k +state_row_size) +state_row_press) 0.0))
	(for (s 0 +jointed_steps_most)
		(when (>= s steps) (break))
		(if (= (logand s look_mask) 0) (setq i (look-close first parts_at base room middle)))
		(defq bank (elem-get near base) many (elem-get near (+ base +near_row_many bank)) from (+ room (* bank +meets_bank)))
		(for (k 0 +jointed_parts_most)
			(when (>= k own) (break))
			(defq p (+ first (* k +state_row_size)) stands (elem-get design (+ parts_at (* k +part_row_size) +part_row_stands)))
			;nor is one there at all that has no shape and stands on nothing
			(when (part-there parts_at k)
				(setq i (set3 p (part-at p)))
				(setq i (set4 (+ p +state_row_was) (at4 (+ p +state_row_turn))))
				;one that stands on nothing falls for nothing, and goes on as it was going
				(defq vel (at3 (+ p +state_row_vel)))
				(if (> stands 0.0) (setq vel (+ vel (* pull h))))
				(setq i (set3 (+ p +state_row_on) (* vel h)))
				(setq i (part-spun p (* (at3 (+ p +state_row_spin)) h)))))
		(for (k 0 +jointed_joints_most)
			(when (>= k hold) (break))
			(setq i (joint-hold first parts_at (+ joint_first (* k +joint_row_size)) (+ aim_first (* k +aim_row_size)))))
		(for (k 0 +jointed_meets_most)
			(when (>= k many) (break))
			(setq i (meet-hold first parts_at (+ from (* k +meet_row_size)) middle)))
		(for (k 0 +jointed_parts_most)
			(when (>= k own) (break))
			(if (part-there parts_at k) (setq i (part-rates (+ first (* k +state_row_size))))))
		(for (k 0 +jointed_meets_most)
			(when (>= k many) (break))
			(setq i (meet-rest first parts_at (+ from (* k +meet_row_size)))))
		(for (k 0 +jointed_joints_most)
			(when (>= k hold) (break))
			(setq i (joint-slow first parts_at (+ joint_first (* k +joint_row_size)) (+ aim_first (* k +aim_row_size)) (+ room +meets_row_motor k))))))
