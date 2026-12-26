;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Things made of parts held together by joints, a step of them, a
; kernel: each index is one thing, a robot, all of a run made alike, and
; each on its own among the same solids. ./jointed.inc says what is done
; and has the layouts of the buffers.
;
; A float is good to one part in some eight million, and a small step is a
; thousandth of a second, so a place is kept as where the part was as the
; small step began and how far it has gone since, that small and so exact,
; and all of a thing's places are from a middle of its own near it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;each part of each thing: where it was, how far on, its turn, its velocity,
;its spin, and the turn it had
(defbuffer state :float :write)
;where the middle of each thing is, in the world
(defbuffer middles :float :write)
;what each thing meets, whole numbers: which of its two banks of meets is the
;one that is, how many each has, a word to work in, and the key of each; then
;the solids near the thing, and near each part, a count and which. It starts
;as 0, and is kept from step to step
(defbuffer near :int :write)
;the meets themselves, the two banks, and room to work in
(defbuffer meets :float :write)
;how the things are made: its parts, its joints, the shapes of its parts, and
;the pairs of parts that may meet
(defbuffer design :float :read)
;what each joint's motor is told: an angle, or the two a ball joint leans by,
;how hard it may turn, 0 limp, how stiff it is and how slowed
(defbuffer aims :float :read)
;what there is to stand on, and which of them each thing is among, the
;first of them and how many: a course of its own, or all of them
(defbuffer solids :float :read)
(defbuffer grounds :int :read)

;how many parts and joints a thing has, and how many small steps to do
(definput :int parts 9)
(definput :int joints 8)
(definput :int shapes 9)
(definput :int pairs 0)
(definput :int steps 16)
;how long a small step is, seconds, and the pull on all
(definput :float h 0.001)
(definput :vec3 pull)

(defconst state_size 21 part_size 7 joint_size 23 solid_size 16 aim_size 5 shape_size 13
	;a meet: its part, the other, -1 for a solid, and which solid; the way out of
	;the other; the place on each, in their own spaces; the grip, how hard it
	;has been pressed, and how hard it is in this small step
	meet_size 15 meet_way 3 meet_on 6 meet_other 9 meet_grip 12 meet_press 13 meet_now 14 bank_size 960 meets_size 1952 work_at 1920
	keys_at 4 round_at 132
	;how near two are looked at as if they met; the small steps they are not
	;looked for again in, bits of the count; how much lower than the top of a
	;solid a sole may be and be on it, not against its side; how much worse a
	;face must be for an edge to be taken; how far a place may be from where it
	;was and be the one place; and how much of a press is kept, a small step
	meet_near 0.01 look_mask 3 step_up 0.003 edge_worse 0.002 same_place 0.01 press_kept 0.7
	;the most of each there may be
	parts_most 32 joints_most 32 shapes_most 64 pairs_most 512 meets_most 64 solids_most 8192 steps_most 256
	;the most solids near a thing, and near a part
	about_most 64 beside_most 8 about_size 65 beside_size 9
	reach_more 0.1 square 8.0 square_far 6.0 tiny "0.000000001")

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

(defun solid3 :vec3 (:int i)
	(vec3 (elem-get solids i) (elem-get solids (+ i 1)) (elem-get solids (+ i 2))))

;turns are quaternions, w x y z in the four
(defun turned :vec3 (:vec4 q :vec3 v)
	(defq u (:yzw q))
	(+ v (* 2.0 (cross u (+ (cross u v) (* v (:x q)))))))

(defun turned-back :vec3 (:vec4 q :vec3 v)
	(defq u (- (:yzw q)))
	(+ v (* 2.0 (cross u (+ (cross u v) (* v (:x q)))))))

(defun turn-after :vec4 (:vec4 a b)
	(defq u (:yzw a) v (:yzw b))
	(vec4 (- (* (:x a) (:x b)) (dot u v)) (+ (* v (:x a)) (* u (:x b)) (cross u v))))

;a part is known by where it is in state, p, and in design, d

;where a part is now
(defun part-at :vec3 (:int p)
	(+ (at3 p) (at3 (+ p 3))))

;a way or an arm of a part's own as it is in the world, and one of the
;world's as it is to the part
(defun part-out :vec3 (:int p :vec3 v)
	(turned (at4 (+ p 6)) v))

(defun part-in :vec3 (:int p :vec3 v)
	(turned-back (at4 (+ p 6)) v))

;how much a part is turned by a twist, its inertia turned as it is
(defun part-ease :vec3 (:int p d :vec3 v)
	(defq q (at4 (+ p 6)))
	(turned q (* (turned-back q v) (made3 (+ d 1)))))

;a part turned by v, the axis as long as the angle, small
(defun part-spun :int (:int p :vec3 v)
	(defq q (at4 (+ p 6)))
	(set4 (+ p 6) (normalize (+ q (* 0.5 (turn-after (vec4 0.0 v) q))))))

;a part pushed at arm from its middle
(defun part-moved :int (:int p d :vec3 arm push)
	(defq i (set3 (+ p 3) (+ (at3 (+ p 3)) (* push (elem-get design d)))))
	(part-spun p (part-ease p d (cross arm push))))

;how easily a part is moved a way at arm from its middle
(defun part-light :float (:int p d :vec3 arm way)
	(defq twist (cross arm way))
	(+ (elem-get design d) (dot twist (part-ease p d twist))))

;the two places of a joint brought to one
(defun joint-close :int (:int pa da pb db :vec3 on_a on_b)
	(defq arm_a (part-out pa on_a) arm_b (part-out pb on_b)
		off (+ (- (at3 pb) (at3 pa)) (- (at3 (+ pb 3)) (at3 (+ pa 3))) (- arm_b arm_a)) long (length off) i 0)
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
	(defq qa (at4 (+ pa 6)) axis (turned qa (made3 (+ j 8))) ra (turned qa (made3 (+ j 14))) rb (part-out pb (made3 (+ j 17))))
	(atan2 (dot (cross ra rb) axis) (dot ra rb)))

;how far the second part of a ball joint leans from a way of the first's own,
;and about which way, none if it is that way
(defun ball-lean :vec4 (:int pa pb j :vec3 way)
	(defq way_a (part-out pa way) way_b (part-out pb (made3 (+ j 11))) off (cross way_a way_b) long (length off))
	(vec4 (/ off (max long tiny)) (if (> long tiny) (atan2 long (dot way_a way_b)) 0.0)))

;the way a ball joint's motor is to have its second part, the first's own: the
;straight way, leant about the way across it and about the way ahead
(defun ball-way :vec3 (:int j :float across ahead)
	(defq axis (made3 (+ j 8)) ref (made3 (+ j 14)) about (+ (* ref across) (* (cross ref axis) ahead)) long (length about))
	(+ (* axis (cos long)) (* (cross about axis) (if (> long 0.0001) (/ (sin long) long) 1.0))))

;a ball joint for one small step: its motor, how far it goes, and its place
(defun ball-hold :int (:int pa da pb db j aim)
	(defq most (elem-get aims (+ aim 2)) high (elem-get design (+ j 21)) lean (vec4 0.0) i 0)
	(when (> most 0.0)
		(setq lean (ball-lean pa pb j (ball-way j (elem-get aims aim) (elem-get aims (+ aim 1)))))
		(if (> (:w lean) 0.0) (setq i (joint-turn pa da pb db (:xyz lean) (:w lean) (/ 1.0 (* (elem-get aims (+ aim 3)) h h)) (* most h h)))))
	(setq lean (ball-lean pa pb j (made3 (+ j 8))))
	(if (> (:w lean) high) (setq i (joint-turn pa da pb db (:xyz lean) (- (:w lean) high) 0.0 1000000.0)))
	(joint-close pa da pb db (made3 (+ j 2)) (made3 (+ j 5))))

;a hinge for one small step: its motor, its ends, its axis and its place
(defun joint-hold :int (:int first j aim)
	(defq a (int (elem-get design j)) b (int (elem-get design (+ j 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size))
		da (* a part_size) db (* b part_size))
	(if (> (elem-get design (+ j 22)) 0.0) (return (ball-hold pa da pb db j aim)))
	(defq angle (joint-angle pa pb j) way (part-out pa (made3 (+ j 8)))
		most (elem-get aims (+ aim 2)) low (elem-get design (+ j 20)) high (elem-get design (+ j 21)) i 0)
	(if (> most 0.0)
		(setq i (joint-turn pa da pb db way (- angle (elem-get aims aim)) (/ 1.0 (* (elem-get aims (+ aim 3)) h h)) (* most h h))))
	(cond
		((< angle low) (setq i (joint-turn pa da pb db way (- angle low) 0.0 1000000.0)))
		((> angle high) (setq i (joint-turn pa da pb db way (- angle high) 0.0 1000000.0))))
	(defq off (cross (part-out pa (made3 (+ j 8))) (part-out pb (made3 (+ j 11)))) long (length off))
	(if (> long tiny) (setq i (joint-turn pa da pb db (/ off long) long 0.0 1000000.0)))
	(joint-close pa da pb db (made3 (+ j 2)) (made3 (+ j 5))))

;how fast a part goes changed by a push at arm from its middle
(defun part-pushed :int (:int p d :vec3 arm push)
	(defq i (set3 (+ p 10) (+ (at3 (+ p 10)) (* push (elem-get design d)))))
	(set3 (+ p 13) (+ (at3 (+ p 13)) (part-ease p d (cross arm push)))))

;how fast a place of a part goes, at arm from its middle
(defun part-goes :vec3 (:int p :vec3 arm)
	(+ (at3 (+ p 10)) (cross (at3 (+ p 13)) arm)))

;the turning of a joint slowed, never turned round
(defun joint-slow :int (:int first j aim)
	(defq damp (elem-get aims (+ aim 4)) i 0)
	(when (> damp 0.0)
		(defq a (int (elem-get design j)) b (int (elem-get design (+ j 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size))
			way (part-out pa (made3 (+ j 8))))
		;a ball's is whichever way it is turning
		(when (> (elem-get design (+ j 22)) 0.0)
			(setq way (- (at3 (+ pb 13)) (at3 (+ pa 13))))
			(if (< (length way) tiny) (return i))
			(setq way (normalize way)))
		(defq ease_a (part-ease pa (* a part_size) way) ease_b (part-ease pb (* b part_size) way)
			light (+ (dot way ease_a) (dot way ease_b)) spin_a (at3 (+ pa 13)) spin_b (at3 (+ pb 13))
			push (/ (* (dot (- spin_b spin_a) way) (min 1.0 (* damp h light))) light))
		(setq i (set3 (+ pa 13) (+ spin_a (* ease_a push))))
		(setq i (set3 (+ pb 13) (- spin_b (* ease_b push)))))
	i)

;is a solid within reach of a place, each way
(defun solid-near :bool (:int s :vec3 at reach)
	(defq low (- (solid3 (+ s 10)) (+ at reach)) top (- (- at reach) (solid3 (+ s 13))))
	(<= (max (max (:x low) (max (:y low) (:z low))) (max (:x top) (max (:y top) (:z top)))) 0.0))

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

(defun box-set :int (:int r :vec3 at :vec4 q :vec3 half)
	(defq i (meet-set3 r at))
	(elem-set meets (+ r 3) (:x q))
	(setq i (meet-set3 (+ r 4) (:yzw q)))
	(meet-set3 (+ r 7) half))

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
	(defq qa (meet4 (+ one 3)) ha (meet3 (+ one 7)) hb (meet3 (+ two 7)) qb (meet4 (+ two 3))
		q (turn-after (vec4 (:x qa) (- (:yzw qa))) qb) d (turned-back qa (- (meet3 two) (meet3 one)))
		b0 (turned q (unit 0)) b1 (turned q (unit 1)) b2 (turned q (unit 2)) db (vec3 (dot d b0) (dot d b1) (dot d b2))
		out_a (- (abs d) ha (+ (* (:x hb) (abs b0)) (* (:y hb) (abs b1)) (* (:z hb) (abs b2))))
		out_b (- (abs db) hb (vec3 (dot ha (abs b0)) (dot ha (abs b1)) (dot ha (abs b2)))) best -1000000.0 way -1)
	(if (> (max (max (:x out_a) (max (:y out_a) (:z out_a))) (max (:x out_b) (max (:y out_b) (:z out_b)))) meet_near) (return -1))
	(defq rise (* (turned-back qb up) (- (sides db))))
	(for (i 0 3)
		(if (and (> (along rise i) 0.7) (> (along out_b i) (- step_up))) (return (+ i 3)))
		(when (> (along out_b i) best) (setq best (along out_b i) way (+ i 3))))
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
				(when (> out best) (setq best out way (+ 6 (* i 3) j))))))
	way)

;a meet put in the bank to be, a place on each of the two and the way from the
;second to the first. One that was in the bank that is, by its key, is still
;held to where it took its grip
(defun meet-add :int (:int first base room id :vec3 at_a at_b way middle)
	(defq bank (- 1 (elem-get near base)) many (elem-get near (+ base 1 bank)))
	(if (>= many meets_most) (return 0))
	(defq w (+ room work_at) a (int (elem-get meets (+ w 20))) b (int (elem-get meets (+ w 21))) s (int (elem-get meets (+ w 22)))
		pa (+ first (* a state_size)) pb (+ first (* b state_size)) key (+ (elem-get near (+ base 3)) id)
		on (part-in pa (- at_a (at3 pa) (at3 (+ pa 3)))) other (vec3 0.0) out way press 0.0
		old (+ room (* (- 1 bank) bank_size)) m (+ room (* bank bank_size) (* many meet_size)) i 0)
	(if (< b 0) (setq other (- at_b (- (solid3 (* s solid_size)) middle)))
		(setq other (part-in pb (- at_b (at3 pb) (at3 (+ pb 3)))) out (part-in pb way)))
	(for (k 0 meets_most)
		(when (>= k (elem-get near (+ base 2 (- bank)))) (break))
		(when (= (elem-get near (+ base keys_at (* (- 1 bank) meets_most) k)) key)
			(defq o (+ old (* k meet_size)) was (meet3 (+ o meet_on)) held (meet3 (+ o meet_other)))
			(when (< (length (- on was)) same_place)
				(setq on was other (+ held (* out (dot (- other held) out))) press (elem-get meets (+ o meet_press))))
			(break)))
	(elem-set meets m (float a))
	(elem-set meets (+ m 1) (float b))
	(elem-set meets (+ m 2) (float s))
	(setq i (meet-set3 (+ m meet_way) out))
	(setq i (meet-set3 (+ m meet_on) on))
	(setq i (meet-set3 (+ m meet_other) other))
	(elem-set meets (+ m meet_grip) (elem-get meets (+ w 23)))
	(elem-set meets (+ m meet_press) press)
	(elem-set meets (+ m meet_now) 0.0)
	(elem-set near (+ base keys_at (* bank meets_most) many) key)
	(elem-set near (+ base 1 bank) (+ many 1))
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
	(defq q (meet4 (+ ref 3)) half (meet3 (+ ref 7)) at (meet3 ref) qi (meet4 (+ inc 3)) hi (meet3 (+ inc 7))
		d (turned-back q (- (meet3 inc) at)) sign (side (along d k)) way (turned q (* sign (unit k)))
		u (if (= k 2) 0 (+ k 1)) v (if (= u 2) 0 (+ u 1)) far_u (along half u) far_v (along half v) far (along half k)
		looks (turned-back qi way) size (abs looks)
		m (if (and (>= (:x size) (:y size)) (>= (:x size) (:z size))) 0 (if (>= (:y size) (:z size)) 1 2))
		m1 (if (= m 2) 0 (+ m 1)) m2 (if (= m1 2) 0 (+ m1 1))
		;the middle of that face and half its sides, in the space of ref
		mid (+ d (turned-back q (turned qi (* (unit m) (- (* (side (along looks m)) (along hi m)))))))
		eu (turned-back q (turned qi (* (unit m1) (along hi m1)))) ev (turned-back q (turned qi (* (unit m2) (along hi m2)))) i 0)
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
				(setq i (face-add first base room (if (= s 1) (+ e 8) (if (> t0 0.0) (+ e 4) e)) second (+ at (turned q p)) way (- (* sign (along p k)) far) middle)))))
	(defq face (cross eu ev) lean (along face k))
	(when (> (abs lean) tiny)
		(for (c 0 4)
			(defq flat (+ (* (unit u) (if (= (logand c 1) 0) far_u (- far_u))) (* (unit v) (if (< c 2) far_v (- far_v))) (* (unit k) (* sign far)))
				;along k from the corner to that face
				up (/ (dot (- mid flat) face) lean) p (+ flat (* (unit k) up)) off (- p mid))
			(if (and (< (abs (dot off eu)) (dot eu eu)) (< (abs (dot off ev)) (dot ev ev)))
				(setq i (face-add first base room (+ c 12) second (+ at (turned q p)) way (* sign up) middle)))))
	i)

;two boxes that meet edge to edge, axis i of the first and j of the second:
;the one place, where the two edges are nearest
(defun edges-meet :int (:int first base room one two i j :vec3 middle)
	(defq qa (meet4 (+ one 3)) qb (meet4 (+ two 3)) ha (meet3 (+ one 7)) hb (meet3 (+ two 7)) at_a (meet3 one) at_b (meet3 two)
		ea (turned qa (unit i)) eb (turned qb (unit j)) way (normalize (cross ea eb)))
	(if (< (dot way (- at_a at_b)) 0.0) (setq way (- way)))
	(defq pa (+ at_a (turned qa (* ha (sides (turned-back qa (- way))) (- (vec3 1.0) (unit i)))))
		pb (+ at_b (turned qb (* hb (sides (turned-back qb way)) (- (vec3 1.0) (unit j)))))
		d (- pb pa) c (dot ea eb) s (- 1.0 (* c c)) ta (/ (- (dot d ea) (* c (dot d eb))) s) tb (/ (- (* c (dot d ea)) (dot d eb)) s)
		on_a (+ pa (* ea (clamp ta (- (along ha i)) (along ha i)))) on_b (+ pb (* eb (clamp tb (- (along hb j)) (along hb j)))))
	(meet-add first base room (+ 16 (* i 3) j) on_a on_b way middle))

;the two boxes in the room to work in looked at, and what meets put in
(defun boxes-meet :int (:int first base room :vec3 up middle)
	(defq one (+ room work_at) two (+ one 10) way (boxes-way one two up))
	(if (< way 0) (return 0))
	(if (< way 3) (return (faces-meet first base room one two way :nil middle)))
	(if (< way 6) (return (faces-meet first base room two one (- way 3) :t middle)))
	(edges-meet first base room one two (/ (- way 6) 3) (- way 6 (* 3 (/ (- way 6) 3))) middle))

;a shape of a part put in the room to work in, as the first of the two or the
;second
(defun shape-set :int (:int first room which shape)
	(defq p (+ first (* (int (elem-get design shape)) state_size)) q (at4 (+ p 6)))
	(box-set (+ room work_at (* which 10)) (+ (at3 p) (at3 (+ p 3)) (turned q (made3 (+ shape 1))))
		(turn-after q (vec4 (elem-get design (+ shape 4)) (made3 (+ shape 5)))) (made3 (+ shape 8))))

;all that a thing's shapes meet, looked for again: the solids near each part,
;and its own parts, each pair that may and is near
(defun look-close :int (:int first base room :vec3 middle)
	(defq bank (- 1 (elem-get near base)) shape_first (+ (* parts part_size) (* joints joint_size)) pair_first (+ shape_first (* shapes shape_size)) w (+ room work_at) i 0)
	(elem-set near (+ base 1 bank) 0)
	(for (k 0 shapes_most)
		(when (>= k shapes) (break))
		(defq shape (+ shape_first (* k shape_size)) a (int (elem-get design shape)) beside (+ base round_at about_size (* a beside_size)) many (elem-get near beside))
		(when (> many 0)
			(setq i (shape-set first room 0 shape))
			(defq at (+ (meet3 w) middle) r (vec3 (+ (elem-get design (+ shape 12)) meet_near)))
			(for (n 0 beside_most)
				(when (>= n many) (break))
				(defq s (elem-get near (+ beside 1 n)) solid (* s solid_size))
				(when (solid-near solid at r)
					(setq i (box-set (+ w 10) (- (solid3 solid) middle) (vec4 (elem-get solids (+ solid 6)) (solid3 (+ solid 7))) (solid3 (+ solid 3))))
					(elem-set meets (+ w 20) (float a))
					(elem-set meets (+ w 21) -1.0)
					(elem-set meets (+ w 22) (float s))
					(elem-set meets (+ w 23) (elem-get design (+ shape 11)))
					(elem-set near (+ base 3) (* 32 (+ (* k 65536) s)))
					(setq i (boxes-meet first base room (vec3 0.0 1.0 0.0) middle))))))
	(for (n 0 pairs_most)
		(when (>= n pairs) (break))
		(defq a (int (elem-get design (+ pair_first (* n 2)))) b (int (elem-get design (+ pair_first (* n 2) 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size))
			far (+ (elem-get design (+ (* a part_size) 6)) (elem-get design (+ (* b part_size) 6)) meet_near))
		(when (< (length (- (part-at pa) (at3 pb) (at3 (+ pb 3)))) far)
			(defq from_a (int (elem-get design (+ (* a part_size) 4))) from_b (int (elem-get design (+ (* b part_size) 4)))
				many_a (int (elem-get design (+ (* a part_size) 5))) many_b (int (elem-get design (+ (* b part_size) 5))))
			(for (ka 0 shapes_most)
				(when (>= ka many_a) (break))
				(defq sa (+ shape_first (* (+ from_a ka) shape_size)))
				(setq i (shape-set first room 0 sa))
				(for (kb 0 shapes_most)
					(when (>= kb many_b) (break))
					(defq sb (+ shape_first (* (+ from_b kb) shape_size)))
					(setq i (shape-set first room 1 sb))
					(when (< (length (- (meet3 w) (meet3 (+ w 10)))) (+ (elem-get design (+ sa 12)) (elem-get design (+ sb 12)) meet_near))
						(elem-set meets (+ w 20) (float a))
						(elem-set meets (+ w 21) (float b))
						(elem-set meets (+ w 22) 0.0)
						(elem-set meets (+ w 23) (min (elem-get design (+ sa 11)) (elem-get design (+ sb 11))))
						(elem-set near (+ base 3) (* 32 (+ (* (+ from_a ka) 65536) 32768 from_b kb)))
						(setq i (boxes-meet first base room (vec3 0.0) middle)))))))
	(elem-set near base bank)
	i)

;how easily the two of a meet are moved apart a way
(defun meet-light :float (:int pa da pb db b :vec3 arm_a arm_b way)
	(+ (part-light pa da arm_a way) (if (< b 0) 0.0 (part-light pb db arm_b way))))

;a meet for one small step: its two brought out of each other, and held where
;they took their grip, by as much as they are pressed; past that they slide,
;and what they are held to goes with them
(defun meet-hold :int (:int first m :vec3 middle)
	(defq a (int (elem-get meets m)) b (int (elem-get meets (+ m 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size)) da (* a part_size) db (* b part_size)
		on (meet3 (+ m meet_on)) other (meet3 (+ m meet_other)) way (meet3 (+ m meet_way)) from (vec3 0.0) arm_a (part-out pa on) arm_b other i 0)
	(if (< b 0) (setq from (- (solid3 (* (int (elem-get meets (+ m 2))) solid_size)) middle))
		(setq way (part-out pb way) arm_b (part-out pb other) from (part-at pb)))
	(defq out (dot (- (+ (part-at pa) arm_a) from arm_b) way) press 0.0 kept (* press_kept (elem-get meets (+ m meet_press))))
	(when (< out 0.0)
		(setq press (/ (- out) (meet-light pa da pb db b arm_a arm_b way)))
		(setq i (part-moved pa da arm_a (* way press)))
		(if (>= b 0) (setq i (part-moved pb db arm_b (* way (- press))))))
	(elem-set meets (+ m meet_now) press)
	(setq press (max press kept))
	(if (< press tiny) (setq press 0.0))
	(elem-set meets (+ m meet_press) press)
	(if (>= b 0) (setq arm_b (part-out pb other) from (part-at pb)))
	(setq arm_a (part-out pa on))
	(defq off (- (+ (part-at pa) arm_a) from arm_b) flat (- off (* way (dot off way))) long (length flat))
	(when (> long tiny)
		(defq slip (/ flat long) light (meet-light pa da pb db b arm_a arm_b slip) hold (min (/ long light) (* press (elem-get meets (+ m meet_grip)))) left (- long (* hold light)))
		(when (> hold 0.0)
			(setq i (part-moved pa da arm_a (* slip (- hold))))
			(if (>= b 0) (setq i (part-moved pb db arm_b (* slip hold)))))
		(when (> left tiny)
			(setq slip (* slip left))
			(setq i (meet-set3 (+ m meet_other) (+ other (if (< b 0) slip (part-in pb slip)))))))
	i)

;what was brought out of another is not to fly off from it, and how hard it is
;pressed, newtons, is for the part to feel
(defun meet-rest :int (:int first m)
	(defq i 0 now (elem-get meets (+ m meet_now)))
	(if (<= now 0.0) (return 0))
	(defq a (int (elem-get meets m)) b (int (elem-get meets (+ m 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size)) da (* a part_size) db (* b part_size)
		way (meet3 (+ m meet_way)) arm_a (part-out pa (meet3 (+ m meet_on))) arm_b (vec3 0.0) goes (part-goes pa arm_a))
	(when (>= b 0)
		(setq way (part-out pb way) arm_b (part-out pb (meet3 (+ m meet_other)))
			goes (- goes (part-goes pb arm_b))))
	(defq away (dot goes way) felt (/ now (* h h (float steps))))
	(when (> away 0.0)
		(defq push (* way (/ (- away) (meet-light pa da pb db b arm_a arm_b way))))
		(setq i (part-pushed pa da arm_a push))
		(if (>= b 0) (setq i (part-pushed pb db arm_b (- push)))))
	(elem-set state (+ pa 20) (+ (elem-get state (+ pa 20)) felt))
	(if (>= b 0) (elem-set state (+ pb 20) (+ (elem-get state (+ pb 20)) felt)))
	i)

;how fast a part goes and turns, by how far it was moved
(defun part-rates :int (:int p)
	(defq q (at4 (+ p 6)) was (at4 (+ p 16)) gone (turn-after q (vec4 (:x was) (- (:yzw was))))
		i (set3 (+ p 10) (/ (at3 (+ p 3)) h)))
	(set3 (+ p 13) (* (:yzw gone) (/ (if (< (:x gone) 0.0) -2.0 2.0) h))))

;the solids near a thing, and of those the ones near each part of it
(defun look-round :int (:int first all from count :vec3 middle)
	(defq low (vec3 1000000.0) top (vec3 -1000000.0) many 0)
	(for (i 0 parts_most)
		(when (>= i parts) (break))
		(defq at (+ (at3 (+ first (* i state_size))) (at3 (+ first (* i state_size) 3)) middle) r (vec3 (+ (elem-get design (+ (* i part_size) 6)) reach_more)))
		(setq low (min low (- at r)) top (max top (+ at r))))
	(for (n 0 solids_most)
		(when (or (>= n count) (>= many about_most)) (break))
		(when (solid-near (* (+ from n) solid_size) (* 0.5 (+ low top)) (* 0.5 (- top low)))
			(elem-set near (+ all 1 many) (+ from n))
			(setq many (+ many 1))))
	(elem-set near all many)
	(for (i 0 parts_most)
		(when (>= i parts) (break))
		(defq at (+ (at3 (+ first (* i state_size))) (at3 (+ first (* i state_size) 3)) middle) r (vec3 (+ (elem-get design (+ (* i part_size) 6)) reach_more))
			beside (+ all about_size (* i beside_size)) some 0)
		(for (n 0 about_most)
			(when (or (>= n many) (>= some beside_most)) (break))
			(defq s (elem-get near (+ all 1 n)))
			(when (solid-near (* s solid_size) at r)
				(elem-set near (+ beside 1 some) s)
				(setq some (+ some 1))))
		(elem-set near beside some))
	many)

(defun main :void (:int thing)
	(defq first (* thing parts state_size) m (* thing 3) base (* thing (+ round_at about_size (* parts beside_size))) room (* thing meets_size) aim_first (* thing joints aim_size)
		joint_first (* parts part_size) middle (vec3 (elem-get middles m) (elem-get middles (+ m 1)) (elem-get middles (+ m 2))) body (at3 first) i 0)
	;its middle brought near it again, a square at a time, exact
	(when (> (max (abs (:x body)) (abs (:z body))) square_far)
		(defq to (* square (floor (+ (/ body square) (vec3 0.5)))))
		(setq (:y to) 0.0)
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(setq i (set3 (+ first (* k state_size)) (- (at3 (+ first (* k state_size))) to))))
		(setq middle (+ middle to))
		(elem-set middles m (:x middle))
		(elem-set middles (+ m 1) (:y middle))
		(elem-set middles (+ m 2) (:z middle)))
	(setq i (look-round first (+ base round_at) (elem-get grounds (* thing 2)) (elem-get grounds (+ (* thing 2) 1)) middle))
	(for (k 0 parts_most)
		(when (>= k parts) (break))
		(elem-set state (+ first (* k state_size) 20) 0.0))
	(for (s 0 steps_most)
		(when (>= s steps) (break))
		(if (= (logand s look_mask) 0) (setq i (look-close first base room middle)))
		(defq bank (elem-get near base) many (elem-get near (+ base 1 bank)) from (+ room (* bank bank_size)))
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(defq p (+ first (* k state_size)) light (elem-get design (* k part_size)))
			(setq i (set3 p (part-at p)))
			(setq i (set4 (+ p 16) (at4 (+ p 6))))
			(defq vel (if (> light 0.0) (+ (at3 (+ p 10)) (* pull h)) (vec3 0.0)))
			(setq i (set3 (+ p 3) (* vel h)))
			(if (> light 0.0) (setq i (part-spun p (* (at3 (+ p 13)) h)))))
		(for (k 0 joints_most)
			(when (>= k joints) (break))
			(setq i (joint-hold first (+ joint_first (* k joint_size)) (+ aim_first (* k aim_size)))))
		(for (k 0 meets_most)
			(when (>= k many) (break))
			(setq i (meet-hold first (+ from (* k meet_size)) middle)))
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(setq i (part-rates (+ first (* k state_size)))))
		(for (k 0 meets_most)
			(when (>= k many) (break))
			(setq i (meet-rest first (+ from (* k meet_size)))))
		(for (k 0 joints_most)
			(when (>= k joints) (break))
			(setq i (joint-slow first (+ joint_first (* k joint_size)) (+ aim_first (* k aim_size)))))))
