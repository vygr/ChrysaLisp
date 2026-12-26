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
;room for the solids near each thing, and near each part, a count and which
(defbuffer near :int :write)
;room for the ways out of what its corners are in
(defbuffer ways :float :write)
;how the things are made: its parts, then its joints
(defbuffer design :float :read)
;what each joint's motor is told: an angle, or the two a ball joint leans by,
;how hard it may turn, 0 limp, how stiff it is and how slowed
(defbuffer aims :float :read)
;what there is to stand on
(defbuffer solids :float :read)

;how many parts and joints a thing has, how many solids there are, and how
;many small steps to do
(definput :int parts 9)
(definput :int joints 8)
(definput :int solid_count 1)
(definput :int steps 16)
;how long a small step is, seconds, how well a part grips, and the pull on all
(definput :float h 0.001)
(definput :float grip 0.9)
(definput :vec3 pull)

(defconst state_size 20 part_size 7 joint_size 23 solid_size 16 aim_size 5 way_size 32
	;the most of each there may be
	parts_most 32 joints_most 32 solids_most 8192 steps_most 256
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
	(defq arm_a (turned (at4 (+ pa 6)) on_a) arm_b (turned (at4 (+ pb 6)) on_b)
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
	(defq qa (at4 (+ pa 6)) axis (turned qa (made3 (+ j 8))) ra (turned qa (made3 (+ j 14))) rb (turned (at4 (+ pb 6)) (made3 (+ j 17))))
	(atan2 (dot (cross ra rb) axis) (dot ra rb)))

;how far the second part of a ball joint leans from a way of the first's own,
;and about which way, none if it is that way
(defun ball-lean :vec4 (:int pa pb j :vec3 way)
	(defq way_a (turned (at4 (+ pa 6)) way) way_b (turned (at4 (+ pb 6)) (made3 (+ j 11))) off (cross way_a way_b) long (length off))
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
	(defq angle (joint-angle pa pb j) way (turned (at4 (+ pa 6)) (made3 (+ j 8)))
		most (elem-get aims (+ aim 2)) low (elem-get design (+ j 20)) high (elem-get design (+ j 21)) i 0)
	(if (> most 0.0)
		(setq i (joint-turn pa da pb db way (- angle (elem-get aims aim)) (/ 1.0 (* (elem-get aims (+ aim 3)) h h)) (* most h h))))
	(cond
		((< angle low) (setq i (joint-turn pa da pb db way (- angle low) 0.0 1000000.0)))
		((> angle high) (setq i (joint-turn pa da pb db way (- angle high) 0.0 1000000.0))))
	(defq off (cross (turned (at4 (+ pa 6)) (made3 (+ j 8))) (turned (at4 (+ pb 6)) (made3 (+ j 11)))) long (length off))
	(if (> long tiny) (setq i (joint-turn pa da pb db (/ off long) long 0.0 1000000.0)))
	(joint-close pa da pb db (made3 (+ j 2)) (made3 (+ j 5))))

;the turning of a joint slowed, never turned round
(defun joint-slow :int (:int first j aim)
	(defq damp (elem-get aims (+ aim 4)) i 0)
	(when (> damp 0.0)
		(defq a (int (elem-get design j)) b (int (elem-get design (+ j 1))) pa (+ first (* a state_size)) pb (+ first (* b state_size))
			way (turned (at4 (+ pa 6)) (made3 (+ j 8))))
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

;how far in a solid a place is, and the shortest way out of it, 0 if it is
;not in it
(defun solid-out :vec4 (:int s :vec3 at)
	(defq q (vec4 (elem-get solids (+ s 6)) (solid3 (+ s 7))) off (turned-back q (- at (solid3 s))) deep (- (solid3 (+ s 3)) (abs off))
		least (min (:x deep) (min (:y deep) (:z deep))) way (vec3 0.0))
	(cond
		((<= least 0.0) (setq least 0.0))
		((<= (:y deep) (min (:x deep) (:z deep))) (setq way (vec3 0.0 (if (< (:y off) 0.0) -1.0 1.0) 0.0)))
		((<= (:x deep) (:z deep)) (setq way (vec3 (if (< (:x off) 0.0) -1.0 1.0) 0.0 0.0)))
		(:t (setq way (vec3 0.0 0.0 (if (< (:z off) 0.0) -1.0 1.0)))))
	(vec4 (turned q way) least))

;a corner of a part, by its number, a bit for each way
(defun corner :vec3 (:int d k)
	(* (made3 (+ d 4)) (vec3 (if (= (logand k 1) 0) -1.0 1.0) (if (= (logand k 4) 0) -1.0 1.0) (if (= (logand k 2) 0) -1.0 1.0))))

;the corners of a part that are in a solid brought out, and held from
;sliding by as much as they were pressed
(defun part-stand :int (:int p d beside way_at :vec3 middle)
	(defq many (elem-get near beside) low 1000000.0 i 0)
	(if (> many 0)
		;no corner is lower than this
		(setq low (- (+ (elem-get state (+ p 1)) (elem-get state (+ p 4)) (:y middle)) (length (made3 (+ d 4))))))
	(for (k 0 8)
		(elem-set ways (+ way_at (* k 4) 3) 0.0))
	(defq high -1000000.0)
	(for (n 0 beside_most)
		(when (>= n many) (break))
		(setq high (max high (elem-get solids (+ (* (elem-get near (+ beside 1 n)) solid_size) 14)))))
	(when (> high low)
		(for (k 0 8)
			(defq own (corner d k) arm (turned (at4 (+ p 6)) own) at (+ (at3 p) (at3 (+ p 3)) arm middle) hit (vec4 0.0))
			(for (n 0 beside_most)
				(when (>= n many) (break))
				(setq hit (solid-out (* (elem-get near (+ beside 1 n)) solid_size) at))
				(when (> (:w hit) 0.0) (break)))
			(when (> (:w hit) 0.0)
				(defq way (:xyz hit) press (/ (:w hit) (part-light p d arm way)))
				(setq i (part-moved p d arm (* way press)))
				;how far along it has gone since the small step began
				(defq arm_now (turned (at4 (+ p 6)) own) slid (+ (at3 (+ p 3)) (- arm_now (turned (at4 (+ p 16)) own))) flat (- slid (* way (dot slid way))) long (length flat))
				(when (> long tiny)
					(defq along (/ flat long) hold (min (/ long (part-light p d arm_now along)) (* press grip)))
					(setq i (part-moved p d arm_now (* along (- hold)))))
				(defq w (+ way_at (* k 4)))
				(elem-set ways w (:x way))
				(elem-set ways (+ w 1) (:y way))
				(elem-set ways (+ w 2) (:z way))
				(elem-set ways (+ w 3) 1.0))))
	i)

;how fast a part goes and turns, by how far it was moved
(defun part-rates :int (:int p)
	(defq q (at4 (+ p 6)) was (at4 (+ p 16)) gone (turn-after q (vec4 (:x was) (- (:yzw was))))
		i (set3 (+ p 10) (/ (at3 (+ p 3)) h)))
	(set3 (+ p 13) (* (:yzw gone) (/ (if (< (:x gone) 0.0) -2.0 2.0) h))))

;what was brought out of a solid is not to fly off from it
(defun part-rest :int (:int p d way_at)
	(defq i 0)
	(for (k 0 8)
		(defq w (+ way_at (* k 4)))
		(when (> (elem-get ways (+ w 3)) 0.0)
			(defq way (vec3 (elem-get ways w) (elem-get ways (+ w 1)) (elem-get ways (+ w 2))) arm (turned (at4 (+ p 6)) (corner d k))
				vel (at3 (+ p 10)) spin (at3 (+ p 13)) away (dot (+ vel (cross spin arm)) way))
			(when (> away 0.0)
				(defq push (* way (/ (- away) (part-light p d arm way))))
				(setq i (set3 (+ p 10) (+ vel (* push (elem-get design d)))))
				(setq i (set3 (+ p 13) (+ spin (part-ease p d (cross arm push))))))))
	i)

;is a solid within reach of a place, each way
(defun solid-near :bool (:int s :vec3 at reach)
	(defq low (- (solid3 (+ s 10)) (+ at reach)) top (- (- at reach) (solid3 (+ s 13))))
	(<= (max (max (:x low) (max (:y low) (:z low))) (max (:x top) (max (:y top) (:z top)))) 0.0))

;the solids near a thing, and of those the ones near each part of it
(defun look-round :int (:int first about :vec3 middle)
	(defq low (vec3 1000000.0) top (vec3 -1000000.0) many 0)
	(for (i 0 parts_most)
		(when (>= i parts) (break))
		(defq at (+ (at3 (+ first (* i state_size))) (at3 (+ first (* i state_size) 3)) middle) r (vec3 (+ (length (made3 (+ (* i part_size) 4))) reach_more)))
		(setq low (min low (- at r)) top (max top (+ at r))))
	(for (n 0 solids_most)
		(when (or (>= n solid_count) (>= many about_most)) (break))
		(when (solid-near (* n solid_size) (* 0.5 (+ low top)) (* 0.5 (- top low)))
			(elem-set near (+ about 1 many) n)
			(setq many (+ many 1))))
	(elem-set near about many)
	(for (i 0 parts_most)
		(when (>= i parts) (break))
		(defq at (+ (at3 (+ first (* i state_size))) (at3 (+ first (* i state_size) 3)) middle) r (vec3 (+ (length (made3 (+ (* i part_size) 4))) reach_more))
			beside (+ about about_size (* i beside_size)) some 0)
		(for (n 0 about_most)
			(when (or (>= n many) (>= some beside_most)) (break))
			(defq s (elem-get near (+ about 1 n)))
			(when (solid-near (* s solid_size) at r)
				(elem-set near (+ beside 1 some) s)
				(setq some (+ some 1))))
		(elem-set near beside some))
	many)

(defun main :void (:int thing)
	(defq first (* thing parts state_size) m (* thing 3) about (* thing (+ about_size (* parts beside_size))) way_first (* thing parts way_size) aim_first (* thing joints aim_size)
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
	(setq i (look-round first about middle))
	(for (s 0 steps_most)
		(when (>= s steps) (break))
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(defq p (+ first (* k state_size)) light (elem-get design (* k part_size)))
			(setq i (set3 p (+ (at3 p) (at3 (+ p 3)))))
			(setq i (set4 (+ p 16) (at4 (+ p 6))))
			(defq vel (if (> light 0.0) (+ (at3 (+ p 10)) (* pull h)) (vec3 0.0)))
			(setq i (set3 (+ p 3) (* vel h)))
			(if (> light 0.0) (setq i (part-spun p (* (at3 (+ p 13)) h)))))
		(for (k 0 joints_most)
			(when (>= k joints) (break))
			(setq i (joint-hold first (+ joint_first (* k joint_size)) (+ aim_first (* k aim_size)))))
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(setq i (part-stand (+ first (* k state_size)) (* k part_size) (+ about about_size (* k beside_size)) (+ way_first (* k way_size)) middle)))
		(for (k 0 parts_most)
			(when (>= k parts) (break))
			(setq i (part-rates (+ first (* k state_size))))
			(setq i (part-rest (+ first (* k state_size)) (* k part_size) (+ way_first (* k way_size)))))
		(for (k 0 joints_most)
			(when (>= k joints) (break))
			(setq i (joint-slow first (+ joint_first (* k joint_size)) (+ aim_first (* k aim_size)))))))
