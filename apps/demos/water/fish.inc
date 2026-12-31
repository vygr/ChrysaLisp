;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Water's fish: their meshes, a job a child of the farm does, and their
; schools, which the app moves each frame.
;
; A fish is a body lofted along x, its nose at +1/2 and its tail at -1/2,
; round rings of it as deep and as wide as the kind is, a forked tail and a
; fin on its back. The vertex shader beats its tail, a wave down its body
; the more the nearer the tail, so x is kept as it is in the mesh.
;
; A school is fish of one kind, each with where it is and how fast it goes
; which way. Each fish keeps apart from those too near it, goes the way
; those near it go, keeps to the middle of them, and makes for the place
; the school is wandering to, a new one now and then in the open water; it
; turns from the rock, along the slope of the field, and from the stones
; near it, never in one, keeps under the surface, and darts away from the
; diver. Schools of a kind that meet are one, and stay one, unless the
; diver or a shark scares them apart, when each group of them is a school
; of its own again. A school comes into being ahead of the diver, out
; where the water hides it, and is let go of when it is further off than
; that, so there are always about as many fish of each kind round, new
; ones met as the diver swims. A shark and a ray are solid to the diver,
; each a box about its body turned as it swims; the schools are not.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")
(import "lib/math/matrix.inc")
(import "lib/math/random.inc")
(import "lib/gpu/vp.inc")
(import "lib/physics/world.inc")

;the types of the things of the world, each its own bit, so no two share
;one, and a mask the types a thing meets or a look finds, their (bit-mask):
;the stones, the weed, the sub, and each kind of fish, (fish-type)
(bits +type 0
	(bit stone weed sub silver striped shark ray))

;the kinds of fish, the numbers fish_vertex.shader and fish_lit.shader
;tell them by: silver schooling fish, striped reef fish, and now and then
;a shark or a ray, each alone
(enums +fish_kind 0
	(group schooling
		(enum silver striped))
	(group lone
		(enum shark ray)))
;of each kind in turn, +kinds, its schools at most, how many fish in each at
;least and more, how long a fish is, how fast it swims at least and most,
;and how deep and wide it is of its length
(enums +kind 0
	(enum schools fish more long slow fast deep wide))

;a school: the place it wanders to and when it set out for it, its fish,
;the stones near it, each (centre reach), and when they were looked for,
;and when it was last scared
(enums +school 0
	(enum kind goal goal_at fish near_stones stones_at scared_at))
;a fish: the way it swims and how fast, where its tail's beat begins, its
;body, a thing of the world, what its sense keeps, the fish it sees, and
;its body's turn, a shark's or a ray's, :nil for the rest
(enums +fish 0
	(enum at way speed phase body kept turn))

;module
(env-push)

(defq +kinds ''(
		(3 15 10 0.5 1.6 3.4 0.24 0.12)
		(2 4 4 0.9 1.2 2.6 0.34 0.13)
		(1 1 0 3.0 0.8 1.5 0.19 0.17)
		(1 1 0 2.2 0.6 1.1 0.06 1.0))
	;the shark and the ray, how seldom one comes, one frame in so many, how
	;near the shark the others flee, how far over the floor a ray keeps and
	;how hard it makes for it
	+shark_seldom 1200 +shark_near (n2d 9) +ray_over +double_2 +ray_dive (n2d 0.6)
	;a ray's mesh: steps along and across it, how broad it is at most, how
	;far back its broadest, how high its back, its tail, a thin blade, and
	;how far its wings flap, of its length
	+ray_along 8 +ray_across 8 +ray_span (n2d 0.62) +ray_chord (n2d 0.8) +ray_e (n2d 0.01) +ray_broadest (n2d 0.8) +ray_back (n2d 0.06)
	+ray_tail ''((-0.3 0 -0.01) (-0.95 0 0) (-0.3 0 0.01)) +ray_flap (n2d 0.14)
	;the mesh: rings along the body, sides round each, how long the body is
	;to the root of the tail, where it is deepest, how much it narrows to
	;the tail, how much its normals lean to the nose
	+rings 10 +sides 8 +body_long (n2d 0.86) +deepest (n2d 2.89) +taper (n2d 0.55) +nose_lean (n2d 0.4)
	;the fins, triangles of corners x, y of how deep, z of how wide: the
	;tail, forked, and a shark's; the fin on the back, and a shark's, its
	;foot just inside the back as the body narrows; a shark's fins out each
	;side. Each triangle counter clockwise seen from the side its normal
	;faces, (fish-fins)
	+tail ''((-0.36 0 0) (-0.5 0.75 0) (-0.44 0 0) (-0.36 0 0) (-0.44 0 0) (-0.5 -0.75 0))
	+shark_tail ''((-0.36 0 0) (-0.5 1.3 0) (-0.44 0 0) (-0.36 0 0) (-0.44 0 0) (-0.5 -0.6 0))
	+fin ''((0.15 0.36 0) (-0.1 0.75 0) (-0.2 0.14 0))
	+shark_fin ''((0.15 0.36 0) (-0.1 1.25 0) (-0.2 0.14 0))
	+pectorals ''((0.2 -0.25 0) (0.06 -0.25 0) (-0.06 -0.5 1.1) (0.2 -0.25 0) (-0.06 -0.5 -1.1) (0.06 -0.25 0))
	;the range of a random number, how far up or down a school comes, how
	;clear the water must be there, and where it wanders to, how much it
	;keeps level
	;an eye: rows and round of its ball, how far back on the body, how far
	;up, of the head there, how far in it, of how big, how big of how deep
	;the fish is, a shark's; a ray's, how far back and out on it, how big,
	;and how far its middle is over its back, of how big, and how far over
	;its back the dome's foot is
	+eye_rows 4 +eye_round 6 +eye_x (n2d 0.36) +eye_up (n2d 0.25) +eye_in (n2d 0.33) +eye_size (n2d 0.12)
	+shark_eye (n2d 0.087) +ray_eye_s (n2d 0.28) +ray_eye_t (n2d 0.14) +ray_eye (n2d 0.022) +ray_eye_up (n2d 0.33)
	+ray_eye_clear (n2d 0.003)
	;how fast a tail beats, of how fast it swims a length, and how far it
	;swings, of its length, a shark's
	+beat (n2d 4.5) +swing (n2d 0.1) +shark_swing (n2d 0.07)
	+fish_ahead (doubles +double_1 +double_0 +double_0) +spot_spread (n2d 12) +spot_clear (n2d 6) +goal_clear (n2d 5) +level_by (n2d 0.7)
	;how far a fish looks for others, of its length, how near is too near,
	;and how much each pull counts: apart, the same way, to the middle, to
	;where the school goes, from the rock, from the diver
	+sees (n2d 6) +too_near (n2d 1.6) +apart +double_2 +same (n2d 0.6) +middle (n2d 0.4) +goal (n2d 0.5)
	+from_rock (n2d 4) +from_diver (n2d 6)
	;the ball a fish's body is, of its length, which a sense of its kind's
	;finds, (fish-type), its own bit, never a stone's
	+body_part (n2d 0.15)
	;the box a shark's or a ray's body is, solid to the diver, of its length,
	;(fish-box): a shark's half as deep and as wide as it is, nose to tail
	;tip, half its length; a ray's middle along and up it, and half its
	;length and depth, its body and wings without its tail's thin blade,
	;as wide as its span
	+shark_deep (n2d 0.1) +shark_wide (n2d 0.09) +ray_mid (n2d 0.1) +ray_mid_up (n2d 0.03)
	+ray_half (n2d 0.4) +ray_deep (n2d 0.06)
	;how near the rock it turns, how near the surface and the diver, how
	;fast it turns, a second, how far a school wanders to next and how long
	;it takes, and where it comes and goes, of how far the frame sees
	+rock_near (n2d 3.5) +surface_near (n2d 4) +diver_near (n2d 5) +turn_rate (n2d 2.5)
	;how far off a stone it turns, of its length, how hard, how far out of
	;one its body is kept, of its length, how fast it is shoved out of one,
	;a share a second, how far round its middle a
	;school's fish are looked for stones, of their length, and how often,
	;microseconds
	+stone_sees +double_2 +from_stone (n2d 4) +stone_body +double_1/2 +stone_rate (n2d 8) +school_spread (n2d 6) +stones_look 400000
	;how much further off they flee the diver's scooter at its loudest
	+noise_shy (n2d 1.5)
	;a shark's curiosity: how far off it notices the diver, how much further
	;at the scooter's loudest, how near it comes, how hard it is drawn and
	;how hard it circles there
	+shark_curious (n2d 35) +noise_curious +double_2 +shark_keep (n2d 9) +curious_pull (n2d 3)
	+curious_round (n2d 1.5)
	;how long a school scared stays apart, microseconds, neither joining
	;another nor kept whole, and how many fish a group of it is at least to
	;be a school of its own, or a third of the least of its kind's schools
	+scared_long (* 3 +second) +split_least 3
	+wander_most (n2d 25) +wander_long (* 6 +second) +comes (n2d 0.85) +goes (n2d 0.95)
	;how far ahead of the diver schools wander to, and where the first come,
	;of how far the frame sees, at least and more
	+ahead_goal (n2d 30) +first_least (n2d 0.2) +first_more (n2d 0.4)
	;how steep a fish swims at most, of its way
	+steep_most (n2d 0.45))

(defun fish-axes (way)
	; (fish-axes way) -> (up side)
	;a fish's up and its side, swimming a way of length 1: level across,
	;its up the world's side of it, so way, up and side are its x, y and z
	(defq side (vec-unit (doubles (neg (third way)) +double_0 (first way)) +fish_ahead)
		up (vec-unit (vec-cross-3d side way) +fish_ahead))
	(if (< (second up) +double_0) (list (nums-scale up +double_-1) (nums-scale side +double_-1)) (list up side)))

(defun fish-turn (turn way)
	; (fish-turn turn way) -> turn
	;a quaternion, turn, set in place to the turn of a fish swimming a way,
	;as (fish-matrix) turns it, for its body in the world to follow
	(bind '(up side) (fish-axes way))
	(each! (# (elem-set turn (!) %0)) (list (quat-axes-turn way up side)))
	turn)

(defun fish-corner (p n &optional paint)
	; (fish-corner p n [paint]) -> doubles
	;a corner, where it is, its normal, and 1 if of an eye
	(cat p (const (doubles +double_1)) n (doubles (ifn paint +double_0))))

(defun fish-eye (out c r &optional least_y)
	; (fish-eye out c r [least_y]) -> out
	;an eye, a ball at c of radius r, its corners marked as of an eye; with
	;a least_y, none of it lower than that, a dome on a ray's thin back
	(defq rows (map! (lambda ()
			(defq th (* +double_pi (/ (n2d (!)) (n2d +eye_rows))) y (cos th) w (sin th))
			(map! (lambda ()
					(defq ph (* +double_2pi (/ (n2d (!)) (n2d +eye_round))) d (doubles (* w (cos ph)) y (* w (sin ph)))
						p (nums-add c (nums-scale d r)))
					(and least_y (< (second p) least_y) (elem-set p 1 least_y))
					(fish-corner p d +double_1))
				'() 0 +eye_round))
		'() 0 (inc +eye_rows)))
	(each (lambda (r0 r1)
			(each! (lambda ()
					(defq i (!) j (% (inc i) +eye_round))
					(push out (elem-get r0 i) (elem-get r0 j) (elem-get r1 j)
						(elem-get r0 i) (elem-get r1 j) (elem-get r1 i)))
				'() 0 +eye_round))
		(slice rows 0 -2) (slice rows 1 -1))
	out)

(defun fish-fins (out tris deep wide n &optional both)
	; (fish-fins out tris deep wide n [both]) -> out
	;the triangles of fins, each corner x, y of how deep and z of how wide,
	;their normal n, each counter clockwise seen from the side n faces;
	;both, a fin of a closed body, seen from either side: each again,
	;the other way round, its normal turned
	(defq back (nums-scale n +double_-1))
	(each (lambda (tri)
			(bind '(a b c) (map (lambda ((x y z)) (doubles (n2d x) (* (n2d y) deep) (* (n2d z) wide))) tri))
			(push out (fish-corner a n) (fish-corner b n) (fish-corner c n))
			(if both (push out (fish-corner a back) (fish-corner c back) (fish-corner b back))))
		(partition tris 3))
	out)

(defun ray-at (s t)
	; (ray-at s t) -> doubles
	;a place on a ray, s nose to rear, t one wing tip to the other, a
	;diamond, broadest well back, its back raised along the middle
	(defq along (- +double_1/2 (* s +ray_chord)) broad (* +ray_span (sin (* +double_pi (pow s +ray_broadest)))))
	(doubles along (* +ray_back (- +double_1 (* t t)) (- +double_1 s)) (* t broad)))

(defun ray-corner (s t e)
	; (ray-corner s t e) -> doubles
	;a corner of a ray's sheet, its normal of the slope there
	(defq p (ray-at s t) a (nums-sub (ray-at (+ s e) t) p) b (nums-sub (ray-at s (+ t e)) p))
	(defq n (vec-unit (vec-cross-3d a b) +fish_ahead))
	(if (< (second n) +double_0) (setq n (nums-scale n +double_-1)))
	(fish-corner p n))

(defun ray-mesh ()
	; (ray-mesh) -> str
	;a ray as the shaders want it: its body a sheet, its normals of its
	;slope, up, and its tail, each counter clockwise seen from above
	(defq out (list) e +ray_e)
	(each! (lambda ()
			(defq i (!) s0 (/ (n2d i) (n2d +ray_along)) s1 (/ (n2d (inc i)) (n2d +ray_along)))
			(each! (lambda ()
					(defq j (!) t0 (- (/ (* +double_2 (n2d j)) (n2d +ray_across)) +double_1)
						t1 (- (/ (* +double_2 (n2d (inc j))) (n2d +ray_across)) +double_1))
					(push out (ray-corner s0 t0 e) (ray-corner s1 t1 e) (ray-corner s0 t1 e)
						(ray-corner s0 t0 e) (ray-corner s1 t0 e) (ray-corner s1 t1 e)))
				'() 0 +ray_across))
		'() 0 +ray_along)
	(fish-fins out +ray_tail +double_1 +double_1 (const (doubles +double_0 +double_1 +double_0)))
	;its eyes on top of its head
	(each (lambda (t)
			(defq at (ray-at +ray_eye_s t) back (+ (second at) +ray_eye_clear))
			(elem-set at 1 (+ (second at) (* +ray_eye +ray_eye_up)))
			(fish-eye out at +ray_eye back))
		(list +ray_eye_t (neg +ray_eye_t)))
	(shader-verts-str (nums-convert (apply (const cat) out) (floats))))

(defun body-mesh (kind)
	; (body-mesh kind) -> str
	(enum-bind +kind (elem-get +kinds kind) deep wide)
	(defq deep (n2d deep) wide (n2d wide) out (list) shark (= kind +fish_kind_shark)
		rings (map! (lambda ()
				(defq t (/ (n2d (!)) (n2d +rings)) x (- +double_1/2 (* t +body_long))
					;how thick here, nose to the narrow before the tail
					k (* (sin (* +deepest (sqrt t))) (- +double_1 (* +taper t t))))
				(map! (lambda ()
						(defq a (* (n2d (!)) (const (/ +double_2pi (n2d +sides)))) cy (cos a) sz (sin a))
						(list (doubles x (* cy deep k +double_1/2) (* sz wide k +double_1/2))
							(vec-unit (doubles (* (- +double_1/2 t) +nose_lean) (/ cy deep) (/ sz wide)) +fish_ahead)))
					'() 0 +sides))
			'() 0 (inc +rings)))
	(each (lambda (r0 r1)
			(each! (lambda ()
					(defq i (!) j (% (inc i) +sides))
					(bind '(a na) (elem-get r0 i))
					(bind '(b nb) (elem-get r0 j))
					(bind '(c nc) (elem-get r1 j))
					(bind '(d nd) (elem-get r1 i))
					(push out (fish-corner a na) (fish-corner c nc) (fish-corner b nb)
						(fish-corner a na) (fish-corner d nd) (fish-corner c nc)))
				'() 0 +sides))
		(slice rings 0 -2) (slice rings 1 -1))
	;the body closed where the tail's root is, its last ring, facing back
	(defq root (last rings) end (doubles (first (first (first root))) +double_0 +double_0)
		aft (const (doubles +double_-1 +double_0 +double_0)))
	(each (lambda ((p &ignore) (q &ignore))
			(push out (fish-corner end aft) (fish-corner q aft) (fish-corner p aft)))
		root (cat (rest root) (list (first root))))
	;the fins, seen from either side of the body
	(defq side (const (doubles +double_0 +double_0 +double_1)))
	(fish-fins out (if shark +shark_tail +tail) deep wide side :t)
	(fish-fins out (if shark +shark_fin +fin) deep wide side :t)
	(if shark (fish-fins out +pectorals deep wide (const (doubles +double_0 +double_1 +double_0)) :t))
	;its eyes, each side of its head, set into it; a shark's small
	(defq t (/ (- +double_1/2 +eye_x) +body_long) k (* (sin (* +deepest (sqrt t))) (- +double_1 (* +taper t t)))
		r (* deep (if shark +shark_eye +eye_size)) y (* deep k +eye_up)
		;the side of the head at that height, and the eye a little in it
		z (- (* wide k +double_1/2 (sqrt (- +double_1 (* +double_4 +eye_up +eye_up)))) (* r +eye_in)))
	(fish-eye out (doubles +eye_x y z) r)
	(fish-eye out (doubles +eye_x y (neg z)) r)
	(shader-verts-str (nums-convert (apply (const cat) out) (floats))))

(defun fish-mesh (kind)
	; (fish-mesh kind) -> str
	;the mesh of a kind of fish as the shaders want it, a vertex where it is
	;and its normal: the body, rings round x, deepest a third back from the
	;nose; the tail, forked, a shark's upper blade the longer; the fin on its
	;back, a shark's tall; and a shark's fins out each side
	(if (= kind +fish_kind_ray) (ray-mesh) (body-mesh kind)))

(defun fish-spot (water eye forward far)
	; (fish-spot water eye forward far) -> :nil | doubles
	;a place in the open water far off ahead of the eye, of a few tries
	(defq at :nil)
	(times 8
		(unless at
			(defq a (* (- (rnd-unit) +double_1/2) +double_pi) c (cos a) s (sin a)
				fx (first forward) fz (third forward) fl (sqrt (+ (* fx fx) (* fz fz))))
			(if (> fl +double_0) (setq fx (/ fx fl) fz (/ fz fl)) (setq fx +double_1 fz +double_0))
			(defq p (doubles (+ (first eye) (* far (- (* fx c) (* fz s))))
					(+ (second eye) (* (- (rnd-unit) +double_1/2) +spot_spread))
					(+ (third eye) (* far (+ (* fx s) (* fz c))))))
			(if (> (water p) +spot_clear) (setq at p))))
	at)

(defun fish-type (kind)
	; (fish-type kind) -> num
	;the type of a kind of fish, what its body is and what it meets, and
	;what its sense finds, its own kind
	(case kind
		(+fish_kind_silver +type_silver)
		(+fish_kind_striped +type_striped)
		(+fish_kind_shark +type_shark)
		(+fish_kind_ray +type_ray)))

(defun fish-box (kind)
	; (fish-box kind) -> shape
	;the box a shark's or a ray's body is in the world, of its length
	(if (= kind +fish_kind_shark)
		(list (doubles +double_0 +double_0 +double_0) :nil (list :box +double_1/2 +shark_deep +shark_wide))
		(list (doubles +ray_mid +ray_mid_up +double_0) :nil (list :box +ray_half +ray_deep +ray_span))))

(defun school-new (water eye forward far kind world now)
	; (school-new water eye forward far kind world now) -> :nil | school
	;a school of a kind far off ahead of the eye, a +school of +fish: each
	;a thing of the world, lib/physics, a small ball of its kind's bit, a
	;shark's or a ray's a box about it, turned as it swims by turn, and its
	;sense keeping the fish of its kind it sees, of any school, so schools
	;that meet are one, (. world :flock)
	(when (defq at (fish-spot water eye forward far))
		(enum-bind +kind (elem-get +kinds kind) fish more long slow fast)
		(defq long (n2d long) type (fish-type kind) solid (within kind +fish_kind_lone)
			ball (list (doubles +double_0 +double_0 +double_0) :nil (list :sphere (* long +body_part))))
		(defq heading (vec-unit (doubles (- (rnd-unit) +double_1/2) +double_0 (- (rnd-unit) +double_1/2)) +fish_ahead))
		(list kind at now
			(map! (lambda ()
					(defq p (nums-add at (doubles (* (- (rnd-unit) +double_1/2) +double_4) (* (- (rnd-unit) +double_1/2) +double_2)
							(* (- (rnd-unit) +double_1/2) +double_4)))
						speed (+ (n2d slow) (* (rnd-unit) (- (n2d fast) (n2d slow))))
						turn (if solid (fish-turn (doubles +double_1 +double_0 +double_0 +double_0) heading))
						body (if solid
							;solid to the diver, the sub's thing of the world met with it
							(. world :add :fish p (fish-box kind) :scale long :follow turn
								:vel (nums-scale heading speed) :rate +stone_rate :type type :mask (logior type +type_sub))
							(. world :add :fish p ball :vel (nums-scale heading speed) :rate +stone_rate :type type :mask type)))
					(list p heading speed (* (rnd-unit) +double_2pi) body
						(. world :keep (. world :sense body :mates (* +sees long) type)) turn))
				'() 0 (+ fish (random (inc more))))
			'() 0 0)))

(defun fish-steer (water eye fish world long dt sharks low shy curious stones goal surface)
	; (fish-steer water eye fish world long dt sharks low shy curious stones goal surface) -> :t | :nil
	;one fish turned toward where the fish of its kind it sees and the water
	;would have it go, its flock, (. world :flock), of what its sense keeps,
	;its body's velocity its way and speed, the mover's to move it, and
	;shoved out of a stone it is in, eased; stones, those near its school,
	;each (centre reach), goal where its school goes, surface how high the
	;water is; :t if the diver or a shark scared it
	(enum-bind +fish fish at way speed body kept turn)
	(defq mover (. world :mover) want (nums-scale way +double_1) scared :nil)
	(when (defq flock (. world :flock body kept (* +too_near long)))
		(bind '(n mid vel push) flock)
		(setq want (nums-add want (nums-add (nums-scale push +apart)
			(nums-add (nums-scale (vec-unit vel +fish_ahead) +same)
				(nums-scale (vec-unit (nums-sub mid at) +fish_ahead) +middle))))))
	(setq want (nums-add want (nums-scale (vec-unit (nums-sub goal at) +fish_ahead) +goal)))
	;a ray down to keep near the floor
	(defq h (water at))
	(and low (> h +ray_over) (setq want (nums-add want (doubles +double_0 (neg +ray_dive) +double_0))))
	;from the rock, along the slope of the field, and from the surface
	(when (< h +rock_near)
		(defq e +double_1/2 g (doubles (- (water (nums-add at (doubles e +double_0 +double_0))) h)
				(- (water (nums-add at (doubles +double_0 e +double_0))) h)
				(- (water (nums-add at (doubles +double_0 +double_0 e))) h)))
		(setq want (nums-add want (nums-scale (vec-unit g +fish_ahead) (* +from_rock (- +double_1 (/ h +rock_near)))))))
	;from the diver, shy as far as shy, and from a shark
	(when (< (defq dd (nums-dot (defq d (nums-sub at eye)) d)) (* shy shy))
		(setq want (nums-add want (nums-scale (vec-unit d +fish_ahead) +from_diver)) scared :t))
	;a shark curious of the diver as far off as curious: drawn in to as near
	;as it keeps, pushed off nearer, and circling there
	(when (and curious (< dd (* curious curious)))
		(defq dist (sqrt dd) to (nums-scale d (recip (max dist +double_1)))
			by (max +double_-1 (min +double_1 (/ (- dist +shark_keep) +shark_keep))))
		(setq want (nums-add want (nums-add (nums-scale to (* (neg by) +curious_pull))
			(nums-scale (vec-unit (doubles (neg (third d)) +double_0 (first d)) +fish_ahead) +curious_round)))))
	(each (lambda (shark_at)
			(when (< (nums-dot (defq d (nums-sub at shark_at)) d) (* +shark_near +shark_near))
				(setq want (nums-add want (nums-scale (vec-unit d +fish_ahead) +from_diver)) scared :t)))
		sharks)
	;from the stones near it, the harder the nearer, and the way out of
	;those its body is in
	(defq sees_stone (* +stone_sees long) out_of (doubles +double_0 +double_0 +double_0)
		keep (- sees_stone (* +stone_body long)))
	(each (lambda ((c reach))
			(defq d (nums-sub at c) far (sqrt (nums-dot d d)) depth (- (+ sees_stone reach) far))
			(when (and (> depth +double_0) (> far +double_0))
				(setq d (nums-scale d (recip far)) want (nums-add want (nums-scale d (* +from_stone (/ depth sees_stone)))))
				(if (> depth keep) (setq out_of (nums-add out_of (nums-scale d (- depth keep)))))))
		stones)
	(setq want (vec-unit want +fish_ahead))
	;turned toward it no faster than it can, level the more, and on
	(defq k (min +double_1 (* dt +turn_rate)) way (vec-unit (vec-lerp way want k) +fish_ahead))
	;never steeper than a fish swims, and down again from the surface
	(elem-set way 1 (max (neg +steep_most) (min +steep_most (* (second way) +level_by))))
	(if (> (second at) (- surface +surface_near +double_1)) (elem-set way 1 (min (second way) (neg +double_1/4))))
	(setq way (vec-unit way +fish_ahead))
	(elem-set fish +fish_way way)
	(if turn (fish-turn turn way))
	(nums-scale way speed (. mover :vel body))
	(. mover :shove body out_of :t)
	scared)

(defun fish-groups (fish)
	; (fish-groups fish) -> (fish ...)
	;a school's fish in groups, each of those that see one another, by what
	;their senses keep, the largest first
	(defq of (Fmap 31) taken (Fmap 31) groups (list))
	(each (# (. of :insert (elem-get %0 +fish_body) %0)) fish)
	(each (lambda (f)
			(unless (. taken :find (elem-get f +fish_body))
				(. taken :insert (elem-get f +fish_body) :t)
				(defq group (list f) i 0)
				(while (< i (length group))
					(each (lambda (id)
							(when (and (defq g (. of :find id)) (not (. taken :find id)))
								(. taken :insert id :t)
								(push group g)))
						(elem-get (elem-get group i) +fish_kept))
					(++ i))
				(push groups group)))
		fish)
	(sort groups (# (- (length %1) (length %0)))))

(defun schools-regroup (schools now)
	; (schools-regroup schools now) -> schools
	;a school scared lately in groups, (fish-groups), the largest keeping it,
	;each other of +split_least fish or more, or a third of the least of
	;its kind's schools, a school of its own making for
	;a new place, fewer kept with it to find it again; then each school that
	;sees a fish of another of its kind, neither scared lately, one with it,
	;the larger's goal theirs. Not the sharks and rays, each alone
	(defq out (list))
	(each (lambda (school)
			(enum-bind +school school kind fish scared_at)
			(push out school)
			(when (and (within kind +fish_kind_schooling) (< (- now scared_at) +scared_long)
					(> (length fish) (defq least (max +split_least (/ (elem-get (elem-get +kinds kind) +kind_fish) 3)))))
				(defq groups (fish-groups fish) keep (first groups))
				(each! (lambda (group)
						(if (< (length group) least)
							(setq keep (cat keep group))
							(push out (list kind (nums-scale (elem-get (first group) +fish_at) +double_1) 0 group (list) 0 scared_at))))
					(list groups) 1 -1)
				(elem-set school +school_fish keep)))
		schools)
	;each fish's school, by its body
	(defq owner (Fmap 101) gone (map (const (lambda (&ignore) :nil)) out))
	(each (lambda (school)
			(defq i (!))
			(each (# (. owner :insert (elem-get %0 +fish_body) i)) (elem-get school +school_fish)))
		out)
	(each (lambda (school)
			(defq i (!))
			(enum-bind +school school kind fish scared_at)
			(when (and (within kind +fish_kind_schooling) (not (elem-get gone i)) (>= (- now scared_at) +scared_long)
					(defq j (some (lambda (f)
							(some (lambda (id)
									(and (defq o (. owner :find id)) (/= o i) (not (elem-get gone o))
										(>= (- now (elem-get (elem-get out o) +school_scared_at)) +scared_long) o))
								(elem-get f +fish_kept)))
						fish)))
				;the smaller's fish to the larger
				(defq other (elem-get out j))
				(bind '(big small b s) (if (>= (length fish) (length (elem-get other +school_fish)))
					(list school other i j) (list other school j i)))
				(each (# (. owner :insert (elem-get %0 +fish_body) b)) (elem-get small +school_fish))
				(elem-set big +school_fish (cat (elem-get big +school_fish) (elem-get small +school_fish)))
				(elem-set gone s :t)))
		out)
	(defq kept (list))
	(each (# (unless %1 (push kept %0))) out gone)
	kept)

(defun schools-move (schools water eye forward view now dt surface noise world &optional stones)
	; (schools-move schools water eye forward view now dt surface noise world [stones]) -> schools
	;each fish a thing of the world, lib/physics, moved by its mover, its steering its velocity; a
	;school let go of, its bodies with it
	;(stones at r) -> ((centre reach) ...), the stones a ball of r there
	;meets, asked the once a school a step, round its middle
	;the schools moved on a step, regrouped, (schools-regroup), those gone
	;far off let go of and new ones come in their place ahead, as many fish
	;of each kind as there should be, now the time of the clock they go by. The
	;louder the diver's scooter, noise 0 to 1, the further off they flee it
	(defq out (list) sharks (list) shy (* +diver_near (+ +double_1 (* noise +noise_shy))))
	(each (lambda (school)
			(enum-bind +school school kind fish)
			(if (= kind +fish_kind_shark) (push sharks (elem-get (first fish) +fish_at))))
		schools)
	(each (lambda (school)
			(enum-bind +school school kind goal goal_at fish near_stones stones_at)
			(defq long (n2d (elem-get (elem-get +kinds kind) +kind_long)) mid (doubles +double_0 +double_0 +double_0))
			(each (# (setq mid (nums-add mid (elem-get %0 +fish_at)))) fish)
			(setq mid (nums-scale mid (recip (n2d (length fish)))))
			(when (< (sqrt (nums-dot (defq d (nums-sub mid eye)) d)) (* view +goes))
				;the stones near the school, as far as its fish spread and see them,
				;looked for again now and then, as it moves on
				(when (and stones (> (- now stones_at) +stones_look))
					(setq near_stones (stones mid (* long (+ +school_spread +stone_sees))))
					(elem-set school +school_near_stones near_stones)
					(elem-set school +school_stones_at now))
				;a new place to wander to now and then
				(when (or (> (- now goal_at) +wander_long) (< (nums-dot (defq g (nums-sub goal mid)) g) +double_4))
					;somewhere ahead of the diver, so schools cross its way
					(defq to (nums-add (nums-add eye (nums-scale forward +ahead_goal))
						(doubles (* (- (rnd-unit) +double_1/2) +double_2 +wander_most)
							(* (- (rnd-unit) +double_1/2) +double_4) (* (- (rnd-unit) +double_1/2) +double_2 +wander_most))))
					(elem-set to 1 (min (second to) (- surface +surface_near)))
					(if (> (water to) +goal_clear) (setq goal to goal_at now))
					(elem-set school +school_goal goal)
					(elem-set school +school_goal_at goal_at))
				(each (lambda (f)
						;a shark curious of the diver, more of a louder scooter, a ray
						;minding it not at all, the rest shy of it
						(if (fish-steer water eye f world long dt (if (= kind +fish_kind_shark) '() sharks) (= kind +fish_kind_ray)
								(if (within kind +fish_kind_lone) +double_0 shy)
								(if (= kind +fish_kind_shark) (* +shark_curious (+ +double_1 (* noise +noise_curious)))) near_stones
								goal surface)
							(elem-set school +school_scared_at now))
						(defq at (elem-get f +fish_at))
						(if (> (second at) (- surface +surface_near)) (elem-set at 1 (- surface +surface_near))))
					fish)
				(push out school)))
		schools)
	;the schools let go of, their fish's bodies let go of
	(each (lambda (school)
			(unless (find school out) (each (# (. world :remove (elem-get %0 +fish_body))) (elem-get school +school_fish))))
		schools)
	(setq out (schools-regroup out now))
	;as many fish of each kind as there should be, as many schools of the
	;least of them, new schools till then
	(each! (lambda ()
			(defq kind (!) have (reduce (# (if (= (elem-get %1 +school_kind) kind) (+ %0 (length (elem-get %1 +school_fish))) %0)) out 0))
			(defq due (* (elem-get (elem-get +kinds kind) +kind_schools) (elem-get (elem-get +kinds kind) +kind_fish)))
			(while (and (< have due) (or (within kind +fish_kind_schooling) (= (random +shark_seldom) 0))
					;at first round the diver, after out where the water hides them
					(defq s (school-new water eye forward
						(* view (if (empty? schools) (+ +first_least (* (rnd-unit) +first_more)) +comes)) kind world now)))
				(push out s)
				(setq have (+ have (length (elem-get s +school_fish))))))
		'() 0 +fish_kind_size)
	out)

(defun fish-matrix (at way long)
	; (fish-matrix at way long) -> mat4x4
	;a fish where it is, its x the way it swims, its y up, of its length
	(bind '(up side) (fish-axes way))
	(mat4x4-axes (nums-scale way long) (nums-scale up long) (nums-scale side long) at))

(defun fish-draws (schools had mesh_base lens eye_val pvals files seconds eye forward view)
	; (fish-draws schools had mesh_base lens eye_val pvals files seconds eye forward view) -> draws
	;the fish near enough and not behind, each where it is, swimming its
	;way, its tail beating as fast as it swims, the pixel shader's inputs the
	;one list for all
	(defq out (list) time_val (list 'time seconds))
	(each (lambda (school)
			(enum-bind +school school kind fish)
			(when (elem-get had kind)
				(defq long (n2d (elem-get (elem-get +kinds kind) +kind_long))
					swing (cond ((= kind +fish_kind_shark) +shark_swing) ((= kind +fish_kind_ray) +ray_flap) (+swing)))
				(each (lambda ((at way speed phase &ignore))
						(defq d (nums-sub at eye) far (sqrt (nums-dot d d)))
						(and (< far view) (> (nums-dot d forward) (neg long))
							(push out (list (+ mesh_base kind)
								(list (list 'model (fish-matrix (nums-sub at eye) way long)) lens eye_val
									(list 'fish (doubles (n2d kind) phase (* +beat (/ speed long)) swing)) time_val)
								;a ray is one sheet, its belly seen as it flaps, every
								;triangle drawn
								pvals '() files (if (= kind +fish_kind_ray) :none)))))
					fish)))
		schools)
	out)

;module
(export-symbols '(fish-mesh schools-move fish-draws))
(env-pop)
