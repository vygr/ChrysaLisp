;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The ways over the ground of Armour's city for what walks in it.
;
; (Walls) is the buildings that come down to the ground, and whether a line
; over it is clear of them: some microseconds, what the app asks as it
; goes.
;
; (Ways) is the walls and a graph of places all over the ground, +ground_per
; a block, and finds the way from one place to another round them, or over
; the rubble of those broken: some milliseconds, so it is a child's of a
; farm of its own, way_child.lisp, never behind the making of a building.
; A job is a city's seed, the number of the ask, from where to where, and
; the buildings broken by then; the answer is its number and the places to
; turn at, none if there is no way.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/nav/graph.inc")
(import "./city.inc")

(structure +way_job +job_size
	(uint seed num)
	(offset data))

(structure +way_reply +job_reply_size
	(uint num)
	(offset data))

;module
(env-push)

;the ground's graph, how many places a side, how many a block and how
;far apart, a block's junctions among them; how far from a wall a mech
;keeps; what is more than so high over the ground, a tower on its feet,
;is no wall
(defq +ground_side 41 +ground_per 4 +ground_apart (n2d 32) +wall_keep (n2d 4.5) +wall_under (n2d 10)
	;how far before a kerb what comes to it is lifted, and how far it takes
	+kerb_before (n2d 1.7) +kerb_rise (n2d 0.8)
	;what going over the rubble of a building costs, of the way round it
	+rubble_cost +double_2
	;the places of the ground's graph about one
	+pilot_round ''((0 0) (1 0) (-1 0) (0 1) (0 -1) (1 1) (-1 1) (1 -1) (-1 -1)))

(defun ground-stood (plan x z)
	; (ground-stood plan x z) -> double
	;how high a foot or a track stands at x z: the ground, and on a block
	;its pavement, a kerb higher than the road, from a little before the
	;kerb, as what stands there is over it already
	(defq h (city-height plan x z) across (lambda (v lanes)
			(defq u (/ (+ v +city_half) +block) i (max 0 (min (const (dec +blocks)) (n2i (floor u)))) at (* (- u (n2d i)) +block))
			(min (- at (city-half-road (elem-get lanes i))) (- +block at (city-half-road (elem-get lanes (inc i))))))
		in (progn (enum-bind +plan (lanes_x lanes_z) plan) (min (across x lanes_x) (across z lanes_z))))
	(if (> in (neg +kerb_before)) (+ h (* +kerb (min +double_1 (/ (+ in +kerb_before) +kerb_rise)))) h))

(defun line-box? (x0 z0 x1 z1 m)
	; (line-box? x0 z0 x1 z1 m) -> :t | :nil
	;does a line over the ground meet a mass's box, as near as a mech keeps
	(bind '(bx0 bz0 bx1 bz1 &ignore) m)
	(defq near +double_0 far +double_1 slab (lambda (o d lo hi)
		(cond
			((< (abs d) (const (n2d 0.001))) (if (or (< o lo) (> o hi)) (setq far +double_-1)))
			(:t (defq a (/ (- lo o) d) b (/ (- hi o) d))
				(setq near (max near (min a b)) far (min far (max a b)))))))
	(slab x0 (- x1 x0) (- bx0 +wall_keep) (+ bx1 +wall_keep))
	(slab z0 (- z1 z0) (- bz0 +wall_keep) (+ bz1 +wall_keep))
	(<= near far))

(defclass Walls (plan masses) :nil
	; (Walls plan masses) -> walls
	;the buildings of a city that stand on the ground: (masses b) is block
	;b's
	(def this :plan plan :masses masses :walls (Fmap 101))

	(defmethod :walls (b)
		; (. ways :walls b) -> masses
		;block b's boxes that come down to the ground, kept
		(raise :walls :masses)
		(unless (defq got (. walls :find b))
			(bind '(x z) (city-block-at (% b +blocks) (/ b +blocks)))
			(defq over (+ (city-height (get :plan this) (+ x (const (* +block +double_1/2))) (+ z (const (* +block +double_1/2)))) +wall_under))
			(. walls :insert b (setq got (filter (# (< (elem-get %0 +box_y0) over)) (masses b)))))
		got)

	(defmethod :met (x0 z0 x1 z1)
		; (. ways :met x0 z0 x1 z1) -> (id ...)
		;the buildings a line over the ground goes through, as near as a mech
		;keeps
		(defq out (list) block_of (lambda (v) (max 0 (min (const (dec +blocks)) (n2i (floor (/ (+ v +city_half) +block))))))
			i0 (block_of (min x0 x1)) i1 (block_of (max x0 x1)) j1 (block_of (max z0 z1)) bj (block_of (min z0 z1)))
		(while (<= bj j1)
			(defq bi i0)
			(while (<= bi i1)
				(each (# (and (not (find (elem-get %0 +box_id) out)) (line-box? x0 z0 x1 z1 %0) (push out (elem-get %0 +box_id))))
					(. this :walls (+ bi (* bj +blocks))))
				(setq bi (inc bi)))
			(setq bj (inc bj)))
		out)

	(defmethod :clear? (x0 z0 x1 z1)
		; (. ways :clear? x0 z0 x1 z1) -> :t | :nil
		;may a mech go straight from one place to another, nothing standing
		;in the way, and no building that was
		(empty? (. this :met x0 z0 x1 z1)))
	)

(defclass Ways (plan masses broken?) (Walls plan masses)
	; (Ways plan masses broken?) -> ways
	;the ways round them, or over one shot open, (broken? id)
	(defq places (graph) links (list))
	(times +ground_side
		(defq z (- (* (n2d (!)) +ground_apart) +city_half))
		(times +ground_side (graph-node places (doubles (- (* (n2d (!)) +ground_apart) +city_half) +double_0 z))))
	(times (* +ground_side +ground_side)
		(defq n (!) i (% n +ground_side) j (/ n +ground_side))
		(each (lambda ((di dj))
				(defq ni (+ i di) nj (+ j dj))
				(and (< -1 ni +ground_side) (< -1 nj +ground_side) (graph-link places n (+ ni (* nj +ground_side)))))
			'((1 0) (0 1) (1 1) (-1 1))))
	(def this :broken? broken? :places places :crossed (Fmap 1001) :done (map! (const (lambda () :nil)) '() 0 (const (* +blocks +blocks))))

	(defmethod :block (b)
		; (. ways :block b)
		;the links of the ground's graph that block b's buildings are in the
		;way of, found once: each box tried only with the links about it
		(raise :done :crossed :places)
		(unless (elem-get done b)
			(elem-set done b :t)
			(defq on (lambda (v) (/ (+ v +city_half) +ground_apart)))
			(each (lambda (m)
					(bind '(bx0 bz0 bx1 bz1 & & & id &ignore) m)
					(defq i0 (max 0 (n2i (floor (on (- bx0 +wall_keep))))) j0 (max 0 (n2i (floor (on (- bz0 +wall_keep)))))
						i1 (min (const (dec +ground_side)) (n2i (ceil (on (+ bx1 +wall_keep))))) j1 (min (const (dec +ground_side)) (n2i (ceil (on (+ bz1 +wall_keep))))) j j0)
					(while (<= j j1)
						(defq i i0)
						(while (<= i i1)
							(defq n (+ i (* j +ground_side)) at (graph-place places n) x (first at) z (third at))
							(each (lambda ((di dj))
									(and (<= i0 (+ i di) i1) (<= (+ j dj) j1)
										(line-box? x z (+ x (* (n2d di) +ground_apart)) (+ z (* (n2d dj) +ground_apart)) m)
										(. crossed :update (+ (* n 2000) n di (* dj +ground_side)) (# (if %0 (if (find id %0) %0 (push %0 id)) (list id))))))
								'((1 0) (0 1) (1 1) (-1 1)))
							(setq i (inc i)))
						(setq j (inc j))))
				(. this :walls b))))

	(defmethod :route (x0 z0 x1 z1)
		; (. ways :route x0 z0 x1 z1) -> ((x z) ...)
		;the way over the ground from one place to another: round what
		;stands, over rubble if that is much the shorter, each leg as long as
		;it can be; as near as it can come to a place in a building, and
		;none, '(), if there is no way
		(raise :places :crossed :broken?)
		(defq me this node_at (lambda (x z)
				(defq side (lambda (v) (max 0 (min (const (dec +ground_side)) (n2i (floor (+ (/ (+ v +city_half) +ground_apart) +double_1/2)))))))
				(+ (side x) (* (side z) +ground_side)))
			cost (lambda (g a b)
				(defq lo (min a b) d (abs (- a b)) at (graph-place g lo)
					;the block the link is in, or along the edge of
					bx (min (const (dec +blocks)) (/ (if (= d (const (dec +ground_side))) (dec (% lo +ground_side)) (% lo +ground_side)) +ground_per))
					bz (min (const (dec +blocks)) (/ (/ lo +ground_side) +ground_per)))
				(. me :block (+ bx (* bz +blocks)))
				(defq ids (. crossed :find (+ (* lo 2000) (max a b))) far (if (or (= d 1) (= d +ground_side)) +ground_apart (const (* +ground_apart (sqrt +double_2)))))
				(cond
					((not ids) far)
					((every broken? ids) (* far +rubble_cost))
					(:nil)))
			;the nearest place it can get to straight, else the nearest that is
			;not in a building, :nil if none is near
			open_at (lambda (x z)
				(defq n (node_at x z) best :nil least :nil)
				(each (lambda ((di dj))
						(defq i (+ (% n +ground_side) di) j (+ (/ n +ground_side) dj))
						(when (and (< -1 i +ground_side) (< -1 j +ground_side))
							(defq k (+ i (* j +ground_side)) at (graph-place places k) ax (first at) az (third at) dx (- ax x) dz (- az z))
							(when (. me :clear? ax az ax az)
								(defq dd (+ (* dx dx) (* dz dz) (if (. me :clear? x z ax az) +double_0 (const (* (n2d 128) (n2d 128))))))
								(if (or (not least) (< dd least)) (setq least dd best k)))))
					+pilot_round)
				best)
			from (open_at x0 z0) to (open_at x1 z1)
			found (and from to (graph-route places from to cost))
			pts (map (# (defq at (graph-place places %0)) (list (first at) (third at))) (ifn found '())) out (list) x x0 z z0 i 0)
		;to the very place, if it is not in a building
		(if (. this :clear? x1 z1 x1 z1) (push pts (list x1 z1)))
		;only the places it has to turn at
		(while (< i (length pts))
			(defq j (min (+ i 7) (dec (length pts))))
			(while (and (> j i) (bind '(px pz) (elem-get pts j)) (not (. me :clear? x z px pz))) (setq j (dec j)))
			(bind '(px pz) (elem-get pts j))
			(push out (list px pz))
			(setq x px z pz i (inc j)))
		out)
	)

;module
(export-symbols '(ground-stood))
(export-classes '(Walls Ways))
(env-pop)
