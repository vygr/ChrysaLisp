;assures lib/nest/nest lib/nest/names lib/nest/lisp
(report-header "Boxes in boxes: what is on a line or near a place, against a look at them all")
(import "lib/nest/nest.inc")
(import "lib/math/random.inc")

(defq tn_rows (nest-rows '(3 1 4) '(2 1)))
(assert-eq "three things are five rows" 5 (nest-length tn_rows))
(assert-list-eq "each is gone on from past all that is in it" '(5 4 3 4 5)
	(map (# (n2i (elem-get tn_rows (+ (* %0 +nest_size) +nest_skip)))) '(0 1 2 3 4)))
(assert-list-eq "and those that are things have their numbers, in order" '(0 0 4 2 5)
	(map (# (n2i (elem-get tn_rows (+ (* %0 +nest_size) +nest_leaf)))) '(0 1 2 3 4)))

(defq tn_seed 7)
(defun tn-pick (n)
	; (tn-pick num) -> num
	;one of so many, the same every run
	(% (>> (setq tn_seed (rnd-hash-next tn_seed)) 8) n))

(defun tn-at (n)
	; (tn-at num) -> float
	;a place up to so far either way, in eighths
	(/ (n2f (- (tn-pick (* n 16)) (* n 8))) +float_8))

(defun tn-boxes (n)
	; (tn-boxes num) -> floats
	;so many boxes, here and there
	(defq out (floats))
	(times n
		(defq lo (map (lambda (_) (tn-at 50)) '(0 1 2)))
		(each (# (push out %0)) lo)
		(each (# (push out (+ %0 (abs (tn-at 6))))) lo))
	out)

(defun tn-box (boxes id)
	; (tn-box boxes id) -> (lo hi)
	(defq box (nums-convert (slice boxes (* id +nest_box_size) (* (inc id) +nest_box_size)) (doubles)))
	(list (slice box 0 +nest_box_hi) (slice box +nest_box_hi -1)))

(defun tn-spot (n)
	; (tn-spot num) -> doubles
	(doubles (n2d (tn-at n)) (n2d (tn-at n)) (n2d (tn-at n))))

(defun tn-same (rows boxes)
	; (tn-same rows boxes) -> num
	;of some lines and boxes, how many the nest does not answer as a look at each does
	(defq wrong 0 n (/ (length boxes) +nest_box_size) far +double_3)
	(times 12
		(defq from (tn-spot 60) way (tn-spot 30) hits (list) close (list)
			low (tn-spot 50) high (nums-add low (const (doubles (n2d 9) (n2d 9) (n2d 9)))))
		(times n
			(bind '(lo hi) (tn-box boxes (!)))
			(if (defq along (ray-box from way lo hi far)) (push hits (str (list along (!)))))
			(and (every (const <=) lo high) (every (const <=) low hi) (push close (!))))
		(defq got (nest-ray rows from way far))
		(unless (eql (str (sort hits)) (str (sort (map (const str) got)))) (++ wrong))
		(if (some! (# (< (first %1) (first %0))) (list got (rest got)) :nil 0) (++ wrong))
		(unless (eql (str close) (str (sort (nest-within rows low high) (const -)))) (++ wrong)))
	wrong)

(each (lambda (n)
		(defq boxes (tn-boxes n) rows (nest-fit (apply (const nest-rows) (nest-cut boxes)) boxes))
		(assert-eq (cat "what a line meets, and what a box touches, of " (str n)) 0 (tn-same rows boxes))
		;moved, and the nest fitted to them as it is
		(setq boxes (tn-boxes n))
		(assert-eq (cat "and once they have moved, of " (str n)) 0 (tn-same (nest-fit rows boxes) boxes)))
	'(1 2 3 7 64 150))

(assert-list-eq "one of nothing meets nothing" '()
	(nest-ray (nest-fit (nest-rows '() '()) (floats)) (doubles +double_0 +double_0 +double_0) (doubles +double_1 +double_0 +double_0) (const (n2d 1000))))

;the boxes round things, against their shapes' boxes turned a corner at a time
(import "lib/nest/shape.inc")
(import "lib/math/quaternion.inc")
(defq tn_a (nest-shape (nest-part +nest_kind_box 1 '(3 1 2) '(1 0 4))) tn_b (nest-shape (nest-part +nest_kind_ball 1 '(2 0 0)))
	tn_shapes (cat tn_a tn_b) tn_things (doubles) tn_all (list))
(times 40
	(defq which (% (!) 2) at (tn-spot 50) turn (quat-unit (doubles (n2d (tn-at 3)) (n2d (tn-at 3)) (n2d (tn-at 3)) (+ (n2d (tn-at 3)) (const (n2d 0.01)))))
		big (n2d (inc (tn-pick 3))))
	(push tn_all (list which at turn big))
	(setq tn_things (cat tn_things (nest-thing at turn (if (= which 0) 0 (length tn_a)) big (!)))))
(defq tn_got (floats))
(times (* 40 +nest_box_size) (push tn_got +float_0))
(nest-boxes tn_things tn_shapes +double_1/2 tn_got)
(assert-eq "the box round a thing is that of its shape's corners as they are turned, and so much more" 0
	(reduce (lambda (wrong (which at turn big))
			(bind '(mid half) (nest-shape-box (if (= which 0) tn_a tn_b)))
			(defq lo :nil hi :nil id (!))
			(each (lambda (corner)
					(defq p (nums-add at (nums-scale (quat-vec3-rot turn (nums-add mid (nums-mul half corner))) big)))
					(setq lo (if lo (nums-min lo p) p) hi (if hi (nums-max hi p) p)))
				(map (# (doubles (if (= (logand %0 1) 0) +double_-1 +double_1) (if (= (logand %0 2) 0) +double_-1 +double_1) (if (= (logand %0 4) 0) +double_-1 +double_1))) '(0 1 2 3 4 5 6 7)))
			(bind '(low high) (tn-box tn_got id))
			(if (some (# (> (abs %0) (const (n2d 0.001)))) (cat (nums-sub (nums-sub lo low) (const (doubles +double_1/2 +double_1/2 +double_1/2))) (nums-sub (nums-sub high hi) (const (doubles +double_1/2 +double_1/2 +double_1/2)))))
				(inc wrong) wrong))
		tn_all 0))

;what is not a nest is an error, never a fault
(defq tn_far (const (n2d 100)) tn_o (doubles +double_0 +double_0 +double_0) tn_x (doubles +double_1 +double_0 +double_0) tn_bad (nest-rows '(0 1) '(1)))
(elem-set tn_bad +nest_skip +float_0)
(assert-error "a row that goes on to itself" (nest-met tn_bad 0 tn_o tn_x tn_far) "wrong_types")
(assert-error "or in a look near" (nest-touch tn_bad 0 tn_o tn_x) "wrong_types")
(assert-error "links not as long as the rows" (nest-linked (nest-rows '(0 1) '(1)) (floats)) "wrong_types")
(assert-error "boxes too few to fit it to" (nest-fit (nest-rows '(0 1) '(1)) (floats)) "wrong_types")
(assert-error "rows that are not whole" (nest-met (floats) 0 tn_o tn_x tn_far) "wrong_types")
(assert-error "a row before the first" (nest-met tn_rows -1 tn_o tn_x tn_far) "wrong_types")
(assert-error "a shape off the end" (nest-boxes (nest-thing tn_o (quat-unity) 99 1 0) tn_shapes +double_0 (slice tn_got 0 +nest_box_size)) "wrong_types")
(assert-error "a box too few" (nest-boxes tn_things tn_shapes +double_0 (floats)) "wrong_types")
(assert-eq "a row past the last is the end" :nil (nest-met tn_rows 5 tn_o tn_x tn_far))
(assert-eq "a way that goes nowhere meets what it is in" 0 (nest-met (nest-fit (nest-rows '(0) '()) (nums-convert (nums -1 -1 -1 1 1 1) (floats))) 0 tn_o tn_o tn_far))
(assert-eq "nor one so far past it that its bytes go round" :nil (nest-met tn_rows (<< 1 58) tn_o tn_x tn_far))
(assert-eq "in a look near too" :nil (nest-touch tn_rows (<< 1 59) tn_o tn_x))
(defq tn_big (nest-rows '(0) '()))
(elem-set tn_big +nest_leaf (const (n2f (<< 1 62))))
(assert-error "a thing so far off the end that its place goes round" (nest-fit tn_big (slice tn_got 0 +nest_box_size)) "wrong_types")
(assert-error "a shape as far off" (nest-boxes (nest-thing tn_o (quat-unity) (<< 1 62) 1 0) tn_shapes +double_0 (slice tn_got 0 +nest_box_size)) "wrong_types")
(assert-list-eq "those near each other are next to each other, on both sides of 0" '(2 0 3 1)
	(first (nest-cut (nums-convert (nums 1 0 0 1 0 0 100 0 0 100 0 0 -1 0 0 -1 0 0 2 0 0 2 0 0) (floats)))))
(assert-list-eq "a nest of nothing has nothing to meet" '() (nest-ray (nest-of (doubles)) tn_o tn_x tn_far))

;cut for a ray: a big thing is by itself, whatever is by it, and none is lost however few there are
(defq tn_floor (nums-convert (nums 0 0 0 2 2 2  -500 -9 -500 500 -8 500  4 0 0 6 2 2  90 0 0 92 2 2  94 0 0 96 2 2) (floats)))
(bind '(tn_ids tn_firsts) (nest-cut tn_floor))
(assert-list-eq "a floor is the first cut off from what is on it" '(1 (1)) (list (min (first tn_firsts) (- 5 (first tn_firsts))) (if (= (first tn_firsts) 1) (slice tn_ids 0 1) (slice tn_ids -2 -1))))
(each (lambda (n)
		(defq boxes (tn-boxes n) got (nest-cut boxes) rows (nest-fit (apply (const nest-rows) got) boxes))
		(assert-list-eq (cat "each of so many cut is there the once, " (str n)) (map (const !) (str-alloc n)) (sort (apply (const list) (first got)) (const -)))
		(assert-eq (cat "and the nest answers as a look at each does, of " (str n)) 0 (tn-same rows boxes)))
	'(1 2 3 40))

;the cut as Lisp has it, with all of them sorted again at each box, that the native is to be the same as
(defun tn-mids (boxes)
	; (tn-mids boxes) -> (doubles doubles doubles)
	;twice the middles of all of them, each way
	;as doubles, a single pushed to them would be its bits and not its worth
	(defq out (list (doubles) (doubles) (doubles)))
	(each (lambda (box) (each (# (push %0 (+ %1 %2))) out box (slice box +nest_box_hi -1))) (partition (nums-convert boxes (doubles)) +nest_box_size))
	out)

(defun tn-side-of (size)
	; (tn-side-of (x y z)) -> double
	;half how much side a box has, how likely a ray is to meet it
	(bind '(x y z) size)
	(+ (* x y) (* y z) (* z x)))

(defun tn-cut (boxes)
	; (tn-cut boxes) -> ((num ...) (num ...))
	;the things of so many boxes as (nest-order) has them, and how many of each box of
	;others are in the first of its two, for (nest-rows): cut where the two have the least
	;side, each by how many are in it, so that a ray looks in the fewest. For what is kept
	;a while: a big thing is by itself and not in with small ones, and it takes a good
	;deal longer to work out
	(defq mids (tn-mids boxes) lohi (map (lambda (box) (list (slice box 0 +nest_box_hi) (slice box +nest_box_hi -1))) (partition (nums-convert boxes (doubles)) +nest_box_size))
		ids (list) firsts (list) todo (list (map (lambda (_) (!)) (first mids))))
	(while (defq some_ids (pop todo))
		(defq n (length some_ids))
		(cond
			((<= n 1) (each (# (push ids %0)) some_ids))
			(:t (defq least :nil cut 1 order some_ids)
				(each (lambda (mid)
						(defq by (sort (cat some_ids) (lambda (a b)
								(defq p (elem-get mid a) q (elem-get mid b))
								(cond ((< p q) -1) ((> p q) 1) ((- a b)))))
							;how much side what is from each on has
							sides (lambda (all)
								(bind '(lo hi) (map (const cat) (elem-get lohi (first all))))
								(map (lambda (id)
									(bind '(low high) (elem-get lohi id))
									(tn-side-of (nums-sub (nums-max hi high hi) (nums-min lo low lo)))) all))
							before (sides by) after (reverse (sides (reverse by))))
						(times (dec n)
							(defq k (inc (!)) cost (+ (* (elem-get before (dec k)) (n2d k)) (* (elem-get after k) (n2d (- n k)))))
							(if (or (not least) (< cost least)) (setq least cost cut k order by))))
					mids)
				(push firsts cut)
				(push todo (slice order cut -1) (slice order 0 cut)))))
	(list ids firsts))

(defun tn-near (n most)
	; (tn-near num num) -> floats
	;so many boxes at whole places, many of them the same, and some with no size
	(defq out (floats))
	(times n (defq lo (map (lambda (_) (n2f (tn-pick most))) '(0 1 2)))
		(each (# (push out %0)) lo) (each (# (push out (+ %0 (n2f (tn-pick 4))))) lo))
	out)

(assert-list-eq "it is cut as Lisp has it, to the thing, with many alike and with few" '()
	(filter (# (bind '(n most) %0) (defq boxes (if most (tn-near n most) (tn-boxes n)) want (tn-cut boxes) got (nest-cut boxes))
			(notany (const identity) (list (and (every (# (= (length %0) (length %1))) want got) (every (# (every (const =) %0 %1)) want got)))))
		'((1 3) (2 3) (3 2) (9 1) (17 2) (40 3) (90 40) (3 :nil) (64 :nil) (120 :nil))))
(bind '(tn_room tn_put) (map (# (fill (nums) %0 0)) (list (* 3 +nest_room) 4)))
(each (# (assert-error (cat "no order for " (first %0)) (apply (const nest-parted) (rest %0)) "wrong_types"))
	(list (list "boxes that are not two" (floats +float_0) tn_room tn_put) (list "too little room" (tn-boxes 2) (slice tn_room 0 -2) tn_put)
		(list "a list too short to put it in" (tn-boxes 2) tn_room (slice tn_put 0 2)) (list "none" (floats) tn_room (nums))))

(defun tn-round (rows links octant)
	; (tn-round rows links octant) -> (row ...)
	;every row a ray that way comes to if it meets them all, in the order it does
	(defq out (list) row 0)
	(while (>= row 0)
		(push out row)
		(defq pair (neg (n2i (elem-get rows (+ (* row +nest_size) +nest_leaf)))))
		(setq row (cond
			((< pair 0) (n2i (elem-get links (+ (* row +nest_link_size) octant))))
			((= (logand (>> octant (logand (>> pair +nest_pair_way_at) +nest_pair_ways)) 1) (logand pair 1)) (inc row))
			((>> pair +nest_pair_size)))))
	out)
(defq tn_some (tn-boxes 23) tn_nest (nest-fit (apply (const nest-rows) (nest-cut tn_some)) tn_some) tn_links (nest-links tn_nest))
(each (lambda (octant)
		(assert-list-eq (cat "by its links a ray comes to every row once, way " (str octant)) (map (const !) (str-alloc (nest-length tn_nest))) (sort (tn-round tn_nest tn_links octant) (const -))))
	'(0 1 2 3 4 5 6 7))
(defq tn_two (nest-of (doubles +double_0 +double_0 +double_0 +double_1 +double_1 +double_1 +double_8 +double_0 +double_0 +double_10 +double_1 +double_1)) tn_two_links (nest-links tn_two)
	tn_low (if (= (nest-leaf tn_two 1) 0) 1 2))
(assert-list-eq "the nearer of two first, by which way the ray goes along x" (list tn_low (- 3 tn_low)) (list (second (tn-round tn_two tn_two_links 1)) (second (tn-round tn_two tn_two_links 0))))
(assert-eq "a row of others that has links is still of no thing" -1 (nest-leaf tn_two 0))
(assert-true "and is still gone through by the natives" (find 1 (nest-within tn_two (doubles +double_8 +double_0 +double_0) (doubles +double_8 +double_0 +double_0))))
(assert-true "a nest of nothing has links to nowhere, and no rows none" (and (every (# (= %0 +float_-1)) (nest-links (nest-rows '() '()))) (empty? (nest-links (floats)))))
