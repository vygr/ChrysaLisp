;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Hulls, big things of many solids, a station, a ship, met as their
; meshes are, nothing of their shape given by hand:
;
;	(defq hull (Hull (mesh-solids verts stride) [deep]))
;	(defq world (Hulls))
;	(defq id (. world :put hull model))
;	(. world :meet from way)	;where a line first meets one of them
;	(. world :near at r)		;how far in r of one a place is, and the way out
;
; A mesh is a run of closed solids, lib/mesh/solid.inc's, a tube, a box,
; each its own: (mesh-solids). A Hull bakes the bound of each,
; (bound-bake), ./bake.inc, for a nest of its own to cull by, and
; keeps the planes of its faces that all of it is behind, (hull-faces),
; for the answer. That is exact for a solid with no hollow; one with is
; cut in halves, and those in halves, till what is left of its hollows
; is no deeper than deep, (hull-pieces), and filled. So a drum is a
; drum, not the box round it, and an arc an arc.
;
; Hulls is a world of them, each placed as it is drawn, by its matrix,
; moved or let go of; what a look may reach is found by the bounds of
; whole hulls, then of the solids of those, so many of one mesh share
; one Hull, and a big one costs only what is near the look.
;
; One Hulls may be put in another, as a Hull is, and that in another: a
; station of its ring of its sections, a ship of its own. Each is the one
; bound to what it is in, all that is in it in a space of its own, so a
; look that does not reach that bound asks no more of it, and it is
; moved, with all in it, by the one placing. What is met is told by its
; path, the id of each it is in and its own. One whose own have moved,
; come or gone is bounded again when asked, (:refit).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/vector.inc")
(import "././math/quaternion.inc")
(import "././collections/fmap.inc")
(import "./bake.inc")
(import "./collide.inc")
(import "././nest/boxes.inc")

;module
(env-push)

;corners nearer than one over +hull_weld are one; how alike two normals
;are that are one, the cosine between them; the least a normal is, of the
;square of the solid's size; how far past a cut each half goes, of it;
;the most times a solid is cut in halves, and how deep a hollow is
;filled, not cut, if not said, of the mesh's size; and how much further
;off a box's corner is where planes so far off its faces meet, so what is
;near a corner is looked for as far
(defq +hull_weld (n2d 1024) +hull_alike (- +double_1 (/ +double_1 (n2d 1000000))) +hull_lap (n2d 0.0001) +hull_tiny (/ +double_1 (n2d 1000000000000))
	+hull_halves 4 +hull_fill (n2d 0.005) +hull_none (doubles +double_0 +double_0 +double_0) +hull_buckets 1021
	+hull_corner (sqrt +double_3)
	+hull_axes `'(,(list +double_1 +double_0 +double_0) ,(list +double_0 +double_1 +double_0) ,(list +double_0 +double_0 +double_1)))

(defun mesh-solids (verts stride)
	; (mesh-solids verts stride) -> (doubles ...)
	;the closed solids of a mesh, triangles of stride numbers a corner, its
	;x y z first: each the corners of its triangles, 3 numbers each.
	;Triangles that have a corner in one place are of one solid
	(if (floats?? verts) (setq verts (nums-convert verts (doubles))))
	(defq ids (Fmap +hull_buckets) up (list) at (list) out (list) slots (Fmap +hull_buckets)
		root (lambda (i) (while (/= (defq j (elem-get up i)) i) (setq i j)) i))
	(times (/ (length verts) stride)
		(defq o (* (!) stride) key (str (map! (const (lambda (v) (n2i (floor (+ (* v +hull_weld) +double_1/2))))) (list verts) o (+ o 3)))
			i (. ids :find key))
		(unless i (. ids :insert key (setq i (length up))) (push up i))
		(push at i))
	(defq corners (partition at 3))
	(each (lambda ((a b c))
			(setq a (root a))
			(each (# (if (/= (defq r (root %0)) a) (elem-set up r a))) (list b c)))
		corners)
	(each (lambda ((a &ignore))
			(defq r (root a) o (* (!) 3 stride) tris (. slots :find r))
			(unless tris (. slots :insert r (setq tris (list))) (push out tris))
			(times 3 (push tris (slice verts (+ o (* (!) stride)) (+ o (* (!) stride) 3)))))
		corners)
	(map (# (apply (const cat) %0)) out))

(defun hull-faces (solid cuts)
	; (hull-faces solid cuts) -> (planes deep)
	;the planes, (x y z d), a normal out and how far along it the plane is,
	;of a solid's faces, (mesh-solids), each way the once, after those it
	;was cut by: each as far out as the solid goes that way, so all of it
	;is behind, a face in a hollow's moved out; and how far the most moved
	;was, how deep a hollow so filled. A normal is taken as out from the
	;solid's middle, whichever way round its triangles are
	(bind '(lo hi) (vec-bounds-box solid 3))
	(defq least (* (vec-dist lo hi) (vec-dist lo hi) +hull_tiny) mid (nums-scale (nums-add lo hi) +double_1/2)
		;the corners in columns, so all are asked of a plane at once
		cols (unzip solid 3) px (first cols) py (second cols) pz (third cols) planes (cat cuts) deep +double_0)
	(times (/ (length solid) 9)
		(defq o (* (!) 9) p (slice solid o (+ o 3))
			across (vec-cross-3d (nums-sub (slice solid (+ o 3) (+ o 6)) p) (nums-sub (slice solid (+ o 6) (+ o 9)) p))
			long (vec-length across))
		(when (> long least)
			(setq across (nums-scale across (/ (if (< (nums-dot across (nums-sub p mid)) +double_0) +double_-1 +double_1) long)))
			(bind '(x y z) across)
			(unless (defq plane (some (lambda (q) (bind '(qx qy qz &ignore) q) (if (> (+ (* x qx) (* y qy) (* z qz)) +hull_alike) q)) planes))
				(push planes (setq plane (list x y z (reduce max (nums-add (nums-add (nums-scale px x) (nums-scale py y)) (nums-scale pz z)))))))
			(setq deep (max deep (- (elem-get plane 3) (nums-dot across p))))))
	(list planes deep))

(defun hull-behind (solid (x y z d))
	; (hull-behind solid plane) -> doubles
	;the triangles of a solid cut off at a plane, those behind it
	(defq out (list) way (doubles x y z))
	(times (/ (length solid) 9)
		(defq o (* (!) 9) all (map (const (lambda (i) (slice solid (+ o i) (+ o i 3)))) '(0 3 6)) offs (map (# (- (nums-dot %0 way) d)) all) kept (list))
		(times 3
			(defq i (!) j (% (inc i) 3) a (elem-get all i) b (elem-get all j) oa (elem-get offs i) ob (elem-get offs j))
			(if (<= oa +double_0) (push kept a))
			(if (< (* oa ob) +double_0) (push kept (vec-lerp a b (/ oa (- oa ob))))))
		(if (> (length kept) 2)
			(for 2 (length kept) (push out (first kept) (elem-get kept (dec (!))) (elem-get kept (!))))))
	(if (nempty? out) (apply (const cat) out) (doubles)))

(defun hull-pieces (solid deep)
	; (hull-pieces solid deep) -> ((shape planes) ...)
	;a solid, (mesh-solids), as pieces with no hollow deeper than deep,
	;itself if it has none, or +hull_halves cuts have been made: each its
	;bound, (bound-bake), and the planes all of it is behind, in columns,
	;(xs ys zs ds). Cut across whichever of its three ways leaves the
	;halves the least hollow, each half going a hair past the cut, so
	;nothing passes between them
	(defq out (list) stack (list (cat (list solid '() +hull_halves) (hull-faces solid '()))))
	(while (defq piece (pop stack))
		(bind '(solid cuts left planes hollow) piece)
		(task-slice)
		(cond
			((and (> hollow deep) (> left 0))
				(bind '(lo hi) (vec-bounds-box solid 3))
				(defq lap (* (vec-dist lo hi) +hull_lap) least :nil best :nil)
				(each (lambda (axis l h)
						(defq at (* (+ l h) +double_1/2) halves (list) worst +double_0)
						(each (lambda (cut)
								(when (nempty? (defq half (hull-behind solid cut)))
									(bind '(planes hollow) (hull-faces half (defq under (push (cat cuts) cut))))
									(setq worst (max worst hollow))
									(push halves (list half under (dec left) planes hollow))))
							(list (push (cat axis) (+ at lap)) (push (map (const neg) axis) (- lap at))))
						(if (or (not least) (< worst least)) (setq least worst best halves)))
					+hull_axes lo hi)
				(each (# (push stack %0)) best))
			(:t (push out (list (bound-bake solid 3)
				(map! (lambda () (defq k (!)) (apply (const doubles) (map (# (elem-get %0 k)) planes))) '() 0 4))))))
	out)

(defun planes-off (planes (x y z))
	; (planes-off planes p) -> doubles
	;how far a place is out from each plane, less than 0 behind it
	(bind '(xs ys zs ds) planes)
	(nums-sub (nums-add (nums-add (nums-scale xs x) (nums-scale ys y)) (nums-scale zs z)) ds))

(defun planes-meet (planes from way)
	; (planes-meet planes from way) -> :nil | t
	;how far of its way, 0 to 1, a line from a place first is behind all of
	;the planes, 0 if it starts so
	(bind '(xs ys zs &ignore) planes)
	(bind '(x y z) way)
	(defq in +double_0 out +double_1)
	(each (lambda (off by)
			(cond
				((< by +double_0) (setq in (max in (/ (neg off) by))))
				((> by +double_0) (setq out (min out (/ (neg off) by))))
				((> off +double_0) (setq out +double_-1))))
		(planes-off planes from) (nums-add (nums-add (nums-scale xs x) (nums-scale ys y)) (nums-scale zs z)))
	(if (<= in out) in))

(defun shape-span (at turn (mid fit bound &ignore))
	; (shape-span at :nil | turn shape) -> (lo hi)
	;the box square to the axes round a shape, (bound-bake), put at a place
	;and turned
	(defq centre (nums-add at (if turn (quat-vec3-rot turn mid) mid))
		half (collide-extent bound (cond ((not turn) fit) (fit (quat-mul turn fit)) (turn))))
	(list (nums-sub centre half) (nums-add centre half)))

(defun hull-bake (solids &optional deep)
	; (hull-bake solids [deep]) -> (shape shapes planes)
	;what a hull is worked out to be of its solids, most of what it takes to
	;make one, lists and arrays alone, so it can be kept, and a (Hull) made
	;of it: the bound of them all, and the bound of each and its planes. The
	;other tasks of the node given a turn between its solids
	(defq all (apply (const cat) solids))
	(unless deep
		(bind '(lo hi) (vec-bounds-box all 3))
		(setq deep (* (vec-dist lo hi) +hull_fill)))
	(defq pieces (apply (const cat) (map (# (task-slice) (hull-pieces %0 deep)) solids)))
	(list (bound-bake all 3) (map (const first) pieces) (map (const second) pieces)))

(defun hull-boxes (boxes)
	; (hull-boxes ((mid half [turn]) ...)) -> (shape shapes planes)
	;what a hull is, as (hull-bake) gives it, of boxes, each its middle,
	;half its size and its turn, square to the axes if none: nothing to work
	;out, so a thing that is only boxes, a building, is a (Hull) of them
	(defq shapes (list) planes (list) lo :nil hi :nil)
	(each (lambda ((mid half &optional turn))
			(bind '(x y z) (quat-axes (ifn turn (const (quat-unity)))))
			(defq out (nums-add (nums-add (nums-abs (nums-scale x (first half))) (nums-abs (nums-scale y (second half)))) (nums-abs (nums-scale z (third half))))
				ways (list x y z (nums-scale x +double_-1) (nums-scale y +double_-1) (nums-scale z +double_-1)) a (nums-sub mid out) b (nums-add mid out))
			(push shapes (list mid turn (cat '(:box) (map (const identity) half))))
			(push planes (push (unzip (apply (const cat) ways) 3) (nums-add (apply (const doubles) (map (# (nums-dot %0 mid)) ways)) (cat half half))))
			(setq lo (if lo (nums-min lo a) a) hi (if hi (nums-max hi b) b)))
		boxes)
	(list (list (nums-scale (nums-add lo hi) +double_1/2) :nil (cat '(:box) (map (const identity) (nums-scale (nums-sub hi lo) +double_1/2)))) shapes planes))

(defclass Hull (solids &optional deep baked) :nil
	; (Hull solids [deep baked]) -> hull
	;a mesh as what may be met, of its closed solids, (mesh-solids): the
	;bound of each and its planes, and the bound of them all, in the
	;mesh's own space, hollows no deeper than deep filled, +hull_fill of
	;its size if not said; or of what (hull-bake) gave of them, baked, when
	;they are not looked at
	(bind '(shape shapes planes) (ifn baked (hull-bake solids deep)))
	(defq world (Nest))
	(each (# (. world :put (first (defq span (shape-span +hull_none :nil %0))) (second span))) shapes)
	(def this :shape shape :shapes shapes :world world :planes planes)

	(defmethod :shape ()
		; (. hull :shape) -> (centre turn bound)
		;the one bound of all of it, (bound-bake)
		(get :shape this))

	(defmethod :shapes ()
		; (. hull :shapes) -> ((centre turn bound) ...)
		;the bound of each of its solids, as a world's (:fix) takes a shape,
		;for what is loose there to meet
		(get :shapes this))

	(defmethod :meet (from way)
		; (. hull :meet from way) -> :nil | t
		;how far of its way, 0 to 1, a line from a place first meets a solid
		;of the mesh, in the mesh's own space
		(defq planes (get :planes this) rows (. (get :world this) :rows) row 0 best :nil far +double_1)
		(while (setq row (nest-met rows row from way far))
			(if (defq t (planes-meet (elem-get planes (nest-leaf rows row)) from way)) (if (or (not best) (< t best)) (setq best t far t)))
			(++ row))
		best)

	(defmethod :near (at r)
		; (. hull :near at r) -> :nil | (depth out)
		;how far in r of a solid of the mesh a place is, of the one it is
		;most in, and the way out, square to the face it is nearest
		(defq planes (get :planes this) most +double_0 out :nil rows (. (get :world this) :rows) row 0 reach (* r +hull_corner) about (doubles reach reach reach) lo (nums-sub at about) hi (nums-add at about))
		(while (setq row (nest-touch rows row lo hi))
			(defq p (elem-get planes (nest-leaf rows row)) off (planes-off p at) far (reduce max off))
			(when (> (- r far) most)
				(defq k (find far off))
				(setq most (- r far) out (doubles (elem-get (first p) k) (elem-get (second p) k) (elem-get (third p) k))))
			(++ row))
		(if out (list most out)))
	)

(defclass Hulls () :nil
	; (Hulls) -> hulls
	;a world of hulls, none in it yet
	(def this :world (Nest) :hulls (list) :places (list) :shapes (list))

	(defmethod :shape ()
		; (. hulls :shape) -> (centre :nil bound)
		;the one bound of all that is in it now, square to its axes
		(bind '(lo hi) (ifn (. (get :world this) :box) (const `'(,+hull_none ,+hull_none))))
		(list (nums-scale (nums-add lo hi) +double_1/2) :nil
			(cat '(:box) (map (const identity) (nums-scale (nums-sub hi lo) +double_1/2)))))

	(defmethod :round ()
		; (. hulls :round) -> (centre :nil bound)
		;the one bound of all that is in it however it is turned about its z
		(defq far +double_0)
		(bind '(& & bound) (defq shape (. this :shape)))
		(each (lambda (id)
				(bind '(mid fit (kind hx &optional hy hz) &ignore) (elem-get (get :shapes this) id))
				(bind '(at turn &ignore) (elem-get (get :places this) id))
				(defq centre (nums-add at (quat-vec3-rot turn mid)) turn (if fit (quat-mul turn fit) turn))
				(if (eql kind :sphere)
					(setq far (max far (+ hx (vec-length (slice centre 0 2)))))
					(each (lambda ((x y z))
							(defq at (nums-add centre (quat-vec3-rot turn (doubles (* hx (n2d x)) (* hy (n2d y)) (* hz (n2d z))))))
							(setq far (max far (vec-length (slice at 0 2)))))
						'((-1 -1 -1) (1 -1 -1) (-1 1 -1) (1 1 -1) (-1 -1 1) (1 -1 1) (-1 1 1) (1 1 1)))))
			(. (get :world this) :ids))
		(list (doubles +double_0 +double_0 (third (first shape))) :nil (list :box far far (last bound))))

	(defmethod :put (hull model &optional round)
		; (. hulls :put hull model [round]) -> id
		;a hull, or other hulls, in the world, placed as its mesh is drawn, by
		;its matrix, turned and moved, not sized. round, hulls that turn about
		;their z, along this one's: bounded however they are turned, so to
		;place them turned on moves no bound
		(defq shape (if round (. hull :round) (. hull :shape)))
		(defq id (. (get :world this) :put +hull_none +hull_none))
		(each (# (while (<= (length %0) id) (push %0 :nil))) (list (get :hulls this) (get :places this) (get :shapes this)))
		(elem-set (get :hulls this) id hull)
		(elem-set (get :shapes this) id (if round (cat shape (list :round)) shape))
		(. this :place id model)
		id)

	(defmethod :place (id model)
		; (. hulls :place id model) -> hulls
		;a hull moved to where its mesh is drawn now
		(defq ways (map (const (lambda (i) (doubles (elem-get model i) (elem-get model (+ i 4)) (elem-get model (+ i 8))))) '(0 1 2 3)))
		(bind '(x y z at) ways)
		(defq turn (quat-axes-turn x y z) was (elem-get (get :places this) id))
		(elem-set (get :places this) id (list at turn (quat-conj turn)))
		(unless (and (. this :round? id) was (eql (first was) at)) (. this :bound id))
		this)

	(defmethod :round? (id)
		; (. hulls :round? id) -> :t | :nil
		;is one bounded however it is turned
		(= (length (elem-get (get :shapes this) id)) 4))

	(defmethod :bound (id)
		; (. hulls :bound id)
		;the box round one where it is
		(bind '(at turn &ignore) (elem-get (get :places this) id))
		(bind '(lo hi) (shape-span at (if (. this :round? id) :nil turn) (elem-get (get :shapes this) id)))
		(. (get :world this) :move id lo hi))

	(defmethod :refit (id)
		; (. hulls :refit id) -> hulls
		;hulls in this one bounded again, by what is in them now
		(defq hull (elem-get (get :hulls this) id))
		(elem-set (get :shapes this) id (if (. this :round? id) (cat (. hull :round) (list :round)) (. hull :shape)))
		(. this :bound id)
		this)

	(defmethod :frame (id)
		; (. hulls :frame id) -> (at turn)
		;where a hull is and how it is turned
		(most (elem-get (get :places this) id)))

	(defmethod :drop (id)
		; (. hulls :drop id) -> hulls
		;a hull let go of
		(. (get :world this) :drop id)
		(elem-set (get :hulls this) id :nil)
		(elem-set (get :places this) id :nil)
		this)

	(defmethod :meet (from way)
		; (. hulls :meet from way) -> :nil | (t id ...)
		;how far of its way, 0 to 1, a line from a place first meets a hull,
		;and which, its path: exact, however far it goes and however thin what
		;it meets
		(defq rows (. (get :world this) :rows) row 0 best :nil far +double_1)
		(while (setq row (nest-met rows row from way far))
			(defq id (nest-leaf rows row))
			(bind '(at & back) (elem-get (get :places this) id))
			(when (defq got (. (elem-get (get :hulls this) id) :meet (quat-vec3-rot back (nums-sub from at)) (quat-vec3-rot back way)))
				(defq t (if (list? got) (first got) got))
				;of two met at once the one put there first
				(if (or (not best) (< t far) (and (= t far) (< id (second best)))) (setq far t best (cat (list t id) (if (list? got) (rest got) '())))))
			(++ row))
		best)

	(defmethod :near (place r)
		; (. hulls :near place r) -> :nil | (depth out id ...)
		;how far in r of a hull a place is, of the one it is most in, the way
		;out of it, and which, its path
		(defq rows (. (get :world this) :rows) row 0 best :nil reach (* r +hull_corner) about (doubles reach reach reach) lo (nums-sub place about) hi (nums-add place about))
		(while (setq row (nest-touch rows row lo hi))
			(defq id (nest-leaf rows row))
			(bind '(at turn back) (elem-get (get :places this) id))
			(when (defq got (. (elem-get (get :hulls this) id) :near (quat-vec3-rot back (nums-sub place at)) r))
				(if (or (not best) (> (first got) (first best)) (and (= (first got) (first best)) (< id (third best))))
					(setq best (cat (list (first got) (quat-vec3-rot turn (second got)) id) (slice got 2 -1)))))
			(++ row))
		best)
	)

;module
(export-symbols '(mesh-solids hull-pieces hull-bake hull-boxes))
(export-classes '(Hull Hulls))
(env-pop)
