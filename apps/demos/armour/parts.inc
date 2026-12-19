;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, a building as a tree of parts, built from its smallest, its
; leaves, what all of it ends as when it is blasted: the brick round each
; opening, a window's frame and glass, a door, a lintel, a sill, a length
; of pipe, string course, cornice or parapet, a sign, an awning, a step,
; a piece of a floor's slab. Each a closed box of its own mesh, marked as
; a whole building marks it. They make its sections, each storey of each bay of
; its walls, (city-live), and each bay square of its floors, the faces
; where two leaves meet left out; the sections its storeys, and they the
; building, so at each the faces between its parts are left out. A part's
; mesh is all of its parts' but those faces, so when it breaks into them
; nothing of it is lost: a face it had, one of its parts has.
;
; A node, a leaf or a part of parts: (name verts hidden lo hi parts), its
; vertices, how many faces of its parts it left out, its box from lo to
; hi, and its parts, none for a leaf.
;
; Of buildings.inc's module, and imported by it, as it makes the
; leaves of the same pieces and marks as the buildings.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a vertex of a mesh: x y z 1, its normal, its marks, kind u v id, and
;where it is let go, 2 nowhere; a face, two triangles, of 6 vertices; how
;near two faces are to meet, and how near a face's normal is to an axis;
;a slab's pieces either way
;how deep behind a detail's face a leaf of it is, a sheet, and how long
;a piece of one may be where no line cuts it; the side of a
;square of a plane faces are filed under to meet, and how many squares
;there may be either way of 0
(defq +parts_vert 12 +parts_quad 72 +parts_near (n2d 0.002) +parts_axis (n2d 0.99) +slab_pieces 2
	+parts_far (n2d 1000000000) +parts_mm (n2d 1000) +sheet_thick (n2d 0.05) +sheet_most (n2d 4)
	+meet_cell +double_2 +meet_half 8192 +meet_span 16384 +top_near (n2d 0.05))

;the library of leaves, each leaf a shape of it and an instance
(import "./leaves.inc")

(defun parts-bounds (v)
	; (parts-bounds v) -> (lo hi)
	;the box round a mesh's vertices
	(defq lo (doubles +parts_far +parts_far +parts_far) hi (doubles (neg +parts_far) (neg +parts_far) (neg +parts_far))
		i 0 n (length v))
	(while (< i n)
		(times 3
			(defq x (elem-get v (+ i (!))))
			(if (< x (elem-get lo (!))) (elem-set lo (!) x))
			(if (> x (elem-get hi (!))) (elem-set hi (!) x)))
		(setq i (+ i +parts_vert)))
	(list lo hi))

(defun parts-face (v q)
	; (parts-face v q) -> :nil | (plane sign a0 a1 b0 b1 axis at)
	;the face at q of a mesh, if it is square to an axis: which axis and
	;where on it, to the mm, as a number, which way it faces, 1 or 0, its
	;box across the other two, and the axis and where on it
	(defq nx (elem-get v (+ q 4)) ny (elem-get v (+ q 5)) nz (elem-get v (+ q 6))
		axis (cond ((> (abs nx) +parts_axis) 0) ((> (abs ny) +parts_axis) 1) ((> (abs nz) +parts_axis) 2)))
	(when axis
		(defq ua (if (= axis 0) 1 0) ub (if (= axis 2) 1 2)
			a0 +parts_far a1 (neg +parts_far) b0 +parts_far b1 (neg +parts_far))
		(each (lambda (at)
				(defq a (elem-get v (+ q at ua)) b (elem-get v (+ q at ub)))
				(setq a0 (min a0 a) a1 (max a1 a) b0 (min b0 b) b1 (max b1 b)))
			'(0 12 24 60))
		(list (+ (* (n2i (floor (+ (* (elem-get v (+ q axis)) +parts_mm) +double_1/2))) 3) axis)
			(if (> (elem-get v (+ q 4 axis)) +double_0) 1 0) a0 a1 b0 b1 axis (elem-get v (+ q axis)))))

(defun parts-proof (v key inst)
	; (parts-proof v key inst)
	;a leaf's vertices against its instance of the library, the most any
	;field of any vertex is off kept, *leaf_proof* (count most)
	(defq w (leaf-expand key inst) most (second *leaf_proof*))
	(if (/= (length w) (length v))
		(setq most (const (n2d 1000000)))
		(each (# (setq most (max most (abs (- %0 %1))))) v w))
	(setq *leaf_proof* (list (inc (first *leaf_proof*)) most)))

(defun parts-leaf (name s &optional key inst)
	; (parts-leaf name s [key inst]) -> node
	;a leaf of what was put in the solid s, its vertices let go nowhere,
	;and its shape of the library and its instance
	(defq v (solid-verts s) i 11 n (length v))
	(while (< i n) (elem-set v i +double_2) (setq i (+ i +parts_vert)))
	(bind '(lo hi) (parts-bounds v))
	(defq fs (list) q 0 n (length v))
	(while (< q n) (push fs (parts-face v q)) (setq q (+ q +parts_quad)))
	(and key *leaf_proof* (parts-proof v key inst))
	(list name v 0 lo hi '() fs (if key (list key inst))))

(defun parts-face-turn (fc)
	; (parts-face-turn fc) -> quaternion
	;the turn of a wall's face, (face-of): along it, up, and out
	(bind '(& & tx tz nx nz &ignore) fc)
	(quat-axes-turn (doubles tx +double_0 tz) (const (doubles +double_0 +double_1 +double_0)) (doubles nx +double_0 nz)))

(defun parts-box-made (name x0 y0 z0 x1 y1 z1 kind id)
	; (parts-box-made name x0 y0 z0 x1 y1 z1 kind id) -> node
	;a leaf of a box, closed, as (trim-box) makes it
	(defq s (solid-make) hook *leaf_box* face *leaf_face* cut *live_cut*)
	(setq *leaf_box* :nil *leaf_face* :nil *live_cut* :nil)
	(trim-box s x0 y0 z0 x1 y1 z1 kind id :t)
	(setq *leaf_box* hook *leaf_face* face *live_cut* cut)
	(defq lo (doubles x0 y0 z0))
	(parts-leaf name s "box" (leaf-inst lo (quat-unity) (doubles (- x1 x0) (- y1 y0) (- z1 z0)) kind id lo
		+double_0 +double_0 +double_0 +double_0)))

(defun parts-box-gather ()
	; (parts-box-gather) -> nums
	;where each field of a box leaf's vertices is in (x0 y0 z0 x1 y1 z1 kind
	;id 0 1 -1 2), as (splice) gathers them: found of one made of numbers
	;all different, so it is as (trim-box) has it, whatever that does
	(defq from (const (doubles (n2d 11) (n2d 12) (n2d 13) (n2d 14) (n2d 15) (n2d 16) (n2d 17) (n2d 18) +double_0 +double_1 +double_-1 +double_2))
		v (second (apply (const parts-box-made) (cat '(:slab) (map! (const identity) (list from) 0 8)))) out (nums))
	(each (lambda (x)
			(defq i (some (# (if (= %0 x) (!))) from))
			(push out i (inc i) 0 0)) v)
	out)

(defun parts-box-leaf (name x0 y0 z0 x1 y1 z1 kind id)
	; (parts-box-leaf name x0 y0 z0 x1 y1 z1 kind id) -> node
	;as (parts-box-made), its vertices gathered in one go,
	;(parts-box-gather), and its faces, (parts-face), known from its box, a
	;tower being some 37,000 of them; one no size one way, or the other
	;way round, made as any other
	(cond
		((and (< x0 x1) (< y0 y1) (< z0 z1) (not *leaf_proof*))
			(unless *parts_box* (setq *parts_box* (parts-box-gather)))
			(defq lo (doubles x0 y0 z0) at (# (+ (* (n2i (floor (+ (* %0 +parts_mm) +double_1/2))) 3) %1)))
			(list name (splice (doubles x0 y0 z0 x1 y1 z1 kind id +double_0 +double_1 +double_-1 +double_2) (doubles) *parts_box*)
				0 lo (doubles x1 y1 z1) '()
				(list (list (at y1 1) 1 x0 x1 z0 z1 1 y1) (list (at y0 1) 0 x0 x1 z0 z1 1 y0)
					(list (at x1 0) 1 y0 y1 z0 z1 0 x1) (list (at x0 0) 0 y0 y1 z0 z1 0 x0)
					(list (at z1 2) 1 x0 x1 y0 y1 2 z1) (list (at z0 2) 0 x0 x1 y0 y1 2 z0))
				(list "box" (leaf-inst lo (quat-unity) (doubles (- x1 x0) (- y1 y0) (- z1 z0)) kind id lo
					+double_0 +double_0 +double_0 +double_0))))
		((parts-box-made name x0 y0 z0 x1 y1 z1 kind id))))

(defun parts-spans (a b lines)
	; (parts-spans a b lines) -> ((a0 a1) ...)
	;from a to b, cut at those of the lines, in order, within it
	(defq out (list) at a)
	(each (lambda (l)
			(when (< (+ at +cut_near) l (- b +cut_near))
				(push out (list at l))
				(setq at l)))
		lines)
	(push out (list at b)))

(defun parts-detail (x0 y0 z0 x1 y1 z1 kind id under)
	; (parts-detail x0 y0 z0 x1 y1 z1 kind id under)
	;*leaf_box*, a detail's box as a tree is made: cut at the lines of the
	;bays and storeys, each piece a leaf of the section its middle is on,
	;(live-part). Its names are only these: it is called from deep in the
	;functions that make the details
	(bind '((xs ys zs) frame sections) *parts_making*)
	(each (lambda ((a0 a1))
			(each (lambda ((b0 b1))
					(each (lambda ((c0 c1))
							(bind '(which c) (live-part (doubles (* (+ a0 a1) +double_1/2) (* (+ b0 b1) +double_1/2) (* (+ c0 c1) +double_1/2)) frame))
							(push (elem-get (elem-get sections which) c) (parts-box-leaf (n2i kind) a0 b0 c0 a1 b1 c1 kind id)))
						(parts-spans z0 z1 zs)))
				(parts-spans y0 y1 ys)))
		(parts-spans x0 x1 xs)))

(defun parts-sheet-leaf (ps n plane kind id)
	; (parts-sheet-leaf ps n plane kind id) -> node
	;a leaf of a face, a sheet +sheet_thick deep behind it, closed: its
	;face, its back the other way round, and a side at each edge, facing
	;out, marked as a box's are in the plane its way is nearest
	(defq s (solid-make) back (nums-scale n (neg +sheet_thick)) bs (map (# (nums-add %0 back)) ps)
		hook *leaf_face* cut *live_cut*)
	(setq *leaf_face* :nil *live_cut* :nil)
	(trim-face s ps n plane kind id)
	(trim-face s (reverse bs) (nums-scale n +double_-1) plane kind id)
	(each (lambda (p q bp bq)
			(defq e (nums-sub q p))
			(when (> (vec-length e) +cut_tiny)
				(defq sn (vec-norm (vec-cross-3d n e)) ax (map abs sn))
				(trim-face s (list q p bp bq) sn
					(cond ((>= (second ax) (max (first ax) (third ax))) 0) ((>= (first ax) (third ax)) 1) (2)) kind id)))
		ps (cat (slice ps 1 -1) (list (first ps))) bs (cat (slice bs 1 -1) (list (first bs))))
	(setq *leaf_face* hook *live_cut* cut)
	(bind '(lo hi) (parts-bounds (solid-verts s)))
	(parts-leaf (n2i kind) s (leaf-sheet (solid-verts s) lo hi)
		(leaf-inst lo (quat-unity) (nums-sub hi lo) kind id lo +double_0 +double_0 +double_0 +double_0)))

(defun parts-sheet-cuts (p e r f cuts)
	; (parts-sheet-cuts p e r f cuts) -> :nil | (0 ... 1)
	;where a sheet is cut across, as shares of its two edges from p along e
	;and from r along f: at the lines of the bays and storeys that e is
	;along, if f is along the same span; else into even pieces no longer
	;than +sheet_most, a roof's slope, a gable; :nil if not cut
	(cond
		((and (defq lines (cut-along p e cuts))
				(defq a (some (# (if (> (abs %0) +cut_tiny) (!))) e))
				(<= (abs (- (elem-get r a) (elem-get p a))) +cut_tiny)
				(<= (abs (- (elem-get f a) (elem-get e a))) +cut_tiny))
			lines)
		((> (defq n (n2i (ceil (/ (max (vec-length e) (vec-length f)) +sheet_most)))) 1)
			(defq out (list) i -1)
			(while (<= (setq i (inc i)) n) (push out (/ (n2d i) (n2d n))))
			out)))

(defun parts-sheet (ps n plane kind id)
	; (parts-sheet ps n plane kind id)
	;*leaf_face*, a detail's face of no box as a tree is made, a railing, a
	;shed's roof and its gable ends: cut at the lines of the bays and
	;storeys where it is square to them, else into even pieces, each piece
	;a leaf of the section its middle is on, (live-part), a sheet
	;+sheet_thick deep behind it, closed, its face as the building has it.
	;A face not square, half a gable, is cut by shares of its edges
	(bind '(cuts frame sections) *parts_making*)
	(bind '(p0 p1 p2 p3) ps)
	(defq e1 (nums-sub p1 p0) e2 (nums-sub p3 p0) e3 (nums-sub p2 p3) e4 (nums-sub p2 p1) whole (list +double_0 +double_1)
		square (< (vec-dist (nums-add p1 e2) p2) +cut_square)
		ss (ifn (parts-sheet-cuts p0 e1 p3 e3 cuts) whole) ts (ifn (parts-sheet-cuts p0 e2 p1 e4 cuts) whole)
		at (if square
			(lambda (a b) (nums-add p0 (nums-add (nums-scale e1 a) (nums-scale e2 b))))
			(lambda (a b)
				(defq lo (nums-add p0 (nums-scale e1 a)))
				(nums-add lo (nums-scale (nums-sub (nums-add p3 (nums-scale e3 a)) lo) b)))))
	(each! (lambda (b0 b1)
			(each! (lambda (a0 a1)
					(defq q (if (and (eql ss whole) (eql ts whole)) ps (list (at a0 b0) (at a1 b0) (at a1 b1) (at a0 b1))))
					(bind '(which c) (live-part (nums-scale (reduce nums-add q) +double_1/4) frame))
					(push (elem-get (elem-get sections which) c) (parts-sheet-leaf q n plane kind id)))
				(list ss (slice ss 1 -1))))
		(list ts (slice ts 1 -1))))

(defun parts-turned (mid dims turn kind off id)
	; (parts-turned mid dims turn kind off id) -> node
	;a leaf of a box turned, a sign or an awning, marked across and up each
	;face from off as box_vertex.shader marks a part, so it looks the same
	(defq s (solid-make) h +double_1/2
		x (const (doubles +double_1 +double_0 +double_0)) y (const (doubles +double_0 +double_1 +double_0))
		z (const (doubles +double_0 +double_0 +double_1))
		corners (list (doubles +double_0 +double_0) (doubles +double_1 +double_0) (doubles +double_1 +double_1) (doubles +double_0 +double_1)))
	(each (lambda ((n u v))
			(defq wn (quat-vec3-rot turn n))
			(city-quad s
				(map (lambda ((a b))
						(nums-add mid (quat-vec3-rot turn (nums-mul dims
							(nums-add (nums-scale n h) (nums-add (nums-scale u (- a h)) (nums-scale v (- b h))))))))
					corners)
				(list wn wn wn wn)
				(map (lambda ((a b))
						(doubles kind (+ (first off) (* a (vec-dot dims u))) (+ (second off) (* b (vec-dot dims v))) id +double_2))
					corners)
				wn))
		(list (list z x y) (list (nums-scale z +double_-1) x y) (list x z y) (list (nums-scale x +double_-1) z y)
			(list y x z) (list (nums-scale y +double_-1) x z)))
	(parts-leaf (if (< kind +kind_canvas) :sign :awning) s "turned"
		(leaf-inst (nums-sub mid (quat-vec3-rot turn (nums-scale dims +double_1/2))) turn dims kind id
			(const (doubles +double_0 +double_0 +double_0)) (first off) (second off) +double_0 +double_0)))

(defun parts-walls (m frame cells sections)
	; (parts-walls m frame cells sections)
	;the leaves of each cell of a building's walls, (city-live): the wall
	;round its openings, in pieces as (facade) cuts it, each a box
	;as deep as its reveals, and in each opening its window, frame and
	;glass, or its door; a glass tower's cell its pane, flush, and its
	;half of the transom at each floor, as (facade) has them. A face's
	;walls stop short of its far corner by their depth, where the next
	;face's start, so no two are in each other
	(bind '(x0 z0 x1 z1 y0 y1 kind id) m)
	(bind '(& & & & & & r & & & & & & & & offs perim) frame)
	(defq k (n2i kind) ir (neg r) all '(:front :back :left :right :top :bottom) inner '(:back :left :right :top :bottom)
		wall (case k (11 +wall_panel) (12 +wall_brick) (13 +wall_render) (14 +wall_clad) (:t +wall_ruin))
		frame_kind (if (= k 11) +kind_frame_dark +kind_frame_light)
		fcs (map (# (face-of %0)) (list (list x0 z1 x1 z1 +double_0 +double_1) (list x1 z1 x1 z0 +double_1 +double_0)
			(list x1 z0 x0 z0 +double_0 +double_-1) (list x0 z0 x0 z1 +double_-1 +double_0))))
	(each (lambda ((& part storey shop door & & at) leaves)
			;the system let breathe as a tree is made, a cell at a time
			(task-slice)
			(bind '(cs0 cy0 ci cj) at)
			(defq e (% (!) perim)
				fi (cond ((< e (second offs)) 0) ((< e (third offs)) 1) ((< e (elem-get offs 3)) 2) (3))
				fc (elem-get fcs fi) end (- (elem-get fc 6) r) cs1 (+ cs0 part) cy1 (+ cy0 storey) along cs0
				turn (parts-face-turn fc)
				piece (lambda (s0 s1 b0 b1)
					(setq s1 (min s1 end))
					(when (< (+ s0 +cut_near) s1)
						(defq s (solid-make))
						(f-part s fc s0 s1 b0 b1 ir +double_0 wall id all)
						(push leaves (parts-leaf :brick s "face all"
							(leaf-inst (fp fc s0 b0 ir) turn (doubles (- s1 s0) (- b1 b0) r) wall id (doubles s0 b0 ir)
								+double_0 +double_0 +double_0 +double_0)))))
				in (lambda (name a0 a1 b0 b1 deep side front)
					(defq s (solid-make) o (+ ir deep))
					(f-part s fc a0 a1 b0 b1 ir o side id inner)
					(f-pane s fc a0 a1 b0 b1 o front ci cj id)
					(push leaves (parts-leaf name s (cat "open " (str (n2i front)))
						(leaf-inst (fp fc a0 b0 ir) turn (doubles (- a1 a0) (- b1 b0) deep) side id (doubles a0 b0 ir)
							+double_0 +double_0 ci cj))))
				band (lambda (b0 b1)
					(defq s (solid-make) s1 (min cs1 end))
					(f-part s fc cs0 s1 b0 b1 ir +transom_out +kind_metal id all)
					(push leaves (parts-leaf :band s "face all"
						(leaf-inst (fp fc cs0 b0 ir) turn (doubles (- s1 cs0) (- b1 b0) (+ r +transom_out)) +kind_metal id
							(doubles cs0 b0 ir) +double_0 +double_0 +double_0 +double_0)))))
			(cond
				((= k 10)
					;a glass tower: its pane, flush, and its half of the transom
					;at the floor below and above it, but at its foot and its top
					(defq g0 (if (> cy0 (+ y0 +cut_near)) (+ cy0 +transom) cy0) g1 (if (< cy1 (- y1 +cut_near)) (- cy1 +transom) cy1))
					(if (> g0 cy0) (band cy0 g0))
					(if (< g1 cy1) (band g1 cy1))
					(in :window cs0 (min cs1 end) g0 g1 r +kind_metal +pane_plain))
				(:t (each (lambda ((a0 a1 b0 b1 back bars))
					(if (> a0 along) (piece along a0 cy0 cy1))
					(if (> b0 cy0) (piece a0 a1 cy0 b0))
					(if (< b1 cy1) (piece a0 a1 b1 cy1))
					(case back
						(:glass (in :window a0 a1 b0 b1 +frame_d frame_kind
							(case bars (:sash +pane_sash) (:mullion +pane_mullion) (:t +pane_plain))))
						(:door (in :door a0 a1 b0 b1 +leaf +kind_door +kind_door))
						(:t (in :blank a0 a1 b0 b1 +leaf (if (eql back :shutter) +kind_metal +kind_dark) (if (eql back :shutter) +kind_metal +kind_dark))))
					(setq along a1))
					(cell-openings k cs0 cs1 cy0 cy1 shop door))
				(if (< along cs1) (piece along cs1 cy0 cy1)))))
		cells (first sections)))

(defun parts-floors (m frame slabs sections)
	; (parts-floors m frame slabs sections)
	;the leaves of each bay square of a building's floors, (city-live): its
	;slab in pieces, +slab_pieces either way, the top floor's its roof
	(bind '(& & & & & & & & & ni nj floors &ignore) frame)
	(defq id (elem-get m 7) roof (* ni nj (dec floors)))
	(each (lambda ((mid dims &) leaves)
			(task-slice)
			(defq kind (if (>= (!) roof) +kind_roof +kind_trim)
				wx (/ (first dims) (n2d +slab_pieces)) wz (/ (third dims) (n2d +slab_pieces))
				lx (- (first mid) (* (first dims) +double_1/2)) lz (- (third mid) (* (third dims) +double_1/2))
				ly (- (second mid) (* (second dims) +double_1/2)) hy (+ ly (second dims)))
			(times +slab_pieces
				(defq a (!))
				(times +slab_pieces
					(defq b (!))
					(push leaves (parts-box-leaf :slab (+ lx (* (n2d a) wx)) ly (+ lz (* (n2d b) wz))
						(+ lx (* (n2d (inc a)) wx)) hy (+ lz (* (n2d (inc b)) wz)) kind id)))))
		slabs (second sections)))

(defun parts-cell (plane sign ca cb)
	; (parts-cell plane sign ca cb) -> num
	;the key of a square of a plane, +meet_cell a side, of faces facing
	;one way
	(+ (* (+ (* (+ (* plane 2) sign) +meet_span) ca +meet_half) +meet_span) cb +meet_half))

(defun parts-meet (parts)
	; (parts-meet parts) -> (nums ...)
	;of each of some parts, each of its faces, which other part hides it,
	;meeting it with a face facing it as big or more, -1 if none: faces
	;square to an axis, (parts-face). Each is filed in its plane
	;under each square it reaches, facing its way; one is hidden by one
	;facing back filed under the square of its middle, which it must cover
	(defq outs (map (# (elem-get %0 6)) parts)
		cells (Fmap (max 101 (/ (reduce + (map (const length) outs) 0) 2))))
	(each (lambda (fs)
			(defq part (!))
			(task-slice)
			(each (lambda (f)
					(when f
						(bind '(plane sign a0 a1 b0 b1 &ignore) f)
						(defq ca (n2i (floor (/ a0 +meet_cell))) ca1 (n2i (floor (/ a1 +meet_cell)))
							cb0 (n2i (floor (/ b0 +meet_cell))) cb1 (n2i (floor (/ b1 +meet_cell))) got (list part a0 a1 b0 b1))
						(while (<= ca ca1)
							(defq cb cb0)
							(while (<= cb cb1)
								(defq key (parts-cell plane sign ca cb))
								(if (defq l (. cells :find key)) (push l got) (. cells :insert key (list got)))
								(setq cb (inc cb)))
							(setq ca (inc ca)))))
				fs))
		outs)
	(map (lambda (fs)
			(defq part (!))
			(task-slice)
			(apply (const nums) (map (lambda (f)
					(cond
						((not f) -1)
						(:t (bind '(plane sign a0 a1 b0 b1 &ignore) f)
							(defq l (. cells :find (parts-cell plane (- 1 sign)
								(n2i (floor (/ (* (+ a0 a1) +double_1/2) +meet_cell))) (n2i (floor (/ (* (+ b0 b1) +double_1/2) +meet_cell))))))
							(ifn (and l (some (lambda ((p c0 c1 d0 d1))
									(and (/= p part)
										(<= c0 (+ a0 +parts_near)) (>= c1 (- a1 +parts_near))
										(<= d0 (+ b0 +parts_near)) (>= d1 (- b1 +parts_near))
										p))
								l)) -1))))
				fs)))
		outs))

(defun parts-node (name parts &optional bys)
	; (parts-node name parts [bys]) -> node
	;a section of its leaves: its box round them all, and of each which
	;other hides each of its faces, (parts-meet), unless known
	(setd bys (parts-meet parts))
	(defq lo (doubles +parts_far +parts_far +parts_far) hi (doubles (neg +parts_far) (neg +parts_far) (neg +parts_far)))
	(each (lambda ((& & & a b &ignore)) (setq lo (nums-min lo a) hi (nums-max hi b))) parts)
	(list name '() 0 lo hi parts '() bys))

(defun parts-whole (name parts)
	; (parts-whole name parts) -> node
	;a storey of its sections, a mass of its storeys, a building of its
	;masses: only what it is made of
	(list name '() 0 :nil :nil parts))

(defun parts-floor (leaves)
	; (parts-floor leaves) -> node
	;a bay square of a floor's section: one of only its slab's pieces is as
	;every other of its mass, which of them hides which worked out the
	;once, slab_bys, reset a mass
	(cond
		((and (= (length leaves) (const (* +slab_pieces +slab_pieces))) (every (# (eql (first %0) :slab)) leaves))
			(unless slab_bys (setq slab_bys (parts-meet leaves)))
			(parts-node :floor leaves slab_bys))
		((parts-node :floor leaves))))

(defun parts-building (plan ms)
	; (parts-building plan ms) -> (node loose)
	;a building, its masses ms, as its tree: each mass its storeys, each
	;storey its sections, its walls' cells and its floor's bay squares,
	;each section its leaves. Loose, how many faces of its details were
	;not of a box, so of no leaf
	(defq loose 0 masses (list))
	(each (lambda (m)
			(defq capped (some (# (if (= (elem-get %0 4) (elem-get m 5)) :t)) ms))
			(bind '(cuts frame) (live-frame m))
			(bind '(floors perim cells slabs ni nj) (city-live plan m))
			(defq sections (list (counted (* perim floors) (lambda (&) (list))) (counted (* ni nj floors) (lambda (&) (list))))
				awnings (list) s (solid-make))
			(parts-walls m frame cells sections)
			(parts-floors m frame slabs sections)
			;its details, each box a leaf, (parts-detail); a sign's and an
			;awning's turned, the face of any other loose
			(setq *plan_making* plan *far_mark* +double_2 *parts_making* (list cuts frame sections) *parts_loose* s
				*leaf_box* (const parts-detail) *leaf_face* (const parts-sheet) *live_cut* (list cuts (lambda (&) *parts_loose*) awnings frame :nil))
			(box-details s m capped)
			(wall-furniture s m capped)
			(setq *far_mark* +double_0 *parts_making* :nil *parts_loose* :nil *leaf_box* :nil *leaf_face* :nil *live_cut* :nil
				loose (+ loose (/ (length (solid-verts s)) +parts_vert)))
			(each (lambda ((fi i mid dims turn kind off))
					(defq c (+ (elem-get (elem-get frame 15) fi) i))
					(elem-set (first sections) c (cat (list (parts-turned mid dims turn kind off (elem-get m 7))) (elem-get (first sections) c))))
				awnings)
			;the sections, and each storey of them
			(defq storeys (list) slab_bys :nil)
			(times floors
				(defq j (!))
				(push storeys (parts-whole :storey
					(cat (map! (# (parts-node :wall %0)) (list (first sections)) (* j perim) (* (inc j) perim))
						(map! (# (parts-floor %0)) (list (second sections)) (* j ni nj) (* (inc j) ni nj))))))
			(push masses (parts-whole :mass storeys)))
		ms)
	(list (parts-whole :building masses) loose))

(defun parts-ids (plan b)
	; (parts-ids plan b) -> (id ...)
	;the buildings of block b, (+ bi (* bj +blocks)), by their numbers, in
	;the order their masses are first met
	(defq ids (list))
	(each (lambda (m)
			(defq id (elem-get m 7))
			(unless (some (# (= %0 id)) ids) (push ids id)))
		(city-masses plan (% b +blocks) (/ b +blocks)))
	ids)

(defun parts-tree (plan ms tree)
	; (parts-tree plan ms tree) -> (keys names sheets masses snames)
	;a building's tree, (parts-building), as it is made live, of the
	;library's leaves, leaves.inc: the keys of their shapes, each with the
	;faces of it no other leaf of its section hides, or whole; the names of
	;its leaves; the vertices of the whole shapes of its own, a sheet's;
	;its masses; and the names of its sections. Of each mass, (bufs hidden
	;secs slots lohi boxes lkeys lplaces): of each key the instances of its
	;sections' leaves, a section's together, and those of leaves none of
	;whose faces are seen; and its sections in the order of its wall cells,
	;storey by storey, then of its floors' bay squares, +parts_sec numbers
	;each, its name + 1, 0 where there is none, where its slots start in
	;slots and how many numbers, and its leaves, the first of the mass's
	;and how many, in order; its slots (key at count ...) of its leaves'
	;instances in the bufs; its box, lo then hi, six numbers each; of each
	;leaf its box, lo then hi, its key whole and name, key * +parts_names +
	;name, and where its instance is, (key + 1) * +parts_at + at, key -1 of
	;hidden. All flat, so read in one go, a section made as a list only
	;when it is wanted, (wreck-node)
	(defq keys (list) key_at (Fmap 101) names (list) name_at (Fmap 11) snames (list) sname_at (Fmap 11)
		key-of (lambda (k)
			(unless (defq i (. key_at :find k)) (. key_at :insert k (setq i (length keys))) (push keys k))
			i)
		name-of (lambda (k)
			(unless (defq i (. name_at :find k)) (. name_at :insert k (setq i (length names))) (push names k))
			i)
		sname-of (lambda (k)
			(unless (defq i (. sname_at :find k)) (. sname_at :insert k (setq i (length snames))) (push snames k))
			i))
	(defq masses (map (lambda (m node)
			(bind '(floors perim & & ni nj) (city-live plan m))
			(defq n (* ni nj) walls (* perim floors) total (+ walls (* n floors)) bufs (list) hidden (list) boxes (list)
				secs (fill (nums) (* total +parts_sec) 0) sl (nums) lohi (fill (doubles) (* total 6) +double_0)
				lkeys (nums) lplaces (nums) count 0)
			(each (lambda (storey)
					(defq j (!))
					(each (lambda (sec)
							(defq c (!) groups (Fmap 11) order (list) first_leaf count places (list))
							(each (lambda (leaf by)
									(bind '(base inst) (elem-get leaf 7))
									(defq mask 0)
									(each (# (if (< %0 0) (setq mask (logior mask (<< 1 (!)))))) by)
									(push boxes (elem-get leaf 3) (elem-get leaf 4))
									(push lkeys (+ (* (key-of base) +parts_names) (name-of (first leaf))))
									(setq count (inc count))
									(cond
										((= mask 0)
											(push places (list -1 (length hidden)))
											(push hidden inst))
										(:t (defq k (key-of base))
											(unless (defq g (. groups :find k)) (push order k) (. groups :insert k (setq g (list))))
											(push places (list k (length g)))
											(push g (leaf-hide inst mask)))))
								(elem-get sec 5) (elem-get sec 7))
							;its leaves' instances in their keys' buffers, a run each
							(defq slots (nums) starts (Fmap 11))
							(each (lambda (k)
									(while (<= (length bufs) k) (push bufs (list)))
									(defq b (elem-get bufs k) g (. groups :find k))
									(. starts :insert k (length b))
									(push slots k (length b) (length g))
									(each (# (push b %0)) g))
								order)
							(each (lambda ((k j))
									(push lplaces (if (< k 0) j (+ (* (inc k) +parts_at) (. starts :find k) j))))
								places)
							(defq p (if (< c perim) (+ (* j perim) c) (+ walls (* j n) (- c perim))) b (* p +parts_sec))
							(elem-set secs b (inc (sname-of (first sec))))
							(elem-set secs (+ b 1) (length sl))
							(elem-set secs (+ b 2) (length slots))
							(elem-set secs (+ b 3) first_leaf)
							(elem-set secs (+ b 4) (- count first_leaf))
							(each (# (push sl %0)) slots)
							(each (# (elem-set lohi (+ (* p 6) (!)) %0)) (cat (elem-get sec 3) (elem-get sec 4))))
						(elem-get storey 5)))
				(elem-get node 5))
			(list (map (# (nums-convert (if (nempty? %0) (apply (const cat) %0) (doubles)) (floats))) bufs)
				(nums-convert (if (nempty? hidden) (apply (const cat) hidden) (doubles)) (floats)) secs sl lohi
				(nums-convert (if (nempty? boxes) (apply (const cat) boxes) (doubles)) (floats)) lkeys lplaces))
		ms (elem-get tree 5)))
	(list keys names (map (# (list %0 (nums-convert (leaf-shape %0) (floats))))
		(filter (# (starts-with "sheet" %0)) keys)) masses snames))

(defun parts-tree-str (plan ms tree)
	; (parts-tree-str plan ms tree) -> str
	;a building's tree as it is made live, (parts-tree), to send
	(defq s (string-stream (cat "")))
	(tree-save s (parts-tree plan ms tree) :nil :t)
	(str s))

(defun parts-inner (ms)
	; (parts-inner ms) -> ((x0 x1 y0 y1 z0 z1) ...)
	;the insides of a building's masses, deeper than their walls, their
	;reveals, so a face whose front is in one is the inside of a wall, a
	;floor or a ceiling, never seen from outside; a ruin's none, open to
	;the sky
	(map (lambda ((x0 z0 x1 z1 y0 y1 k &ignore))
			(defq r (+ (case (n2i k) (12 +reveal_brick) (:t +reveal)) +top_near))
			(list (+ x0 r) (- x1 r) y0 (- y1 +top_near) (+ z0 r) (- z1 r)))
		(filter (# (/= (n2i (elem-get %0 6)) 15)) ms)))

(defun parts-seen? (boxes v q)
	; (parts-seen? boxes v q) -> :t | :nil
	;may the face at q of a mesh be seen from outside: its front, a little
	;off its middle, in none of the insides, (parts-inner)
	(defq x (+ (* (+ (elem-get v q) (elem-get v (+ q 12)) (elem-get v (+ q 24)) (elem-get v (+ q 60))) +double_1/4) (* (elem-get v (+ q 4)) +top_near))
		y (+ (* (+ (elem-get v (inc q)) (elem-get v (+ q 13)) (elem-get v (+ q 25)) (elem-get v (+ q 61))) +double_1/4) (* (elem-get v (+ q 5)) +top_near))
		z (+ (* (+ (elem-get v (+ q 2)) (elem-get v (+ q 14)) (elem-get v (+ q 26)) (elem-get v (+ q 62))) +double_1/4) (* (elem-get v (+ q 6)) +top_near)))
	(not (some (lambda ((x0 x1 y0 y1 z0 z1)) (and (< x0 x x1) (< y0 y y1) (< z0 z z1))) boxes)))

(defun parts-buried? (boxes sec)
	; (parts-buried? boxes sec) -> :t | :nil
	;is a section a bay square of floor, only its slab's pieces, so deep in
	;one of the insides, (parts-inner), that none of its faces may be seen,
	;nor hides one that may
	(bind '(name & & lo hi leaves &ignore) sec)
	(and (eql name :floor) (= (length leaves) (const (* +slab_pieces +slab_pieces))) (every (# (eql (first %0) :slab)) leaves)
		(progn
			(bind '(ax ay az) lo) (bind '(bx by bz) hi)
			(some (lambda ((x0 x1 y0 y1 z0 z1))
				(and (< (+ x0 +top_near) ax) (< (+ bx +top_near) x1) (< (+ y0 +top_near) ay) (< (+ by +top_near) y1)
					(< (+ z0 +top_near) az) (< (+ bz +top_near) z1))) boxes))))

(defun parts-leaves (tree ms)
	; (parts-leaves tree ms) -> (leaf ...)
	;the leaves of a building's tree, (parts-building), but those of its
	;floors buried in it, (parts-buried?), most of a tower's, so its leaves
	;drawn, (parts-kept), are looked for among the rest
	(defq boxes (parts-inner ms) out (list))
	(each (lambda (mass) (each (lambda (storey) (each (lambda (sec)
			(unless (parts-buried? boxes sec) (push out (elem-get sec 5))))
		(elem-get storey 5))) (elem-get mass 5))) (elem-get tree 5))
	(if (nempty? out) (apply (const cat) out) out))

(defun parts-kept (leaves ms)
	; (parts-kept leaves ms) -> (mask ...)
	;of each leaf of a building standing whole, which of its faces are
	;drawn, a bit each: those no other leaf's face hides, (parts-meet), and
	;that may be seen from outside, (parts-seen?)
	(defq boxes (parts-inner ms))
	(map (lambda ((& v &ignore) by)
			(defq mask 0)
			(each (lambda (p)
					(and (< p 0) (parts-seen? boxes v (* (!) +parts_quad)) (setq mask (logior mask (<< 1 (!))))))
				by)
			mask)
		leaves (parts-meet leaves)))
