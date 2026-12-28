;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/cwb/doc.inc - a whiteboard document, the shapes of a .cwb file
;
; A document is a size, a background, and layers. A layer is a list of
; items, the last on top. An item is a shape or a group of items.
;
; A shape is an SVG path, the d of a <path>, as text: M L H V C S Q T A Z
; and their lower case, (path-gen-paths) in gui/path/lisp.inc reads it. It
; has a fill, a stroke, and a place, that puts it where it is in what
; holds it: where its own origin is, how far it is turned about that, and
; how far it is sized along its own sides. To move, turn or size a shape
; is to change its place, the path is as it was drawn. The matrix of 3 by
; 2 that does what the place says, and its inverse, are worked out from
; the place and kept, never saved: nothing is ever multiplied into a kept
; matrix, so nothing drifts, and nothing is slanted, there is no slant. A shape of kind :text has its
; outline from a font and a string in place of a path.
;
; Every item has an id, a number, its own in the document for as long as
; it lives, and kept in the file. It is how a script, a tool or a person
; says which.
;
; A shape is flattened to polygons when it is first drawn, and they are
; kept with it till it is changed. They are not saved.
;
; A file is the tree of this, (tree-save), text that can be read and
; written by hand, see (cwb-save). docs/ai_digest/whiteboard.md.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;this is under the canvas, which loads a .cwb as an image by it, so it
;takes what a canvas takes and not the canvas, lib/image/cwb.inc
(import "gui/path/lisp.inc")
(import "gui/canvas/struct.inc")
(import "gui/font/lisp.inc")
(import "././math/matrix.inc")
(import "././collections/collections.inc")
(import "././motion/morph.inc")

;the version of the file. The format is not yet kept for files of before
;it: from v8.0 a file of an older version is to be read too
(defq +cwb_version 1)

;the slots of an item, a list. None is named size, an enum has a size
;of its own by that name. The first few are of both kinds, then those
;of a shape, the items of a group, and what is kept and not saved. user
;is who made it, 0 the teacher, see lib/cwb/board.inc. Chris: "students
;could not erase things the teacher or the other student had written".
;script is the Lisp the item is to run, reserved, nothing runs it yet,
;see docs/ai_digest/whiteboard.md. others is what a file had of it that is not known here, a key and its
;value each, from a newer Whiteboard, written back as it was, so what is
;new is not lost by a save here. box is the box round what it draws in the
;space of what holds it, the document or its group, kept, (cwb-box)
(enums +cwb 0
	(enum type id name m props user script)
	(enum kind d fill stroke width rule join cap1 cap2 text font font_size)
	(enum items)
	(enum cache place inv box)
	(enum others))

;the slots of a layer, a list, and what its flags say
(enums +cwb_layer 0
	(enum name flags items))
(bits +cwb_layer_flag 0
	(bit hidden locked))

;how a document was last seen, its :view, kept in its file: the pan, the
;zoom, and how many quarters round. One of before a board could be turned
;has no turn
(enums +cwb_view 0
	(enum x y zoom turn))

;the name of each slot in a file, and what a slot has when the file does
;not say. A list quoted twice, a + constant that is a list is put in place
;of its name as code is read
(defq +cwb_keys ''(:type :id :name :m :props :user :script
		:kind :d :fill :stroke :width :rule :join :cap1 :cap2 :text :font :font_size
		:items :cache :place :inv :box :others)
	+cwb_defaults ''(:shape 0 "" :nil :nil 0 :nil
		:path "" 0 0xff000000 2.0 :nonzero :round :round :round "" "fonts/OpenSans-Regular.ctf" 24
		:nil :nil :nil :nil :nil :nil))

;;;;;;;;;;
; matrices
;;;;;;;;;;

;a matrix is the 3x2 of lib/math/matrix.inc, (mat3x2), six numbers, as
;(mat3x2-vec2-mul) takes it. That of no change is +mat3x2_unity

(defun cwb-mat-paths (m paths)
	; (cwb-mat-paths m paths) -> paths
	;new paths, each moved by the matrix
	(map (# (mat3x2-vec2-mul m %0 (cat %0))) paths))

;;;;;;;;
; places
;;;;;;;;

;a place is (x y angle sx sy): where an item's own origin is in what holds
;it, how far it is turned about that, in radians, and how far it is sized
;along its own sides. :nil is no change, the place of (0 0 0 1 1). A
;place is never changed, a new one is made, so items copied share them

(defq +cwb_no_place ''(0.0 0.0 0.0 1.0 1.0))

(defun cwb-place-mat (place)
	; (cwb-place-mat place) -> matrix
	;the matrix that does what a place says: sized, turned, then moved
	(cond
		(place (bind '(x y a sx sy) place)
			(defq c (cos a) s (sin a))
			(fixeds (* c sx) (* (neg s) sy) x (* s sx) (* c sy) y))
		(+mat3x2_unity)))

(defun cwb-mat-place (m)
	; (cwb-mat-place m) -> (place slant)
	;a matrix as a place, and the slant that is left over, the part of it a
	;place can not say: m is the place's matrix by (1 slant 0 0 1 0). It is
	;0.0 for a matrix made of moves, turns and sizes alone
	(bind '(a b tx c d ty) m)
	(defq sx (sqrt (+ (* a a) (* c c))))
	(cond
		((= sx 0.0) (list (list tx ty 0.0 0.0 0.0) 0.0))
		(:t (defq cs (/ a sx) sn (/ c sx)
				sy (- (* cs d) (* sn b)) slant (/ (+ (* cs b) (* sn d)) sx)
				;a turn's cos and sin are rounded, and its size not quite
				;1: that much from 1 is 1
				one (# (if (< (abs (- (abs %0) 1.0)) 0.0002) (if (< %0 0.0) -1.0 1.0) %0)))
			(list (list tx ty (path-angle cs sn) (one sx) (one sy))
				(if (< (abs slant) 0.0002) 0.0 slant)))))

(defun scatter-place (place &rest index_vals)
	; (scatter-place place [index val] ...) -> place
	;a new place, as that one with those parts set
	(defq out (cat place))
	(each (lambda ((i v)) (elem-set out i (n2q v))) (partition index_vals 2))
	out)

(defun cwb-place (item)
	; (cwb-place item) -> place
	(ifn (elem-get item +cwb_place) +cwb_no_place))

(defun cwb-place! (item place)
	; (cwb-place! item place) -> item
	;put an item in a place, and work out its matrix and the inverse of that.
	;Its box is not where it was, (cwb-box)
	(defq m (cwb-place-mat place))
	(elem-set item +cwb_place place)
	(elem-set item +cwb_m m)
	(elem-set item +cwb_inv (mat3x2-invert m))
	(elem-set item +cwb_box :nil)
	item)

(defun cwb-inv (item)
	; (cwb-inv item) -> matrix
	;the inverse of an item's matrix, kept with it
	(elem-get item +cwb_inv))

(defun place-move (place dx dy)
	; (place-move place dx dy) -> place
	(bind '(x y a sx sy) (ifn place +cwb_no_place))
	(list (+ x (n2q dx)) (+ y (n2q dy)) a sx sy))

(defun place-turn (place da cx cy)
	; (place-turn place da cx cy) -> place
	;turned by da about a point of what holds it. Where it goes is worked
	;out in doubles: a fixed cos and sin are a turn that is a little too
	;small, and that, a thousand times, is a thing that creeps
	(bind '(x y a sx sy) (ifn place +cwb_no_place))
	(defq rda (n2d da) c (cos rda) s (sin rda) rcx (n2d cx) rcy (n2d cy)
		dx (- (n2d x) rcx) dy (- (n2d y) rcy))
	(list (n2q (+ rcx (- (* c dx) (* s dy)))) (n2q (+ rcy (+ (* s dx) (* c dy)))) (+ a (n2q da)) sx sy))

(defun place-angle (place a cx cy)
	; (place-angle place a cx cy) -> place
	;turned about a point of what holds it till its angle is a
	(place-turn place (- a (third (ifn place +cwb_no_place))) cx cy))

(defun place-scale (place fx fy ax ay)
	; (place-scale place fx fy ax ay) -> place
	;sized along its own sides by fx and fy, about a point of its own space,
	;which stays where it is
	(bind '(x y a sx sy) (ifn place +cwb_no_place))
	(defq c (cos a) s (sin a) ux (* sx (- ax (* fx ax))) uy (* sy (- ay (* fy ay))))
	(list (+ x (- (* c ux) (* s uy))) (+ y (+ (* s ux) (* c uy))) a (* sx fx) (* sy fy)))

(defun place-pair (place a0 b0 a1 b1)
	; (place-pair place a0 b0 a1 b1) -> place
	;moved, turned and sized the same both ways, as two points (x y) at a0
	;and b0 are taken to a1 and b1, as two fingers on a thing take it
	(bind '(x y a sx sy) (ifn place +cwb_no_place))
	(defq v0x (- (first b0) (first a0)) v0y (- (second b0) (second a0))
		v1x (- (first b1) (first a1)) v1y (- (second b1) (second a1))
		l0 (max 1.0 (sqrt (+ (* v0x v0x) (* v0y v0y)))) l1 (max 1.0 (sqrt (+ (* v1x v1x) (* v1y v1y))))
		k (/ l1 l0) da (- (path-angle v1x v1y) (path-angle v0x v0y))
		rk (n2d k) c (* rk (cos (n2d da))) s (* rk (sin (n2d da)))
		dx (n2d (- x (first a0))) dy (n2d (- y (second a0))))
	(list (+ (first a1) (n2q (- (* c dx) (* s dy)))) (+ (second a1) (n2q (+ (* s dx) (* c dy)))) (+ a da) (* sx k) (* sy k)))

;;;;;;;
; items
;;;;;;;

(defun place-by-mat (place m)
	; (place-by-mat place m) -> place
	;moved by a matrix: by as much, if it only moves, or else to where the
	;matrix and the place's together put it, what of that a place can say
	(cond
		((and (= (first m) 1.0) (= (second m) 0.0) (= (elem-get m 3) 0.0) (= (elem-get m 4) 1.0))
			(place-move place (third m) (elem-get m 5)))
		((first (cwb-mat-place (mat3x2-mul m (cwb-place-mat place)))))))
(defun cwb-slot (key)
	; (cwb-slot key) -> index
	(ifn (find key +cwb_keys) (throw "No such key of a whiteboard item !" key)))

(defun cwb-get (item key)
	; (cwb-get item key) -> value
	(elem-get item (cwb-slot key)))

(defun cwb-set (item &rest key_vals)
	; (cwb-set item [key val] ...) -> item
	;set what an item has. What it was flattened to is let go of, and its
	;box, unless all that was set was its place, its name, its props or its
	;user, which do not change what it is flattened to. :place is a place, :m a
	;matrix, which is made a place, (cwb-mat-place), and its slant, if it
	;has any, left out: nothing is slanted
	(defq stale :nil)
	(each (lambda ((key val))
			(case key
				(:place (cwb-place! item val))
				(:m (cwb-place! item (first (cwb-mat-place val))))
				(:inv)
				(:t (elem-set item (cwb-slot key) val)))
			(unless (find key '(:m :place :inv :name :props :id :user)) (setq stale :t)))
		(partition key_vals 2))
	(when stale (elem-set item +cwb_cache :nil) (elem-set item +cwb_box :nil))
	item)

(defun cwb-item (type key_vals)
	; (cwb-item type key_vals) -> item
	(defq item (cat +cwb_defaults))
	(elem-set item +cwb_type type)
	;no place, the matrix of no change and its inverse
	(elem-set item +cwb_m +mat3x2_unity)
	(elem-set item +cwb_inv +mat3x2_unity)
	(if (eql type :group) (elem-set item +cwb_items (list)))
	(apply (const cwb-set) (cat (list item) key_vals))
	(elem-set item +cwb_cache :nil)
	item)

(defun cwb-shape (d &rest key_vals)
	; (cwb-shape d [key val] ...) -> shape
	;a shape of that path, black, 2 wide and not filled unless it is said.
	;The keys are :fill :stroke, each a colour, 0 for none, :width, :rule,
	;:nonzero or :evenodd, :join, :miter :bevel or :round, :cap1 and :cap2,
	;its two ends, :butt :square :tri :arrow or :round, :m, :name, :props
	(cwb-item :shape (cat (list :d d) key_vals)))

(defun cwb-text (text x y &rest key_vals)
	; (cwb-text text x y [key val] ...) -> shape
	;words, their left end and the line they sit on at that point. :font
	;and :font_size say which letters, they are filled, black unless it is said
	(defq item (cwb-item :shape (cat (list :kind :text :text text :fill 0xff000000 :stroke 0) key_vals)))
	(cwb-place! item (place-move (elem-get item +cwb_place) x y))
	item)

(defun cwb-items! (group items)
	; (cwb-items! group items) -> group
	;what is in a group is that list now, and its box is not what it was.
	;A group that holds it is not told: who changes what is in a group in
	;a group says so to each that holds it, (cwb-box-forget)
	(elem-set group +cwb_items items)
	(elem-set group +cwb_box :nil)
	group)

(defun cwb-group (items &rest key_vals)
	; (cwb-group items [key val] ...) -> group
	(cwb-items! (cwb-item :group key_vals) (cat items)))

(defun cwb-shape? (item) (eql (elem-get item +cwb_type) :shape))
(defun cwb-group? (item) (eql (elem-get item +cwb_type) :group))

;;;;;;;;;;;;;;;;;;;;;;;;
; paths of common shapes
;;;;;;;;;;;;;;;;;;;;;;;;

(defun cwb-num (n)
	; (cwb-num n) -> str
	;a number as a path has it, no more of it than there is
	(defq s (str (n2q n)))
	(if (find "." s)
		(progn
			(setq s (trim-end s "0"))
			(if (ends-with "." s) (most s) s))
		s))

(defun cwb-d (&rest parts)
	; (cwb-d [cmd | num] ...) -> d
	;a path from its commands and numbers, (cwb-d "M" 0 0 "L" 10 5 "Z")
	(join (map (# (if (str? %0) %0 (cwb-num %0))) parts) " "))

(defun cwb-d-line (x y x1 y1)
	; (cwb-d-line x y x1 y1) -> d
	(cwb-d "M" x y "L" x1 y1))

(defun cwb-d-points (points &optional closed)
	; (cwb-d-points points [closed]) -> d
	;a line through each point in turn, points is x y x y ..., back to
	;the first if closed
	(defq out (list "M"))
	(each (lambda ((x y))
			(if (= (!) 1) (push out "L"))
			(push out x y)) (partition points 2))
	(if closed (push out "Z"))
	(apply (const cwb-d) out))

(defun cwb-d-paths (paths &optional closed)
	; (cwb-d-paths paths [closed]) -> d
	;a line through the points of each path in turn, each closed if said,
	;the dashes of (path-dash) say
	(if (nempty? paths) (join (map (# (cwb-d-points %0 closed)) paths) " ") ""))

(defun cwb-d-dashes (points dash gap &optional closed)
	; (cwb-d-dashes points dash gap [closed]) -> d
	;a line through each point in turn, points is x y x y ..., as dashes,
	;each dash long with a gap after it, as (path-dash) makes them
	(cwb-d-paths (path-dash (apply (const path) points) dash gap closed)))

(defun cwb-d-rect (x y x1 y1 &optional r)
	; (cwb-d-rect x y x1 y1 [r]) -> d
	;a box from one corner to the other, its corners round by r if given
	(defq x (n2q x) y (n2q y) x1 (n2q x1) y1 (n2q y1))
	(if (> x x1) (defq x_ x x x1 x1 x_))
	(if (> y y1) (defq y_ y y y1 y1 y_))
	(defq r (min (n2q (ifn r 0)) (* 0.5 (- x1 x)) (* 0.5 (- y1 y))))
	(if (<= r 0.0)
		(cwb-d "M" x y "L" x1 y x1 y1 x y1 "Z")
		(cwb-d "M" (+ x r) y "L" (- x1 r) y "A" r r 0 0 1 x1 (+ y r)
			"L" x1 (- y1 r) "A" r r 0 0 1 (- x1 r) y1
			"L" (+ x r) y1 "A" r r 0 0 1 x (- y1 r)
			"L" x (+ y r) "A" r r 0 0 1 (+ x r) y "Z")))

(defun cwb-d-ellipse (cx cy rx &optional ry)
	; (cwb-d-ellipse cx cy rx [ry]) -> d
	;an ellipse about a point, a circle if only one radius is given
	(defq cx (n2q cx) cy (n2q cy) rx (n2q rx) ry (n2q (ifn ry rx)))
	(cwb-d "M" (+ cx rx) cy "A" rx ry 0 1 1 (- cx rx) cy "A" rx ry 0 1 1 (+ cx rx) cy "Z"))

(defun cwb-d-arc (cx cy r a0 a1 &optional pie)
	; (cwb-d-arc cx cy r a0 a1 [pie]) -> d
	;part of a circle about a point, from one angle round to another the
	;way the angle grows, in radians from the x axis. A slice of pie, with
	;the two lines to the middle, if pie. Once round or more is a circle.
	;
	;It is written as arcs of no more than a third of a turn each. The A
	;of a path says where an arc ends and not where its middle is, that
	;is worked out from the two ends, and when they are close together,
	;an arc most of the way round, or across from each other, half way,
	;there is little to work it out from: the arc came off its circle
	(defq cx (n2q cx) cy (n2q cy) r (n2q r) a0 (n2q a0) a1 (n2q a1) sweep (- a1 a0))
	(cond
		((>= (abs sweep) (const (- +fp_2pi 0.0005))) (cwb-d-ellipse cx cy r))
		(:t (if (< sweep 0.0) (setq sweep (+ sweep +fp_2pi)))
			(defq pieces (max 1 (n2i (+ 0.9999 (/ sweep (const (/ +fp_2pi 3.0))))))
				out (if pie (list "M" cx cy "L") (list "M")))
			(push out (+ cx (* r (cos a0))) (+ cy (* r (sin a0))))
			(each! (lambda () (defq a (+ a0 (/ (* sweep (n2q (!))) (n2q pieces))))
					(push out "A" r r 0 0 1 (+ cx (* r (cos a))) (+ cy (* r (sin a))))) '() 1 (inc pieces))
			(if pie (push out "Z"))
			(apply (const cwb-d) out))))

;;;;;;;;;;;;
; flattening
;;;;;;;;;;;;

(defun cwb-join-of (key)
	(case key (:miter +join_miter) (:bevel +join_bevel) (:t +join_round)))

(defun cwb-cap-of (key)
	(case key (:butt +cap_butt) (:square +cap_square) (:tri +cap_tri) (:arrow +cap_arrow) (:t +cap_round)))

(defun cwb-outline (shape)
	; (cwb-outline shape) -> ((closed path) ...)
	;the lines of a shape, each open or closed, in its own space. The
	;letters of a :text are closed. A line of less than two points is
	;left out
	(if (eql (elem-get shape +cwb_kind) :text)
		;a size is a size, words of 24 are as big as words of 24 are on a
		;button, (outline-text)
		(outline-text (elem-get shape +cwb_text) (elem-get shape +cwb_font) (n2i (elem-get shape +cwb_font_size)))
		(filter (# (>= (length (second %0)) 4))
			(if (nempty? (elem-get shape +cwb_d)) (path-gen-paths (elem-get shape +cwb_d)) (list)))))

(defun cwb-flat (shape)
	; (cwb-flat shape) -> (fills strokes (x y x1 y1) | :nil)
	;there may be more after those three, kept with them: take it apart
	;with &ignore last. (board-hull) keeps the hull of a shape there
	;the polygons a shape is drawn with, those of its fill and those of
	;its stroke, and the box they are all in, in its own space, as
	;(outline-flat) gives them. :nil for the box of a shape that draws
	;nothing. Worked out once and kept
	(unless (defq cache (elem-get shape +cwb_cache))
		(elem-set shape +cwb_cache (setq cache (outline-flat (cwb-outline shape)
					(elem-get shape +cwb_fill) (elem-get shape +cwb_stroke) (* 0.5 (n2q (elem-get shape +cwb_width)))
					(cwb-join-of (elem-get shape +cwb_join))
					(cwb-cap-of (elem-get shape +cwb_cap1)) (cwb-cap-of (elem-get shape +cwb_cap2))))))
	cache)

(defun cwb-text-mid (text x y &rest key_vals)
	; (cwb-text-mid text x y [key val] ...) -> shape
	;words with their middle at a point, to label a box by its middle say
	(defq item (apply (const cwb-text) (cat (list text 0 0) key_vals)))
	(when (defq box (third (cwb-flat item)))
		(bind '(bx by bx1 by1) box)
		(cwb-place! item (list (- (n2q x) (* 0.5 (+ bx bx1))) (- (n2q y) (* 0.5 (+ by by1))) 0.0 1.0 1.0)))
	item)

;;;;;;;;;;;;;;;;;;;;;;;;;;
; nothing is ever slanted
;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun cwb-unslant (item m)
	; (cwb-unslant item m) -> items
	;put an item where a matrix of what holds it says, as an ungroup puts
	;what was in a group: the group's matrix and the item's together. Most
	;are a place, and the item is put there, and is all there is. One that
	;slants, an item turned in a group that was sized more one way than the
	;other, is a place and a slant, and a place can not slant: the slant is
	;put into what it is. A group's is put into its items, the same way, and
	;a shape is made what it draws, its fill and its line, each a polygon,
	;slanted, as a bite makes it. Those new ones have no id. No function
	;here calls itself: what is still to do is a list, each an item, its
	;matrix and the list what it makes goes into
	(defq top (list) todo (list (list item m top)))
	(while (defq job (pop todo))
		(bind '(item m into) job)
		(bind '(place slant) (cwb-mat-place m))
		(cond
			((= slant 0.0) (push into (cwb-place! item place)))
			((cwb-group? item)
				;its items are done after it, each into its new list, in turn
				(defq k (fixeds 1.0 slant 0.0 0.0 1.0 0.0) kids (list) old (elem-get item +cwb_items))
				(cwb-items! item kids)
				(push into (cwb-place! item place))
				(reach (lambda (kid) (push todo (list kid (mat3x2-mul k (elem-get kid +cwb_m)) kids))) old))
			(:t (bind '(fills strokes &ignore) (cwb-flat item))
				(defq k (fixeds 1.0 slant 0.0 0.0 1.0 0.0) made (list))
				(each (lambda (polys color)
						(when (and (nempty? polys) (/= color 0))
							(defq own (cwb-mat-paths k polys)
								shape (cwb-shape (join (map (# (cwb-d-points %0 :t)) own) " ")
									:fill color :stroke 0 :rule (if (eql polys fills) (elem-get item +cwb_rule) :nonzero)
									:name (elem-get item +cwb_name) :user (elem-get item +cwb_user) :props (elem-get item +cwb_props)))
							(push made (cwb-place! shape place))))
					(list fills strokes) (list (elem-get item +cwb_fill) (elem-get item +cwb_stroke)))
				;the first of them is what the item was, by its id
				(when (nempty? made)
					(elem-set (first made) +cwb_id (elem-get item +cwb_id))
					(each (# (push into %0)) made)))))
	top)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the boxes kept, a tree of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;Each item keeps the box round what it draws in the space of what holds
;it, the document or its group: a shape's box from what it is flattened
;to, a group's from the boxes of what is in it. Each is put through its
;own matrix once, as it is worked out, and kept. So a look for what is
;at a point, in a box, or what a bite of the eraser reaches goes into a
;group only if its box is near, (cwb-walk), and the bounds of a document
;are its items' boxes and no more, (cwb-bounds). A change lets go of the
;box of what changed, (cwb-place!) (cwb-set) (cwb-items!), and of each
;group it is in, (cwb-box-forget): only those are worked out again, as
;they are next asked for.

(defun cwb-box-put (item box)
	;an item's box, of its own space, put through its matrix and kept,
	;:none if it draws nothing
	(defq m (elem-get item +cwb_m))
	(elem-set item +cwb_box (setq box (cond
		((not box) :none)
		((eql m +mat3x2_unity) box)
		((mat3x2-box box m)))))
	box)

(defun cwb-box-keep (item)
	;an item's box worked out and kept, :none if it draws nothing: a
	;shape's from what it is flattened to, a group's from what is in it,
	;whose boxes are kept already if they are groups, (cwb-box). Not a
	;(reduce) from :nil, that starts from the first of them
	(defq box :nil)
	(if (cwb-group? item)
		(each (lambda (kid)
				(defq kid_box (ifn (elem-get kid +cwb_box) (cwb-box-put kid (third (cwb-flat kid)))))
				(unless (eql kid_box :none) (setq box (vec-box-join-2d box kid_box))))
			(elem-get item +cwb_items))
		(setq box (third (cwb-flat item))))
	(cwb-box-put item box))

(defun cwb-box (item)
	; (cwb-box item) -> (x y x1 y1) | :nil
	;the box round what an item draws, in the space of what holds it, the
	;document or its group, as kept. :nil if it draws nothing. Those not
	;kept are worked out, the groups in it before the group, each once
	(unless (defq box (elem-get item +cwb_box))
		;the groups in it with no box kept, each before what is in it, then
		;worked out the other way about, what is in a group first
		(defq groups (list) todo (list item))
		(while (defq next (pop todo))
			(when (and (cwb-group? next) (not (elem-get next +cwb_box)))
				(push groups next)
				(each (# (push todo %0)) (elem-get next +cwb_items))))
		(reach (const cwb-box-keep) groups)
		(setq box (ifn (elem-get item +cwb_box) (cwb-box-keep item))))
	(if (eql box :none) :nil box))

(defun cwb-box-forget (doc id)
	; (cwb-box-forget doc id) -> doc
	;what an item draws has changed and nothing was told, a list in a group
	;in a group: its box, and that of each group it is in, are let go of.
	;A look through the document for it
	(defq found :nil)
	(each (lambda ((name flags items))
			(defq todo (map (# (list %0 (list))) items))
			(while (and (not found) (defq next (pop todo)))
				(bind '(item above) next)
				(cond
					((= (elem-get item +cwb_id) id)
						(setq found :t)
						(each (# (elem-set %0 +cwb_box :nil)) (cat above (list item))))
					((cwb-group? item)
						(defq above (cat above (list item)))
						(each (# (push todo (list %0 above))) (elem-get item +cwb_items))))))
		(. doc :find :layers))
	doc)

;;;;;;;;;;;;;;;;;;;;;;;
; walking a tree of items
;;;;;;;;;;;;;;;;;;;;;;;

(defun cwb-walk (items m fnc &optional near)
	; (cwb-walk items m fnc [near])
	;call (fnc shape matrix) for each shape of the items, and of the
	;groups in them, the one at the back first. The matrix is the one that
	;puts the shape where it is in the space the items are in, given one
	;for that space, +mat3x2_unity for none. A list of what is left to do, no function
	;here calls itself.
	;
	;With near, a box of the space m puts them in, an item whose box,
	;(cwb-box), is nowhere in it is passed by, and all that is in it: only
	;what is near is gone into. near is taken into the space of what holds
	;each item, once for each group gone into, so no item's box is moved:
	;a box round it there, bigger if the group is turned, so nothing near
	;is missed
	;its own names are of no caller's: a function given it that names one
	;has the walk's
	(defq walk_near (and near (if (eql m +mat3x2_unity) near (mat3x2-box near (mat3x2-invert m))))
		todo (rmap (# (list %0 m walk_near)) items))
	(while (defq next (pop todo))
		(bind '(item m walk_near) next)
		(when (or (not walk_near) (and (defq walk_box (cwb-box item)) (vec-collide-boxes-2d walk_near walk_box)))
			(defq m (mat3x2-mul m (elem-get item +cwb_m)))
			(cond
				((cwb-group? item)
					(defq walk_in (and walk_near (mat3x2-box walk_near (cwb-inv item))))
					(reach (# (push todo (list %0 m walk_in))) (elem-get item +cwb_items)))
				((fnc item m))))))

(defun cwb-bounds (items &optional m)
	; (cwb-bounds items [m]) -> (x y x1 y1) | :nil
	;the box round all that the items draw, :nil if they draw nothing: the
	;boxes they keep, (cwb-box), put through m if one is given. A group
	;that is turned has the box round its turned box, a little more than
	;what it draws, as a turned shape has round its own
	(defq box :nil)
	(each (# (setq box (vec-box-join-2d box (cwb-box %0)))) items)
	(if (and box m (nql m +mat3x2_unity)) (mat3x2-box box m) box))

(defun cwb-doc-bounds (doc)
	; (cwb-doc-bounds doc) -> (x y x1 y1) | :nil
	;the bounds of the document as it is now, the box round all that every
	;layer draws, :nil if nothing: the boxes its items keep, joined
	(defq box :nil)
	(each (lambda ((name flags items)) (setq box (vec-box-join-2d box (cwb-bounds items)))) (. doc :find :layers))
	box)

;;;;;;;;;;;
; documents
;;;;;;;;;;;

(defun cwb-doc (&optional width height)
	; (cwb-doc [width height]) -> doc
	;a new document, of one empty layer. The background is a colour, 0
	;for none, what is behind shows. The style is what the app draws
	;behind it to work on, :plain :grid :lines or :axis, with :grid the
	;gap, it is not part of the picture. Nor is :view, how it was last
	;looked at, (x y zoom turn): the point of it at the top left of what
	;showed it, how big, and how many quarters turned. The things of a document are anywhere, what
	;shows it is a view of some of that, and :nil is from 0 0 at 1
	(scatter (Emap) :version +cwb_version
		:width (ifn width 1024) :height (ifn height 768)
		:background 0 :style :grid :grid 32 :next_id 1
		:layers (list (list "Layer 1" 0 (list))) :props :nil :view :nil))

(defun cwb-layers (doc) (. doc :find :layers))

(defun cwb-layer (doc &optional index)
	; (cwb-layer doc [index]) -> (name flags items)
	;a layer, default the top one
	(defq layers (cwb-layers doc))
	(elem-get layers (ifn index (dec (length layers)))))

(defun cwb-items (doc &optional index)
	; (cwb-items doc [index]) -> items
	;the items of a layer, default the top one, the list itself
	(elem-get (cwb-layer doc index) +cwb_layer_items))

(defun cwb-new-id (doc)
	; (cwb-new-id doc) -> id
	(defq id (. doc :find :next_id))
	(. doc :insert :next_id (inc id))
	id)

(defun cwb-adopt (doc item)
	; (cwb-adopt doc item) -> item
	;give an item, and each item in it if it is a group, an id of this
	;document, if it has none
	;a list that grows as it is gone along, so ids are in the order of
	;the items, a group and then what is in it
	(defq todo (list item) at 0)
	(while (< at (length todo))
		(defq next (elem-get todo at))
		(++ at)
		(if (= (elem-get next +cwb_id) 0) (elem-set next +cwb_id (cwb-new-id doc)))
		(if (cwb-group? next) (each (# (push todo %0)) (elem-get next +cwb_items))))
	item)

(defun cwb-add (doc item &optional index)
	; (cwb-add doc item [index]) -> item
	;put an item on top of a layer, default the top one
	(push (cwb-items doc index) (cwb-adopt doc item))
	item)

(defun cwb-each (doc fnc)
	; (cwb-each doc fnc)
	;call (fnc item layer_index holder) for every item of the document,
	;those in groups too, the holder is the list it is in
	(each (lambda ((name flags items))
			(defq layer_index (!) todo (list (list items)))
			(while (defq next (pop todo))
				(each (lambda (item)
						(fnc item layer_index (first next))
						(if (cwb-group? item) (push todo (list (elem-get item +cwb_items)))))
					(first next))))
		(cwb-layers doc)))

(defun cwb-find (doc id)
	; (cwb-find doc id) -> :nil | (item layer_index holder)
	;an item by its id, with the layer it is in and the list that holds it
	(defq found :nil)
	(cwb-each doc (lambda (item layer_index holder)
			(and (not found) (= (elem-get item +cwb_id) id)
				(setq found (list item layer_index holder)))))
	found)

(defun cwb-remove (doc id)
	; (cwb-remove doc id) -> :nil | item
	;take an item out of the document, a group goes with all in it. The
	;groups it was in are not the size they were
	(when (defq found (cwb-find doc id))
		(bind '(item layer_index holder) found)
		(cwb-box-forget doc id)
		(defq index (some (# (if (= (elem-get %0 +cwb_id) id) (!))) holder)
			kept (cat (slice holder 0 index) (slice holder (inc index) -1)))
		(clear holder)
		(each (# (push holder %0)) kept)
		item))

;Many ids at once. A list of ids is looked through for each item it is
;asked of, which for a thousand ids and ten thousand items is ten million
;looks. So a long list is made a set first, once.

(defun cwb-id-set (ids)
	; (cwb-id-set ids) -> ids | set
	;ids as what is quick to ask of: the list if it is short, or a set of
	;them. One that is a set already is that set
	;a set says it is a list too, so it is asked if it is a set, first
	(if (and (not (Fset? ids)) (> (length ids) 12))
		(reduce (# (. %0 :insert %1)) ids (Fset (/ (length ids) 4)))
		ids))

(defun cwb-id? (ids id)
	; (cwb-id? ids id) -> :nil | found
	;is an id one of these, a list or what (cwb-id-set) made of one
	(if (Fset? ids) (. ids :find id) (find id ids)))

(defun cwb-pick (items ids &optional out)
	; (cwb-pick items ids [out]) -> items
	;those of the items whose id is one of the ids, in the order they are
	;in, or with out those whose id is not
	(defq ids (cwb-id-set ids))
	(cond
		((Fset? ids)
			(if out (filter (# (not (. ids :find (elem-get %0 +cwb_id)))) items)
				(filter (# (. ids :find (elem-get %0 +cwb_id))) items)))
		(out (filter (# (not (find (elem-get %0 +cwb_id) ids))) items))
		(:t (filter (# (find (elem-get %0 +cwb_id) ids)) items))))

(defun cwb-remove-ids (doc ids)
	; (cwb-remove-ids doc ids) -> doc
	;take many items out at once. Those that are items of a layer, as
	;what is selected is, go in one pass of each layer. Any that are not,
	;inside a group, are then taken out one by one
	(defq wanted (cwb-id-set ids) gone 0)
	(each (lambda ((name flags holder))
			(defq kept (cwb-pick holder wanted :t))
			(when (< (length kept) (length holder))
				(setq gone (+ gone (- (length holder) (length kept))))
				(clear holder)
				(each (# (push holder %0)) kept)))
		(cwb-layers doc))
	(if (< gone (length ids)) (each (# (cwb-remove doc %0)) ids))
	doc)

;;;;;;;;;;;;;;;;;;;
; saving and loading
;;;;;;;;;;;;;;;;;;;

(defun cwb-item-out (item)
	; (cwb-item-out item) -> tree
	;an item as it is in a file: its type, then each thing it has that is
	;not what it would have anyway, a key and its value. A group has its
	;items the same way. What is left to do is a list
	(defq root (list) todo (list (list item root)))
	(while (defq next (pop todo))
		(bind '(item out) next)
		(push out (elem-get item +cwb_type))
		(each (lambda (key default val)
				(cond
					((find key '(:type :cache :m :inv :box)))
					((eql key :items)
						(when (cwb-group? item)
							(defq outs (map (lambda (&ignore) (list)) val))
							(push out :items outs)
							(each (# (push todo (list %0 %1))) val outs)))
					;what a file had that is not known here, as it was
					((eql key :others)
						(each (lambda ((k v)) (push out k v)) (partition (ifn val (list)) 2)))
					;where it is, what of it is not as it would be anyway
					((eql key :place)
						(when val
							(bind '(x y a sx sy) val)
							(if (or (/= x 0.0) (/= y 0.0)) (push out :pos (list x y)))
							(if (/= a 0.0) (push out :angle a))
							(if (or (/= sx 1.0) (/= sy 1.0)) (push out :scale (list sx sy)))))
					((eql val default))
					((push out key val))))
			+cwb_keys +cwb_defaults item))
	root)

(defun cwb-item-in (tree)
	; (cwb-item-in tree) -> item
	;an item from what a file has of it. A key that is not known is kept,
	;in others, to be written back as it was.
	;Each item is put in its place in the list that is to hold it, which
	;is made first, with a place for each
	(defq root (list :nil) todo (list (list tree root 0)))
	(while (defq next (pop todo))
		(bind '(tree holder place) next)
		(defq item (cwb-item (if (eql (first tree) :group) :group :shape) (list)))
		(elem-set holder place item)
		(each (lambda ((key val))
				(cond
					((eql key :items)
						(defq kids (map (lambda (&ignore) :nil) val))
						(cwb-items! item kids)
						(each (# (push todo (list %0 kids (!)))) val))
					;where it is, its place
					((eql key :pos) (bind '(x y) val) (cwb-place! item (scatter-place (cwb-place item) 0 x 1 y)))
					((eql key :angle) (cwb-place! item (scatter-place (cwb-place item) 2 val)))
					((eql key :scale) (bind '(x y) val) (cwb-place! item (scatter-place (cwb-place item) 3 x 4 y)))
					((find key '(:m :place :inv :cache)))
					((and (nql key :others) (defq index (find key +cwb_keys))) (elem-set item index val))
					((elem-set item +cwb_others (cat (ifn (elem-get item +cwb_others) (list)) (list key val))))))
			(partition (rest tree) 2)))
	(first root))

(defun cwb-out (doc)
	; (cwb-out doc) -> emap
	;a document as the tree a .cwb file is, to be saved by itself or as a
	;part of something else that is
	(defq out (scatter (Emap)
			:version +cwb_version
			:width (. doc :find :width) :height (. doc :find :height)
			:background (. doc :find :background)
			:style (. doc :find :style) :grid (. doc :find :grid)
			:next_id (. doc :find :next_id)
			:items (map (const cwb-item-out) (apply (const cat) (cat (list (list)) (map (# (elem-get %0 +cwb_layer_items)) (cwb-layers doc)))))
			:props (. doc :find :props)
			;how it was seen
			:view (. doc :find :view)))
	;what lay on it that is not of it, the instruments and the menus, and
	;the inks of its pens, what shows it says what they are.
	;Only if it has them: a document made by a script, a diagram, has none
	;its script, reserved, nothing runs it yet
	(each (# (if (defq val (. doc :find %0)) (. out :insert %0 val))) '(:tools :menus :swatches :inks :script))
	;and what a file had that is not known here, as it was
	(if (defq others (. doc :find :others))
		(. others :each (lambda (key val) (unless (. out :find key) (. out :insert key val)))))
	out)

(defun cwb-save (doc stream)
	; (cwb-save doc stream) -> stream
	(tree-save stream (cwb-out doc)))

(defun cwb-in (data)
	; (cwb-in data) -> :nil | doc
	;a document from the tree of one, (cwb-out), of this version. Anything
	;else is not a document
	(when (and (Emap? data) (eql (. data :find :version) +cwb_version))
		(defq doc (cwb-doc))
		(defq known '(:width :height :background :style :grid :next_id :props :view :tools :menus :swatches :inks :script))
		(each (lambda (key) (if (defq val (. data :find key)) (. doc :insert key val))) known)
		;a key not known here, of a newer Whiteboard, is kept to be written back
		(defq others (Emap))
		(. data :each (lambda (key val) (unless (find key (cat '(:version :items) known)) (. others :insert key val))))
		(unless (. others :empty?) (. doc :insert :others others))
		;the one list, the back one first
		(. doc :insert :layers (list (list "Layer 1" 0 (map (const cwb-item-in) (ifn (. data :find :items) (list))))))
		;an item with no id, one written by hand, is given one
		(each (lambda ((name flags items)) (each (# (cwb-adopt doc %0)) items)) (cwb-layers doc))
		doc))

(defun cwb-load (stream)
	; (cwb-load stream) -> :nil | doc
	;a document from a .cwb file
	;a file that is not a tree at all throws as it is read, where there
	;are errors to throw
	(if stream (cwb-in (catch (tree-load stream) :t))))

;;;;;;;;;
; drawing
;;;;;;;;;

(defun cwb-draw-items (canvas items &optional m clip)
	; (cwb-draw-items canvas items [m clip]) -> count
	;draw items on a canvas, by a matrix, as they are if not given. With
	;a clip, a box in the canvas's space, a shape that is nowhere in it
	;is not drawn. How many shapes were drawn
	(setd m +mat3x2_unity)
	(defq count 0)
	;a group nowhere in the clip is not gone into, (cwb-walk)
	(cwb-walk items m (lambda (shape m)
			(bind '(fills strokes box &ignore) (cwb-flat shape))
			(when (and box (or (not clip) (vec-collide-boxes-2d clip (mat3x2-box box m))))
				(++ count)
				(if (nempty? fills)
					(.-> canvas (:set_color (elem-get shape +cwb_fill))
						(:fpoly 0.0 0.0 (if (eql (elem-get shape +cwb_rule) :evenodd) +winding_odd_even +winding_none_zero)
							(cwb-mat-paths m fills))))
				(if (nempty? strokes)
					(.-> canvas (:set_color (elem-get shape +cwb_stroke))
						(:fpoly 0.0 0.0 +winding_none_zero (cwb-mat-paths m strokes)))))) clip)
	count)

(defun cwb-draw (canvas doc &optional m clip skip)
	; (cwb-draw canvas doc [m clip skip]) -> count
	;draw every layer that is not hidden, the first at the back. skip is
	;ids, of items of the layers, that are not drawn, those being moved
	;about, which are drawn over the rest
	(setd m +mat3x2_unity)
	(defq count 0 skip (and skip (nempty? skip) (cwb-id-set skip)))
	(each (lambda ((name flags items))
			(unless (bits? flags +cwb_layer_flag_hidden)
				(setq count (+ count (cwb-draw-items canvas
							(if skip (cwb-pick items skip :t) items)
							m clip)))))
		(cwb-layers doc))
	count)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the paper is where the shapes are
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun cwb-fit (doc &optional pad)
	; (cwb-fit doc [pad]) -> :nil | (dx dy)
	;make the document the size of what is in it: every item of every
	;layer is moved, all by the same, so that the box round them all is
	;pad in from the top left, default 16, and the width and height are
	;that box and pad all round. How far they were moved, :nil for a
	;document with nothing in it, which is left as it is
	(setd pad 16)
	(defq pad (n2q pad))
	(when (defq box (cwb-doc-bounds doc))
		(bind '(x y x1 y1) box)
		;by whole pixels, so what was sharp on the grid is sharp still
		(defq dx (- pad (floor x)) dy (- pad (floor y)))
		(unless (and (= dx 0.0) (= dy 0.0))
			(each (lambda ((name flags items))
					(each (# (cwb-place! %0 (place-move (elem-get %0 +cwb_place) dx dy))) items))
				(cwb-layers doc)))
		(. doc :insert :width (max 1 (n2i (+ (- (+ x1 dx) 0.0) pad 0.9999))))
		(. doc :insert :height (max 1 (n2i (+ (- (+ y1 dy) 0.0) pad 0.9999))))
		(list dx dy)))

;;;;;;;;;;;;;;;;
; rubbing out
;;;;;;;;;;;;;;;;

(defun cwb-rub-points (p cx cy r)
	; (cwb-rub-points p cx cy r) -> :nil | ((x y x y ...) ...)
	;a line through points, x y x y ..., with what of it is within r of a
	;point taken out. What is left, each a line of two points or more,
	;cut where it meets the circle, to the nearest sixteenth, a root is
	;not exact and a path is text. :nil if none of it was within r
	(defq runs (list) run (list) cut :nil r2 (* r r) pts (partition p 2)
		near (# (/ (floor (+ (* %0 16.0) 0.5)) 16.0)))
	(each! (lambda ((ax ay))
			(bind '(bx by) (elem-get pts (inc (!))))
			(defq dx (- bx ax) dy (- by ay) fx (- ax cx) fy (- ay cy)
				a (+ (* dx dx) (* dy dy)) b (* 2.0 (+ (* fx dx) (* fy dy)))
				c (- (+ (* fx fx) (* fy fy)) r2)
				disc (- (* b b) (* 4.0 a c)) t1 2.0 t2 -1.0)
			(cond
				((= a 0.0)
					;no length, it is in or it is out
					(if (< c 0.0) (setq t1 0.0 t2 1.0)))
				((> disc 0.0)
					(defq root (sqrt disc))
					(setq t1 (/ (- (neg b) root) (* 2.0 a)) t2 (/ (+ (neg b) root) (* 2.0 a)))))
			(cond
				((or (>= t1 1.0) (<= t2 0.0) (> t1 t2))
					;none of it is in the circle
					(if (empty? run) (push run ax ay))
					(push run bx by))
				(:t (setq cut :t)
					(when (> t1 0.0)
						;up to where it goes in
						(if (empty? run) (push run ax ay))
						(push run (near (+ ax (* dx t1))) (near (+ ay (* dy t1)))))
					(if (>= (length run) 4) (push runs run))
					(setq run (list))
					(when (< t2 1.0)
						;from where it comes out
						(push run (near (+ ax (* dx t2))) (near (+ ay (* dy t2))) bx by)))))
		(list pts) 0 (dec (length pts)))
	(if (>= (length run) 4) (push runs run))
	(if cut runs))

(defun cwb-rub? (item)
	; (cwb-rub? item) -> :t | :nil
	;can part of it be rubbed out: a line, one that is drawn and not
	;filled, and has an end. A box, a filled thing, words and a group can
	;not, each is all there or not there
	(and (cwb-shape? item) (nql (elem-get item +cwb_kind) :text)
		(= (elem-get item +cwb_fill) 0) (/= (elem-get item +cwb_stroke) 0)
		(nempty? (defq outline (cwb-outline item)))
		(notany (const first) outline)))

(defun cwb-rub (item x y r)
	; (cwb-rub item x y r) -> :nil | items
	;an item that (cwb-rub?) with what of it is within r of a point, of
	;the space it is in, rubbed out. The lines that are left, each a new
	;item like it, none if all of it went. :nil if none of it was that
	;near. An end that was its own keeps how that end was drawn, an arrow
	;say, and an end that was cut is round
	(defq m (elem-get item +cwb_m) inv (cwb-inv item) size 1.0)
	(when m
		(bind '(a b &ignore) m)
		(defq c (elem-get m 3) d (elem-get m 4))
		(setq size (max 0.001 (sqrt (abs (- (* a d) (* b c)))))))
	(bind '(lx ly) (mat3x2-point inv x y))
	;as near as its own edge, half its width more than its middle
	(defq lr (+ (/ (n2q r) size) (* 0.5 (n2q (elem-get item +cwb_width))))
		pieces (list) cut :nil)
	(each (lambda ((closed p))
			(defq runs (cwb-rub-points p lx ly lr))
			(cond
				(runs (setq cut :t)
					(each (lambda (run)
							(defq piece (cat item))
							(elem-set piece +cwb_id 0)
							(elem-set piece +cwb_cache :nil)
							(cwb-set piece :d (cwb-d-points run) :kind :pen
								:cap1 (if (and (= (first run) (first p)) (= (second run) (second p)))
									(elem-get item +cwb_cap1) :round)
								:cap2 (if (and (= (elem-get run -3) (elem-get p -3)) (= (last run) (last p)))
									(elem-get item +cwb_cap2) :round))
							(push pieces piece)) runs))
				(:t ;a line of it that was not touched is one of what is left
					(defq piece (cat item))
					(elem-set piece +cwb_id 0)
					(elem-set piece +cwb_cache :nil)
					(cwb-set piece :d (cwb-d-points (map (const identity) p)) :kind :pen)
					(push pieces piece))))
		(cwb-outline item))
	(if cut pieces))

;;;;;;;;;;;;;
; what is hit
;;;;;;;;;;;;;

(defun cwb-shape-hit? (shape m x y &optional tol)
	; (cwb-shape-hit? shape m x y [tol]) -> :t | :nil
	;is a point on what a shape draws, its fill or its stroke, or within
	;tol of it, default 0
	(bind '(fills strokes box &ignore) (cwb-flat shape))
	(setq x (n2q x) y (n2q y))
	(defq tol (n2q (ifn tol 0)))
	(when (and box (progn
				(bind '(bx by bx1 by1) (mat3x2-box box m))
				(and (>= x (- bx tol)) (<= x (+ bx1 tol)) (>= y (- by tol)) (<= y (+ by1 tol)))))
		;the point is taken into the shape's own space, what it is drawn
		;with is not moved. By the inverse it keeps, when m is its own
		(defq inv (if (eql m (elem-get shape +cwb_m)) (cwb-inv shape) (mat3x2-invert m))
			pts (if (> tol 0.0)
				(map (lambda ((dx dy)) (mat3x2-point inv (+ x (* dx tol)) (+ y (* dy tol))))
					'((0.0 0.0) (1.0 0.0) (-1.0 0.0) (0.0 1.0) (0.0 -1.0) (0.7 0.7) (-0.7 0.7) (0.7 -0.7) (-0.7 -0.7)))
				(list (mat3x2-point inv x y)))
			rule (if (eql (elem-get shape +cwb_rule) :evenodd) +winding_odd_even +winding_none_zero))
		(some (lambda ((px py))
				(defq p (path px py))
				(or (and (nempty? fills) (vec-point-in-polygon p fills rule))
					(and (nempty? strokes) (vec-point-in-polygon p strokes +winding_none_zero))))
			pts)))

(defun cwb-hit (doc x y &optional tol m)
	; (cwb-hit doc x y [tol m]) -> :nil | (item layer_index shape)
	;the item of a layer a point is on, the one on top, in a layer that is
	;not hidden or locked. The item is one of the layer's own, a group if
	;the shape that was hit is in one. m is the matrix the document is
	;seen by, if the point is in the space of a view of it. Only an item
	;whose box is near the point is looked into, and in it only the groups
	;near it, (cwb-walk)
	(setd m +mat3x2_unity)
	(defq found :nil tl (n2q (ifn tol 0)) near (list (- (n2q x) tl) (- (n2q y) tl) (+ (n2q x) tl) (+ (n2q y) tl))
		local (if (eql m +mat3x2_unity) near (mat3x2-box near (mat3x2-invert m))))
	(each! (lambda ((name flags items))
			(unless (or found (bits? flags +cwb_layer_flag_hidden) (bits? flags +cwb_layer_flag_locked))
				(defq layer_index (!))
				(each! (lambda (item)
						(when (and (not found) (defq box (cwb-box item)) (vec-collide-boxes-2d local box))
							(defq hit :nil)
							(cwb-walk (list item) m (lambda (shape sm)
									(and (not hit) (cwb-shape-hit? shape sm x y tol) (setq hit shape))) near)
							(if hit (setq found (list item layer_index hit)))))
					(list items) -1 0)))
		(list (cwb-layers doc)) -1 0)
	found)

(defun cwb-shape-touch? (shape m box)
	; (cwb-shape-touch? shape m box) -> :t | :nil
	;does what a shape draws, its fill or its stroke, touch a box of the
	;space m puts it in: is in it, crosses it, or has it inside. Not the
	;box round the shape: a line that goes corner to corner of its box is
	;not touched by a box in one of the other corners
	(bind '(fills strokes sbox &ignore) (cwb-flat shape))
	(when sbox
		(bind '(sx sy sx1 sy1) (mat3x2-box sbox m))
		(bind '(bx by bx1 by1) (map (const n2q) box))
		(cond
			;nowhere near
			((or (> sx bx1) (< sx1 bx) (> sy by1) (< sy1 by)) :nil)
			;all of it in the box
			((and (>= sx bx) (>= sy by) (<= sx1 bx1) (<= sy1 by1)) :t)
			(:t (defq fills (cwb-mat-paths m fills) strokes (cwb-mat-paths m strokes)
					mid (path (* 0.5 (+ bx bx1)) (* 0.5 (+ by by1))))
				(or
					;an edge of what is drawn crosses the box, or ends in it
					(some (lambda (p)
							(defq n (length p) hit :nil i 0)
							(when (>= n 4)
								(defq px (elem-get p (- n 2)) py (elem-get p (dec n)))
								(while (and (not hit) (< i n))
									(defq x (elem-get p i) y (elem-get p (inc i)))
									(if (vec-collide-line-box-2d px py x y bx by bx1 by1) (setq hit :t))
									(setq px x py y i (+ i 2))))
							hit) (cat fills strokes))
					;or the box is inside it, no edge near
					(and (nempty? fills) (vec-point-in-polygon mid fills
							(if (eql (elem-get shape +cwb_rule) :evenodd) +winding_odd_even +winding_none_zero)))
					(and (nempty? strokes) (vec-point-in-polygon mid strokes +winding_none_zero)))))))

(defun cwb-touch-box (doc box &optional m)
	; (cwb-touch-box doc box [m]) -> ((item layer_index) ...)
	;the items of the layers that a box touches, as a box dragged out to
	;select has it: an item any shape of which is in it, crosses it or has
	;it inside. Not those of a layer that is hidden or locked. Only an item
	;whose box is near it is looked into, (cwb-walk)
	(setd m +mat3x2_unity)
	(defq out (list) near (map (const n2q) box)
		local (if (eql m +mat3x2_unity) near (mat3x2-box near (mat3x2-invert m))))
	(each (lambda ((name flags items))
			(unless (or (bits? flags +cwb_layer_flag_hidden) (bits? flags +cwb_layer_flag_locked))
				(defq layer_index (!))
				(each (lambda (item)
						(defq hit :nil)
						(and (defq ib (cwb-box item)) (vec-collide-boxes-2d local ib)
							(cwb-walk (list item) m (lambda (shape sm)
									(and (not hit) (cwb-shape-touch? shape sm box) (setq hit :t))) near))
						(if hit (push out (list item layer_index))))
					items)))
		(cwb-layers doc))
	out)

(defun cwb-in-box (doc box &optional m)
	; (cwb-in-box doc box [m]) -> ((item layer_index) ...)
	;the items of the layers that are wholly in a box, as a drag round
	;them has it, not those of a layer that is hidden or locked
	(setd m +mat3x2_unity)
	(defq out (list))
	(each (lambda ((name flags items))
			(unless (or (bits? flags +cwb_layer_flag_hidden) (bits? flags +cwb_layer_flag_locked))
				(defq layer_index (!))
				(each (lambda (item)
						(when (defq ib (cwb-bounds (list item) m))
							(and (>= (first ib) (first box)) (>= (second ib) (second box))
								(<= (third ib) (third box)) (<= (elem-get ib 3) (elem-get box 3))
								(push out (list item layer_index)))))
					items)))
		(cwb-layers doc))
	out)
