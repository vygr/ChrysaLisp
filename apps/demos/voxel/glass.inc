;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; panes of glass that break. One is whole and stays in its frame till what
; is quick comes at it, and is then so many shards, that go where what hit it
; sends them and break again as they land hard. The breaking and the lying
; down is what lib/wreck does with a building: a pane is a mass of it, a
; shard a section, a bit a leaf.
;
; What a pane breaks into is worked out once, a kit, for all of a size. To
; what meets it a piece is a box; what is seen is that with its corners put
; a little out, those of pieces side by side the same, so a pane just broken
; is as whole as it was but for its cracks.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/wreck/wreck.inc")
(import "lib/wreck/tree.inc")
(import "lib/nest/shape.inc")

;a kit: its tree, (wreck-tree), the shapes of a pane, of its shards and then
;of the bits, and how many bits a shard is
(enums +kit 0
	(enum tree shapes bits))
;a pane known to a glass: the number of its first shape, and its kit
(enums +pane 0
	(enum first kit))

(defq
	;a metre in voxels, as (Wreck) :scale has it, how heavy a voxel is, as what is
	;let go in ./tumble.inc is, by half its size, and how hard a shard lands to
	;break, a bit never does
	+glass_unit (n2d 40) +glass_heavy +double_1/8 +glass_breaks (n2d 150) +glass_never (n2d 1000000)
	;how far under the world one is gone
	+glass_lost (n2d 256)
	;how fast what comes at a pane does to break it, straight at it
	+glass_strikes (n2d 60)
	;how far the corners of a shard are put out, of the room there is, how much
	;nearer to one end of a side the corner of a bit is, and how big what a shard
	;is cut by is
	+glass_out (n2d 0.24) +glass_off (n2d 0.16) +glass_cut 160)

(defun glass-off (i j k)
	; (glass-off i j k) -> double
	;-1 to 1, the same for the same three
	(- (* (rnd-hash-unit (rnd-hash i j k)) +double_2) +double_1))

(defun glass-corner (across up i j out)
	; (glass-corner across up i j out) -> (x y)
	;where the corner of the shards is that is i along and j up, of a pane cut
	;at these, its edges first and last, that much of the room there is put out
	;at most: one at an edge stays on it
	(map (lambda (cuts k axis)
			(defq at (elem-get cuts k))
			(if (< 0 k (dec (length cuts)))
				(+ at (* (glass-off i j axis) out (min (- at (elem-get cuts (dec k))) (- (elem-get cuts (inc k)) at))))
				at))
		(list across up) (list i j) '(0 1)))

(defun glass-spot (across up a b out)
	; (glass-spot across up a b out) -> (x y)
	;the same of the corners of bits, two to a shard each way: those between two
	;corners of a shard are on the side they are the ends of
	(defq spot (lambda (a b) (glass-corner across up (/ a 2) (/ b 2) out))
		mix (lambda (p q k) (map (# (+ %0 (* (- %1 %0) k))) p q)) k (+ +double_1/2 (* +glass_off (glass-off a b 2))))
	(case (+ (logand a 1) (* 2 (logand b 1)))
		(0 (spot a b))
		(1 (mix (spot (dec a) b) (spot (inc a) b) k))
		(2 (mix (spot a (dec b)) (spot a (inc b)) k))
		(:t (mix (mix (spot (dec a) (dec b)) (spot (inc a) (inc b)) k) (mix (spot (inc a) (dec b)) (spot (dec a) (inc b)) k) +double_1/2))))

(defun glass-box (corners thick)
	; (glass-box ((x y) ...) thick) -> (lo hi)
	;the box a piece of four corners, round from the lowest, is to what meets it:
	;each side half way between the ends of that side, so it is where the next's is
	(bind '((ax ay) (bx by) (cx cy) (dx dy)) corners)
	(map (# (nums-scale %0 +double_1/2)) (list (doubles (+ ax dx) (+ ay by) (* thick +double_-2)) (doubles (+ bx cx) (+ cy dy) (* thick +double_2)))))

(defun glass-shape (corners mid thick stuff)
	; (glass-shape ((x y) ...) mid thick stuff) -> shape
	;what is seen of one, from the middle of its box: the box round it, and that
	;cut along each side of it that is not one of that
	(defq spots (map (lambda ((x y)) (list (- x (first mid)) (- y (second mid)))) corners) xs (map (const first) spots) ys (map (const second) spots)
		x0 (reduce min xs) x1 (reduce max xs) y0 (reduce min ys) y1 (reduce max ys) parts (list))
	(each (lambda ((ax ay))
			(bind '(bx by) (elem-get spots (% (inc (!)) 4)))
			(defq dx (- bx ax) dy (- by ay) long (sqrt (+ (* dx dx) (* dy dy))) nx (/ (neg dy) long) ny (/ dx long) far (const (n2d +glass_cut)))
			(unless (or (= dx +double_0) (= dy +double_0))
				(push parts (nest-part +nest_kind_box stuff (list +glass_cut +glass_cut 4) (list (+ (/ (+ ax bx) +double_2) (* nx far)) (+ (/ (+ ay by) +double_2) (* ny far)) 0)
					+nest_join_both :nil (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) (atan2 ny nx))))))
		spots)
	(apply (const nest-shape) (cat (list (nest-part +nest_kind_box stuff (list (/ (- x1 x0) +double_2) (/ (- y1 y0) +double_2) thick) (list (/ (+ x0 x1) +double_2) (/ (+ y0 y1) +double_2) 0))) parts)))

(defun glass-kit (stuffs thick across up)
	; (glass-kit (stuff ...) thick across up) -> kit
	;a pane, half as thick as that, about its middle and facing z, cut into shards
	;at these, doubles from its one edge to its other, and each of those into four.
	;Of one stuff it breaks where it may, of more, one to a shard along then up, no
	;more than a shape has parts, where they meet, as a window is leaded
	(defq nx (dec (length across)) ny (dec (length up)) one (= (length stuffs) 1) out (if one +glass_out +double_0) shards (list) bits (list) secs (list)
		zero (const (doubles +double_0 +double_0 +double_0))
		round (lambda (a b step) (list (glass-spot across up a b out) (glass-spot across up (+ a step) b out) (glass-spot across up (+ a step) (+ b step) out) (glass-spot across up a (+ b step) out)))
		piece (lambda (shapes a b step stuff)
			(defq corners (round a b step) box (glass-box corners thick))
			(push shapes (glass-shape corners (nums-scale (nums-add (first box) (second box)) +double_1/2) thick stuff))
			box)
		pane (lambda (stuff (x0 y0 &ignore) (x1 y1 &ignore))
			(nest-part +nest_kind_box stuff (list (/ (- x1 x0) +double_2) (/ (- y1 y0) +double_2) thick) (list (/ (+ x0 x1) +double_2) (/ (+ y0 y1) +double_2) 0))))
	(times (* nx ny)
		(defq a (* 2 (% (!) nx)) b (* 2 (/ (!) nx)) leaves (list) stuff (elem-get stuffs (if one 0 (!))) box (piece shards a b 2 stuff))
		(times 4
			(bind '(lo hi) (piece bits (+ a (logand (!) 1)) (+ b (/ (!) 2)) 1 stuff))
			(push leaves (list :bit '() 0 lo hi '() '() (list :bit (wreck-inst lo (quat-unity) (nums-sub hi lo) +double_0 +double_0 zero +double_0 +double_0 +double_0 +double_0)))))
		(push secs (list :shard '() 0 (first box) (second box) leaves '() (map (lambda (_) (nums -1 -1 -1 -1 -1 -1)) leaves))))
	(defq tree (wreck-tree (list (list :pane '() 0 zero zero (list (list :storey '() 0 zero zero secs))))
		(list (list 1 0 (map (lambda (sec) (bind '(lo hi) (slice sec +built_lo +built_parts)) (list (nums-scale (nums-add lo hi) +double_1/2) (nums-sub hi lo) lo)) secs) nx ny))))
	;how it is seen far off, not at all
	(push (first (third tree)) (floats))
	(bind '(keys names flat snames) tree)
	(list (list keys names '() flat snames)
		(cat (list (if one (nest-shape (pane (first stuffs) (list (first across) (first up)) (list (last across) (last up))))
			(apply (const nest-shape) (map (lambda (stuff sec) (pane stuff (elem-get sec +built_lo) (elem-get sec +built_hi))) stuffs secs)))) shards bits) 4))

(defclass Glass (physics falls) (Wreck :nil 0 :nil :nil physics)
	; (Glass physics falls) -> glass
	;the panes of a world of the app's, none yet, that falls so
	(.-> this (:scale +glass_unit +glass_heavy +glass_breaks +glass_never) (:floor :things +glass_lost) (:gravity falls))
	(def this :panes (list) :ground +double_0 :lying :nil)

	(defmethod :steep () +double_0)

	(defmethod :rested (thing rec small)
		;what lies is seen as it is, not with others: nothing kept of it
		(def this :rubble (Fmap 31))
		(elem-set rec +rec_rubble :nil)
		this)

	(defmethod :lies_on (types)
		; (. glass :lies_on types) -> glass
		;what else of the world, by its types, holds what lies on it
		(def this :fixed_types (logior types (get :fixed_types this)))
		this)

	(defmethod :kit (kit from)
		; (. glass :kit kit from) -> d
		;panes of a kit known, the first of its shapes numbered so
		(defq d (. this :mass (first kit)))
		(push (get :panes this) (list from kit))
		d)

	(defmethod :which (thing)
		; (. glass :which thing) -> num
		;the number of a piece's shape
		(enum-bind +rec (elem-get (get :recs this) thing) rung slot)
		(bind '(from (& shapes bits)) (elem-get (get :panes this) (third slot)))
		(defq shards (/ (dec (length shapes)) (inc bits)))
		(+ from 1 (if (= rung +rung_leaf) (+ shards (second slot)) (/ (first (elem-get slot +wreck_node_leaves)) bits))))

	(defmethod :middle (thing)
		; (. glass :middle thing) -> doubles
		;where the middle of a piece is in the pane it is of
		(elem-get (elem-get (get :recs this) thing) +rec_origin))

	(defmethod :of (thing)
		; (. glass :of thing) -> num
		;the number its pane was given, (:loose)
		(elem-get (elem-get (get :recs this) thing) +rec_id))

	(defmethod :struck? (thing at vel half dt)
		; (. glass :struck? thing at vel half dt) -> :t | :nil
		;is a pane come at in dt by what is at a place, going so, half the box
		;round it that, hard enough to break
		(defq mover (. (get :world this) :mover) back (quat-conj (. mover :turned thing)) dims (elem-get (elem-get (get :recs this) thing) +rec_dims))
		(bind '(x y z) (quat-vec3-rot back (nums-sub at (. mover :place thing))))
		(bind '(vx vy vz) (quat-vec3-rot back vel))
		(bind '(hx hy hz) (nest-turned-half back half))
		(defq closing (if (> z +double_0) (neg vz) vz) off (- (abs z) hz (* (third dims) +double_1/2)))
		(and (> closing +glass_strikes) (<= off (* closing dt))
			(progn (defq t (/ (max off +double_0) closing))
				(and (< (abs (+ x (* vx t))) (+ hx (* (first dims) +double_1/2))) (< (abs (+ y (* vy t))) (+ hy (* (second dims) +double_1/2)))))))

	(defmethod :stir (thing)
		; (. glass :stir thing)
		;a piece that lies let go of again
		(wreck-wake this thing (elem-get (get :recs this) thing) (const (doubles +double_0 +double_0 +double_0))))

	(defmethod :take_out (thing)
		; (. glass :take_out thing)
		;one no more of the world
		(wreck-gone this thing (elem-get (get :recs this) thing)))

	(defmethod :on (dt)
		; (. glass :on dt)
		;the world on by dt, and what is broken in it
		(if (empty? (get :moving this)) (. (get :world this) :step dt))
		(. this :step dt (+ (get :now this) dt))
		(clear (get :dusted this))))
