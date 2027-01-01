;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a ray meets of the things of a nest, ./nest.inc: gone through as
; ./names.inc says, and of each thing whose box is met its shape,
; ./shape.shader, in a space of its own, so one moved or turned is a few
; numbers sent and its shape is none the wiser.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shape.shader")

(defbuffer nest_rows :float :read)

;rows a ray looks at at the most, steps it takes at one thing, and how near
;is on it, that much more the further the ray has come
(defconst nest_looks 4096 nest_steps 128 nest_near 0.002 nest_wider 0.0002
	;how near is on it for one that has used up its steps, as one along a hollow may
	nest_spent 0.1
	;how many rounds of a world that goes round a ray goes through at the most, and by how
	;little two sides are gone over at the once
	nest_rounds 8 nest_over_side 0.001
	;how many times over a ray may come out of what is cut from a solid and still be in it
	nest_cuts 32
	;how many steps a ray takes at the most through what is glass and hollow
	nest_through 32
	;and how many more bring one that has come out of it back onto it
	nest_onto 3
	;how little of a part a ray goes through that is none of it, as where a cut ends with it
	nest_sliver 0.01)

(defun nest-four :vec4 (:int at)
	(vec4 (elem-get nest_rows at) (elem-get nest_rows (+ at 1)) (elem-get nest_rows (+ at 2)) (elem-get nest_rows (+ at 3))))

;how far along a way a ray goes into a box and comes out, one over the way
(defun nest-span :vec2 (:vec3 from over lo hi)
	(defq a (* (- lo from) over) b (* (- hi from) over) in (min a b) out (max a b))
	(vec2 (max (:x in) (max (:y in) (:z in))) (min (:x out) (min (:y out) (:z out)))))

(defun nest-over :vec3 (:vec3 way)
	(defq least "0.000001")
	(/ 1.0 (vec3 (if (< (abs (:x way)) least) least (:x way)) (if (< (abs (:y way)) least) least (:y way)) (if (< (abs (:z way)) least) least (:z way)))))

;how far round the world goes each way, 0 a way it does not
(defun nest-around :vec3 ()
	(:xyz (nest-four +nest_round_at)))

;a place, or a way from one to another, where it is in the one round there is, about 0
(defun nest-home :vec3 (:vec3 p round)
	(- p (* round (floor (+ (/ p (max round (vec3 1.0))) 0.5)))))

;how far a ray from a place in that goes till it is over the side, by one way and by all
(defun nest-side-by :float (:float at over round)
	(if (> round 0.0) (* (- (if (< over 0.0) (* -0.5 round) (* 0.5 round)) at) over) 1000000.0))

(defun nest-leave :float (:vec3 at over round)
	(+ nest_over_side (max 0.0 (min (nest-side-by (:x at) (:x over) (:x round)) (min (nest-side-by (:y at) (:y over) (:y round)) (nest-side-by (:z at) (:z over) (:z round)))))))

;where a ray goes on from in the next round, so far on, (nest-leave): in by the other side of
;each way it has gone over one, put there and not worked out, as a ray that goes all but
;along a side is over it by less than a float has, and would never be
(defun nest-next-by :float (:float at to over round leave)
	(if (and (> round 0.0) (<= (nest-side-by at over round) leave)) (if (< over 0.0) (* 0.5 round) (* -0.5 round)) to))

(defun nest-next :vec3 (:vec3 at way over round :float leave)
	(defq to (+ at (* way leave)))
	(vec3 (nest-next-by (:x at) (:x to) (:x over) (:x round) leave) (nest-next-by (:y at) (:y to) (:y over) (:y round) leave) (nest-next-by (:z at) (:z to) (:z over) (:z round) leave)))

;how far a place, from its middle, is off a shape that is whole, below 0 in it: a ball,
;or a box whose edges are round
(defun whole-off :float (:vec3 p half :bool ball :float round)
	(if ball (return (- (length p) (:x half))))
	(defq d (- (abs p) (- half (vec3 round))))
	(- (+ (length (max d (vec3 0.0))) (min (max (:x d) (max (:y d) (:z d))) 0.0)) round))

;how far along a way, from in to out, a ray meets one, below 0 if it does not
(defun whole-met :float (:vec3 p w half :bool ball :float round in out)
	(when ball
		(defq mid (- (dot p w)) deep (- (* (:x half) (:x half)) (dot (+ p (* w mid)) (+ p (* w mid)))))
		(if (< deep 0.0) (return -1.0))
		(defq reach (sqrt deep) along (max in (- mid reach)))
		(return (if (> along (min out (+ mid reach))) -1.0 along)))
	;in its box is in it, but by the edges, that are round
	(if (> in out) (return -1.0))
	(if (<= round 0.0) (return in))
	(defq along in off 0.0)
	(for (n 0 nest_steps)
		(setq off (whole-off (+ p (* w along)) half :nil round))
		(if (< off (+ nest_near (* along nest_wider))) (return along))
		(setq along (+ along off))
		(if (> along out) (return -1.0)))
	(if (< off nest_spent) along -1.0))

;from where to where on a line, of so much of it, a t t + 2 b t + c is not over 0. Where a is
;below 0 that is one piece of it only by what so much is of
(defun nest-curve :vec2 (:float a b c in out)
	(when (< (abs a) "0.0000001")
		(if (< (abs b) "0.0000001") (return (if (> c 0.0) (vec2 1.0 -1.0) (vec2 in out))))
		(defq at (/ (* -0.5 c) b))
		(return (if (> b 0.0) (vec2 in (min out at)) (vec2 (max in at) out))))
	(defq deep (- (* b b) (* a c)))
	(if (< deep 0.0) (return (if (> a 0.0) (vec2 1.0 -1.0) (vec2 in out))))
	(defq root (sqrt deep) one (/ (- (- b) root) a) two (/ (- root b) a) low (min one two) high (max one two))
	(cond
		((> a 0.0) (vec2 (max in low) (min out high)))
		((> low in) (vec2 in (min out low)))
		(:t (vec2 (max in high) out))))

;where a ray goes into a part and where out, the first over the last if it does not
(defun part-span :vec2 (:vec3 p w :int at)
	(defq kind (int (elem-get nest_shapes at)) size (:xyz (shape-four (+ at +nest_part_size_x))) turn (shape-four (+ at +nest_part_turn_w))
		q (quatw-back turn (- p (:xyz (shape-four (+ at +nest_part_x))))) v (quatw-back turn w)
		half (cond
			((= kind +nest_kind_ball) (vec3 (:x size)))
			((= kind +nest_kind_rod) (:xyx size))
			((= kind +nest_kind_cone) (vec3 (max (:x size) (:z size)) (:y size) (max (:x size) (:z size))))
			(:t size))
		span (nest-span q (nest-over v) (- half) half) in (:x span) out (:y span))
	(if (or (= kind +nest_kind_box) (> in out)) (return span))
	(cond
		((= kind +nest_kind_ball) (nest-curve (dot v v) (dot q v) (- (dot q q) (* (:x size) (:x size))) in out))
		((= kind +nest_kind_rod) (nest-curve (dot (:xz v) (:xz v)) (dot (:xz q) (:xz v)) (- (dot (:xz q) (:xz q)) (* (:x size) (:x size))) in out))
		((= kind +nest_kind_cone)
			;how big round it is where the ray begins, and how much more for so far on
			(defq lean (/ (- (:z size) (:x size)) (* 2.0 (:y size))) round (+ (* 0.5 (+ (:x size) (:z size))) (* lean (:y q))) more (* lean (:y v)))
			(nest-curve (- (dot (:xz v) (:xz v)) (* more more)) (- (dot (:xz q) (:xz v)) (* more round)) (- (dot (:xz q) (:xz q)) (* round round)) in out))
		((= kind +nest_kind_ellipsoid)
			(defq to (/ q size) by (/ v size))
			(nest-curve (dot by by) (dot to by) (- (dot to to) 1.0) in out))
		;a wedge, by its slope
		(:t (nest-curve 0.0 (* 0.5 (+ (* (:y v) (:z size)) (* (:z v) (:y size)))) (+ (* (:y q) (:z size)) (* (:z q) (:y size))) in out))))

;the nearest a ray is in any part of a shape, no nearer than from, no further than best
(defun parts-in :float (:vec3 p w :int at :float from best)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq span (part-span p w (+ at +nest_shape_size (* n +nest_part_size))))
		(if (and (<= (:x span) (:y span)) (> (:y span) (+ from nest_sliver))) (setq best (min best (max from (:x span))))))
	best)

;where a ray is in every one of the parts of a shape, from and to, the first over the last if it
;never is, and by which of them it goes in, and out
(defun shared-span :vec4 (:vec3 p w :int at)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))) got (vec4 -100000.0 100000.0 0.0 0.0))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq from (+ at +nest_shape_size (* n +nest_part_size)) span (part-span p w from))
		(if (> (:x span) (:y span)) (return (vec4 1.0 -1.0 0.0 0.0)))
		(if (> (:x span) (:x got)) (setq got (vec4 (:x span) (:y got) (float from) (:w got))))
		(if (< (:y span) (:y got)) (setq got (vec4 (:x got) (:y span) (:z got) (float from)))))
	got)

;the way out of a part at a place on it
(defun part-out :vec3 (:vec3 p :int at)
	(defq kind (int (elem-get nest_shapes at)) size (:xyz (shape-four (+ at +nest_part_size_x))) turn (shape-four (+ at +nest_part_turn_w))
		q (quatw-back turn (- p (:xyz (shape-four (+ at +nest_part_x))))) side (vec3 (if (< (:x q) 0.0) -1.0 1.0) (if (< (:y q) 0.0) -1.0 1.0) (if (< (:z q) 0.0) -1.0 1.0))
		d (- (abs q) size) flat_off (max (length (:xz q)) nest_near) out (vec3 0.0 (:y side) 0.0))
	(cond
		((= kind +nest_kind_ball) (setq out q))
		((= kind +nest_kind_ellipsoid) (setq out (/ q (* size size))))
		((= kind +nest_kind_rod) (if (> (- flat_off (:x size)) (:y d)) (setq out (vec3 (:x q) 0.0 (:z q)))))
		((= kind +nest_kind_cone)
			;its side, as far off as it leans, or an end
			(defq lean (/ (- (:z size) (:x size)) (* 2.0 (:y size))) off (/ (- flat_off (+ (* 0.5 (+ (:x size) (:z size))) (* lean (:y q)))) (sqrt (+ 1.0 (* lean lean)))))
			(if (> off (:y d)) (setq out (vec3 (/ (:x q) flat_off) (- lean) (/ (:z q) flat_off)))))
		(:t (defq slope (/ (+ (* (:y q) (:z size)) (* (:z q) (:y size))) (length (:yz size))) most (max (:x d) (max (:y d) (:z d))))
			(cond
				((and (= kind +nest_kind_wedge) (> slope most)) (setq out (vec3 0.0 (:z size) (:y size))))
				((>= (:x d) most) (setq out (vec3 (:x side) 0.0 0.0)))
				((< (:y d) most) (setq out (vec3 0.0 0.0 (:z side)))))))
	(quatw-turn turn (normalize out)))

;which part of a shape has a place nearest to its outside, by where it begins, and how far
;off that is, if that is nearer than what was had
(defun parts-by :vec2 (:vec3 p :int at :vec2 had)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq from (+ at +nest_shape_size (* n +nest_part_size)) off (abs (part-off p from)))
		(if (< off (:y had)) (setq had (vec2 (float from) off))))
	had)

;how far along a way, on from one place and no further than so far, a ray goes in by a side of
;one that is turned, or out of it by one, below 0 if it does not. A place on it that is in it is
;met there and then, if it is to go in. The side it goes in by of a band is known by the sign of
;how its sum changes, so what is hollow is no more to do than what is not
(defconst turned_leave 0.001)
(defun turned-met :float (:vec3 p w :int at :float from most :bool goes_in)
	(defq bands (int (elem-get nest_shapes (+ at +nest_shape_parts))) row (+ at +nest_shape_size) best most got -1.0 sense (if goes_in 1.0 -1.0)
		flat_way (dot (:xz w) (:xz w)) flat_on (dot (:xz p) (:xz w)) flat_off (dot (:xz p) (:xz p)) up (:y w) over (if (< (abs up) "0.000001") "1000000.0" (/ 1.0 up))
		begin (+ (:y p) (* up from)) below -1.0)
	(for (n 0 +nest_bands_most)
		(if (> n bands) (break))
		(defq last (= n bands) lo (if last (vec4 0.0) (shape-four row)) curve (if last 0.0 (elem-get nest_shapes (+ row +nest_band_curve)))
			;the side between it and the one under it, where one is further out than the other
			low (if last (elem-get nest_shapes (+ (- row +nest_band_size) +nest_band_high)) (:x lo)) here (if last -1.0 (:z lo)) along (* (- low (:y p)) over))
		;one that begins at the very height of a flat of it meets it there: its top is the top of its box
		(if (and goes_in (< (abs (- low begin)) nest_near)) (setq along (max along from)))
		(when (and (> (abs (- here below)) nest_near) (and (if goes_in (>= along from) (> along from)) (< along best)))
			(defq r (+ flat_off (* along (+ (* 2.0 flat_on) (* along flat_way)))) ahead (if (> up 0.0) here below) behind (if (> up 0.0) below here))
			(if (if goes_in (and (< behind r) (<= r ahead)) (and (< ahead r) (<= r behind))) (setq best along got along)))
		(if last (break))
		(defq high (:y lo) at_low (* (- low (:y p)) over) at_high (* (- high (:y p)) over))
		;no further, if the ray is never as high as it is while it is wanted
		(when (and (<= (min at_low at_high) best) (>= (max at_low at_high) from))
			(defq t (- (:y p) low) a (- flat_way (* curve up up)) b (- flat_on (* 0.5 up (+ (:w lo) (* 2.0 curve t)))) c (- flat_off (+ (:z lo) (* t (+ (:w lo) (* t curve)))))
				deep (- (* b b) (* a c)))
			(if (and goes_in (and (and (<= low begin) (< begin high)) (< (+ c (* from (+ (* 2.0 b) (* from a)))) 0.0))) (return from))
			(when (>= deep 0.0)
				(defq root (* sense (sqrt deep)) hit (if (>= (* b sense) 0.0) (if (= a 0.0) -1.0 (/ (- (- b) root) a)) (/ c (- root b))) y (+ (:y p) (* up hit)))
				(if (and (and (> hit from) (< hit best)) (and (<= low y) (<= y high))) (setq best hit got hit))))
		(defq all (- high low))
		(setq below (+ (:z lo) (* all (+ (:w lo) (* all curve)))) row (+ row +nest_band_size)))
	got)

;the way out of one that is turned at a place on it: of the band, or the side between two, it is nearest
(defun turned-out :vec3 (:vec3 p :int at)
	(defq bands (int (elem-get nest_shapes (+ at +nest_shape_parts))) row (+ at +nest_shape_size) flat_off (dot (:xz p) (:xz p)) round (sqrt flat_off) near 100000.0 out (vec3 0.0 1.0 0.0) below -1.0)
	(for (n 0 +nest_bands_most)
		(if (> n bands) (break))
		(defq last (= n bands) lo (if last (vec4 0.0) (shape-four row)) curve (if last 0.0 (elem-get nest_shapes (+ row +nest_band_curve)))
			low (if last (elem-get nest_shapes (+ (- row +nest_band_size) +nest_band_high)) (:x lo)) here (if last -1.0 (:z lo)) by (abs (- (:y p) low)))
		(if (and (> (abs (- here below)) nest_near) (and (< by near) (and (< (min here below) (+ flat_off nest_near)) (< (- flat_off nest_near) (max here below)))))
			(setq near by out (vec3 0.0 (if (< here below) 1.0 -1.0) 0.0)))
		(if last (break))
		(defq high (:y lo) all (- high low) up (- (clamp (:y p) low high) low) square (max 0.0 (+ (:z lo) (* up (+ (:w lo) (* up curve))))) lean (+ (:w lo) (* 2.0 up curve))
			far_out (+ round (sqrt square)) beside (+ (/ (abs (- flat_off square)) (sqrt (+ (* far_out far_out) (* lean lean) "0.000001"))) (abs (- (:y p) (+ low up)))))
		(if (< beside near) (setq near beside out (vec3 (* 2.0 (:x p)) (- lean) (* 2.0 (:z p)))))
		(setq below (+ (:z lo) (* all (+ (:w lo) (* all curve)))) row (+ row +nest_band_size)))
	(if (< (dot out out) "0.0000001") (vec3 0.0 1.0 0.0) (normalize out)))

;how far in from the edge of one that is turned, as it is seen along a way, a ray that goes
;through it is: in the band where that is the most, at where it is nearest the middle, or its top
(defun turned-edge :float (:vec3 p w :int at)
	(defq bands (int (elem-get nest_shapes (+ at +nest_shape_parts))) row (+ at +nest_shape_size) flat_way (dot (:xz w) (:xz w)) flat_on (dot (:xz p) (:xz w)) flat_off (dot (:xz p) (:xz p))
		up (:y w) over (if (< (abs up) "0.000001") "1000000.0" (/ 1.0 up)) nearest (/ (- flat_on) (max flat_way "0.000001")) edge 0.0
		head (elem-get nest_shapes (+ row (* (- bands 1) +nest_band_size) +nest_band_high)))
	(for (n 0 +nest_bands_most)
		(if (>= n bands) (break))
		(defq lo (shape-four row) curve (elem-get nest_shapes (+ row +nest_band_curve)) one (* (- (:x lo) (:y p)) over) two (* (- (:y lo) (:y p)) over)
			along (clamp nearest (min one two) (max one two)) y (clamp (+ (:y p) (* up along)) (:x lo) (:y lo)) t (- y (:x lo)) square (max 0.0 (+ (:z lo) (* t (+ (:w lo) (* t curve))))) lean (+ (:w lo) (* 2.0 t curve))
			r (max 0.0 (+ flat_off (* along (+ (* 2.0 flat_on) (* along flat_way))))) both (+ (sqrt r) (sqrt square)))
		(setq edge (max edge (min (- head y) (/ (- square r) (sqrt (+ (* both both) (* lean lean) "0.000001"))))) row (+ row +nest_band_size)))
	edge)

;the way out of a shape that is met by its spans, at a place on it: of the part whose
;outside it is on, or into that if it is cut
(defun spans-out :vec3 (:vec3 p :int at)
	(if (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_turned) (return (turned-out p at)))
	(defq had (vec2 0.0 100000.0) cut 0.0)
	(if (> (elem-get nest_shapes (+ at +nest_shape_parts)) 0.5) (return (part-out p (int (:x (parts-by p at had))))))
	(defq adds (int (elem-get nest_shapes (+ at +nest_shape_size +nest_solid_adds))) rows (+ adds (int (elem-get nest_shapes (+ at +nest_shape_size +nest_solid_cuts))))
		begin (+ at +nest_shape_size +nest_solid_size) row 0)
	(for (n 0 +nest_solid_looks)
		(if (>= row rows) (break))
		(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)))
		(cond
			((> (box-off p (:xyz lo) (:xyz hi)) nest_spent) (setq row (+ (int (:w lo)) (if (< row adds) 0 adds))))
			(:t (when (> (:w hi) 0.5)
					(defq got (parts-by p (+ at (int (:w hi)) -1) had))
					(if (< (:y got) (:y had)) (setq had got cut (if (< row adds) 0.0 1.0))))
				(setq row (+ row 1)))))
	(if (> (:x had) 0.5) (* (- 1.0 (* 2.0 cut)) (part-out p (int (:x had)))) (vec3 0.0 1.0 0.0)))

;the furthest a ray is on, from one place on it, before it is out of all the parts of a shape
;it is in there, that place if it is in none
(defun parts-out :float (:vec3 p w :int at :float from)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq span (part-span p w (+ at +nest_shape_size (* n +nest_part_size))))
		(if (and (<= (:x span) from) (< from (:y span))) (setq from (:y span))))
	from)

;how far along a way, no further than so far, a ray meets a shape that is met by its spans,
;below 0 if it does not: on to where it is in what is put together, out of all that is cut
;there, and that again till there is nothing cut where it is
(defun spans-met :float (:vec3 p w :int at :float most)
	(when (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_shared)
		(defq in_all (shared-span p w at) begins (max 0.0 (:x in_all)))
		(return (if (or (> begins (min most (:y in_all))) (<= (:y in_all) nest_sliver)) -1.0 begins)))
	(if (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_turned) (return (turned-met p w at 0.0 most :t)))
	(when (> (elem-get nest_shapes (+ at +nest_shape_parts)) 0.5)
		(defq got (parts-in p w at 0.0 (+ most 1.0)))
		(return (if (> got most) -1.0 got)))
	(defq over (nest-over w) adds (int (elem-get nest_shapes (+ at +nest_shape_size +nest_solid_adds))) rows (+ adds (int (elem-get nest_shapes (+ at +nest_shape_size +nest_solid_cuts))))
		begin (+ at +nest_shape_size +nest_solid_size) along 0.0 row 0)
	(for (turn 0 nest_cuts)
		(defq best (+ most 1.0))
		(setq row 0)
		(for (n 0 +nest_solid_looks)
			(if (>= row adds) (break))
			(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)) span (nest-span p over (:xyz lo) (:xyz hi)))
			(cond
				((or (> (:x span) (:y span)) (or (< (:y span) along) (> (:x span) best))) (setq row (int (:w lo))))
				(:t (setq row (+ row 1))
					(if (> (:w hi) 0.5) (setq best (parts-in p w (+ at (int (:w hi)) -1) along best))))))
		(if (> best most) (return -1.0))
		(setq along best row adds)
		(for (n 0 +nest_solid_looks)
			(if (>= row rows) (break))
			(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)) span (nest-span p over (:xyz lo) (:xyz hi)))
			(cond
				((or (> (:x span) along) (< (:y span) along)) (setq row (+ adds (int (:w lo)))))
				(:t (setq row (+ row 1))
					(if (> (:w hi) 0.5) (setq along (parts-out p w (+ at (int (:w hi)) -1) along))))))
		(if (<= along best) (return along)))
	along)

;how far along a way, from in to out, a ray meets a thing, below 0 if it does not
(defun thing-met :float (:vec3 from way :int at :float in out)
	(defq on (nest-four at) turn (nest-four (+ at +nest_thing_turn_w)) big (elem-get nest_rows (+ at +nest_thing_big)) shape (int (:w on))
		p (/ (quatw-back turn (- from (:xyz on))) big) w (quatw-back turn way)
		mid (shape-four shape) half (shape-four (+ shape +nest_shape_half_x))
		;by its own box, that is turned as it is
		span (nest-span p (nest-over w) (- (:xyz mid) (:xyz half)) (+ (:xyz mid) (:xyz half)))
		along (max (/ in big) (:x span)) end (min (/ out big) (:y span)) off 0.0)
	(when (> (:w half) (+ 0.5 (float +nest_by_whole)))
		;from where it is in the box, so that a ray from far off is as exact
		(if (> along end) (return -1.0))
		(defq got (spans-met (+ p (* w along)) w shape (- end along)))
		(return (if (< got 0.0) -1.0 (* (+ along got) big))))
	(when (> (:w half) 0.5)
		(defq got (whole-met (- p (:xyz mid)) w (:xyz half) (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball)
			(elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round)) along end))
		(return (if (< got 0.0) -1.0 (* got big))))
	(for (n 0 nest_steps)
		(if (> along end) (return -1.0))
		(setq off (:x (shape-at (+ p (* w along)) shape)))
		(if (< off (+ nest_near (* along nest_wider))) (return (* along big)))
		(setq along (+ along off)))
	(if (< off nest_spent) (* along big) -1.0))

;how far in from the edge of a box, as it is seen along a way, a ray that meets it goes: an edge is
;where a side it could go in by is by one it could come out by, so where two boxes are
;against each other there is none
(defconst nest_deep 1000000.0)
(defun edge-pair :float (:vec2 a into out)
	(defq long (length a))
	(if (< long 0.001) (return nest_deep))
	(/ (min (+ (* (:y out) (:x a)) (* (:x into) (:y a))) (+ (* (:x out) (:y a)) (* (:y into) (:x a)))) long))
(defun box-edge :float (:vec3 p w half)
	(defq a (abs w) q (vec3 (if (< (:x w) 0.0) (- (:x p)) (:x p)) (if (< (:y w) 0.0) (- (:y p)) (:y p)) (if (< (:z w) 0.0) (- (:z p)) (:z p))) into (+ half q) out (- half q))
	(min (edge-pair (:xy a) (:xy into) (:xy out)) (min (edge-pair (:yz a) (:yz into) (:yz out)) (edge-pair (:xz a) (:xz into) (:xz out)))))

;the same of what is round about its y, by the slice of it the ray goes through: its side, that leans so
;much out for each so far up, and its ends
(defun round-edge :float (:vec3 q v :float big high lean)
	(defq long (length (:xz v)))
	(if (< long 0.001) (return (- big (length (:xz q)))))
	(defq over (/ (:xz v) long) on (dot (:xz q) over) up (- (:y q) (* (:y v) (/ on long))) round (+ big (* lean (clamp up (- high) high)))
		off (abs (- (* (:x q) (:y over)) (* (:z q) (:x over)))))
	(if (>= off round) (return 0.0))
	(defq half (vec2 (sqrt (- (* round round) (* off off))) high) at (vec2 on (if (< (:y v) 0.0) (- (:y q)) (:y q))))
	(min (/ (- round off) (sqrt (+ 1.0 (* lean lean)))) (edge-pair (vec2 long (abs (:y v))) (+ half at) (- half at))))

;the same of a part: of a box, a ball, a rod, a cone, or near enough of an ellipsoid. All in, of any other
(defun part-edge :float (:vec3 p w :int at)
	(defq kind (int (elem-get nest_shapes at)) size (:xyz (shape-four (+ at +nest_part_size_x))) turn (shape-four (+ at +nest_part_turn_w))
		q (quatw-back turn (- p (:xyz (shape-four (+ at +nest_part_x))))) v (quatw-back turn w))
	(cond
		((= kind +nest_kind_box) (box-edge q v size))
		((= kind +nest_kind_ball) (- (:x size) (length (- q (* v (dot q v))))))
		((= kind +nest_kind_rod) (round-edge q v (:x size) (:y size) 0.0))
		((= kind +nest_kind_cone) (round-edge q v (* 0.5 (+ (:x size) (:z size))) (:y size) (/ (- (:z size) (:x size)) (* 2.0 (:y size)))))
		((= kind +nest_kind_ellipsoid)
			(defq to (/ q size) by (normalize (/ v size)))
			(* (- 1.0 (length (- to (* by (dot to by))))) (min (:x size) (min (:y size) (:z size)))))
		(:t nest_deep)))

;the furthest in of those parts of a shape that a ray goes through
(defun parts-edge :float (:vec3 p w :int at)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))) edge 0.0)
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq part (+ at +nest_shape_size (* n +nest_part_size)) span (part-span p w part))
		(if (and (<= (:x span) (:y span)) (> (:y span) 0.0)) (setq edge (max edge (part-edge p w part)))))
	edge)

;the same of what is in every part: how far through it the ray goes, over how much less that is
;for each so far to the side, as the side it goes in by and the one it comes out by lean
(defun shared-edge :float (:vec3 p w :int at)
	(defq got (shared-span p w at))
	(if (>= (:x got) (:y got)) (return 0.0))
	(defq into (part-out (+ p (* w (:x got))) (int (:z got))) out (part-out (+ p (* w (:y got))) (int (:w got))) by_in (min -0.001 (dot into w)) by_out (max 0.001 (dot out w)))
	(/ (- (:y got) (:x got)) (max 0.001 (length (- (/ into by_in) (/ out by_out))))))

;the furthest in of those shapes of a solid, its rows from one to another, that a ray goes through
(defun rows-edge :float (:vec3 p w :int at first last)
	(defq over (nest-over w) begin (+ at +nest_shape_size +nest_solid_size) row first edge 0.0)
	(for (n 0 +nest_solid_looks)
		(if (>= row last) (break))
		(defq from (+ begin (* row +nest_size)) lo (shape-four from) hi (shape-four (+ from +nest_hi_x)) span (nest-span p over (:xyz lo) (:xyz hi)))
		(cond
			((or (> (:x span) (:y span)) (< (:y span) 0.0)) (setq row (+ first (int (:w lo)))))
			(:t (setq row (+ row 1))
				(if (> (:w hi) 0.5) (setq edge (max edge (parts-edge p w (+ at (int (:w hi)) -1))))))))
	edge)

;the same of a shape that is met by its spans, of one with some cut out of it by what that is cut from
(defun spans-edge :float (:vec3 p w :int at)
	(if (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_shared) (return (shared-edge p w at)))
	(if (= (int (elem-get nest_shapes (+ at +nest_shape_by))) +nest_by_turned) (return (turned-edge p w at)))
	(if (> (elem-get nest_shapes (+ at +nest_shape_parts)) 0.5) (return (parts-edge p w at)))
	(rows-edge p w at 0 (int (elem-get nest_shapes (+ at +nest_shape_size +nest_solid_adds)))))

;how much of a light that is wide, so much for each so far off, gone so far before, gets by a thing, 0 to 1, and how far on
;that is, from in to out. By how far in from its edge the ray is, or how near it was to what it
;is taken to by steps, over how wide the light is from there. A box is no softer than so much of how
;thick it is, or light would come by where thin ones are against each other, if it comes along there
(defun thing-lets :vec2 (:vec3 from way :int at :float in out wide gone softest)
	(defq on (nest-four at) turn (nest-four (+ at +nest_thing_turn_w)) big (elem-get nest_rows (+ at +nest_thing_big)) shape (int (:w on))
		p (/ (quatw-back turn (- from (:xyz on))) big) w (quatw-back turn way) mid (shape-four shape) half (shape-four (+ shape +nest_shape_half_x)) edge -1.0 soft nest_deep)
	(when (< (:w half) 0.5)
		;by steps
		(defq span (nest-span p (nest-over w) (- (:xyz mid) (:xyz half)) (+ (:xyz mid) (:xyz half))) along (max (/ in big) (:x span)) end (min (/ out big) (:y span)) least 1.0)
		(for (n 0 nest_steps)
			(if (> along end) (break))
			(defq off (:x (shape-at (+ p (* w along)) shape)))
			(if (< off (+ nest_near (* along nest_wider))) (return (vec2 0.0 (* along big))))
			(setq least (min least (/ (* off big) (max 0.0001 (* wide (+ gone (* along big)))))) along (+ along off)))
		(return (vec2 least (* along big))))
	(defq along (thing-met from way at in out))
	(when (< along 0.0)
		;by a hole in a solid, as much as it is in from the edge of that, so a hole is as soft as what it is in
		(if (or (or (< (:w half) (+ 0.5 (float +nest_by_whole))) (/= (int (:w half)) +nest_by_spans)) (> (elem-get nest_shapes (+ shape +nest_shape_parts)) 0.5)) (return (vec2 1.0 out)))
		(defq adds (int (elem-get nest_shapes (+ shape +nest_shape_size +nest_solid_adds))) cuts (int (elem-get nest_shapes (+ shape +nest_shape_size +nest_solid_cuts))))
		(if (= cuts 0) (return (vec2 1.0 out)))
		(defq span (nest-span p (nest-over w) (- (:xyz mid) (:xyz half)) (+ (:xyz mid) (:xyz half))) begins (max in (* big (:x span))))
		(if (>= begins (min out (* big (:y span)))) (return (vec2 1.0 out)))
		(defq solid (rows-edge p w shape 0 adds))
		(if (<= solid 0.0) (return (vec2 1.0 out)))
		(defq by (/ big (max 0.0001 (* 2.0 wide (+ gone begins)))))
		(return (vec2 (- 1.0 (* (clamp (* solid by) 0.0 1.0) (- 1.0 (clamp (* (rows-edge p w shape adds (+ adds cuts)) by) 0.0 1.0)))) begins)))
	(cond
		((< (:w half) (+ 0.5 (float +nest_by_whole)))
			(if (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball)
				(setq edge (- (:x half) (length (- (- p (:xyz mid)) (* w (dot (- p (:xyz mid)) w))))))
				(setq edge (box-edge (- p (:xyz mid)) w (:xyz half)) soft (* softest (min (:x half) (min (:y half) (:z half)))))))
		(:t (setq edge (spans-edge p w shape))))
	(vec2 (- 1.0 (clamp (/ (* edge big) (max 0.0001 (min (* big soft) (* 2.0 wide (+ gone along))))) 0.0 1.0)) along))

;which of the eight ways of +nest_link a way is
(defun nest-octant :int (:vec3 way)
	(+ (if (> (:x way) 0.0) 1 0) (if (> (:y way) 0.0) 2 0) (if (> (:z way) 0.0) 4 0)))

;what a ray meets first of a run, that is asked to go so far, or any at all: how
;far along, below 0 for nothing, and where in the rows that thing is. Into the nearer
;of the two in a box that is met, else on to where a row's links say, that is into the
;further of two once done with the nearer
(defun nest-run-met :vec2 (:vec3 from way over :int run :float most :bool any)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) things (int (:w head)) octant (nest-octant way) links (+ (int (:z head)) octant)
		row 0 best most got -1.0)
	(if (< (:y head) 0.5) (return (vec2 -1.0 -1.0)))
	(for (n 0 nest_looks)
		(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x))
			span (nest-span from over (:xyz lo) (:xyz hi)) in (max (:x span) 0.0) out (min (:y span) best) leaf (int (:w hi)) on :t)
		;one whose low is over its high is nothing's
		(when (and (<= in out) (<= (:x lo) (:x hi)))
			(cond
				((> leaf 0)
					(defq thing (+ things (* (- leaf 1) +nest_thing_size)) along (thing-met from way thing in out))
					(when (>= along 0.0)
						(setq best along got (float thing))
						(if any (break))))
				(:t (defq pair (- leaf))
					(setq on :nil row (if (= (logand (>> octant (logand (>> pair +nest_pair_way_at) +nest_pair_ways)) 1) (logand pair 1)) (+ row 1) (>> pair +nest_pair_size))))))
		(when on
			(setq row (int (elem-get nest_rows (+ links (* row +nest_link_size)))))
			(if (< row 0) (break))))
	(vec2 (if (< got 0.0) -1.0 best) got))

;the same of all there is to be seen, what is still, round after round of it if the world
;goes round, and what moves, that is there the once, where whoever sends it has it
(defun nest-met :vec2 (:vec3 from way :float most :bool any)
	(defq over (nest-over way) round (nest-around) at (nest-home from round) gone 0.0 got (vec2 -1.0 -1.0))
	(for (r 0 nest_rounds)
		(defq leave (nest-leave at over round) left (- most gone) met (nest-run-met at way over +nest_in_still (min leave left) any))
		(when (>= (:y met) 0.0)
			(setq got (vec2 (+ gone (:x met)) (:y met)))
			(break))
		(if (>= leave left) (break))
		(setq gone (+ gone leave) at (nest-next at way over round leave)))
	(if (and any (>= (:y got) 0.0)) (return got))
	(defq more (nest-run-met from way over +nest_in_moves (if (>= (:y got) 0.0) (:x got) most) any))
	(if (>= (:y more) 0.0) more got))

;the first row of a run from one on that is a thing's and its box within so far of a
;place, below 0 if there is none
(defun nest-touch :int (:int run from :vec3 p :float near)
	(defq head (nest-four (* run +nest_run_size)) rows (int (:x head)) count (int (:y head)) row from)
	(for (n 0 nest_looks)
		(if (>= row count) (return -1))
		(defq at (+ rows (* row +nest_size)) lo (nest-four at) hi (nest-four (+ at +nest_hi_x)))
		(cond
			((or (> (:x lo) (:x hi)) (> (box-off p (:xyz lo) (:xyz hi)) near)) (setq row (int (:w lo))))
			((> (:w hi) 0.5) (return row))
			(:t (setq row (+ row 1)))))
	-1)

;where the thing of a row that has one is
(defun nest-thing-of :int (:int run row)
	(defq head (nest-four (* run +nest_run_size)))
	(+ (int (:w head)) (* (- (int (elem-get nest_rows (+ (int (:x head)) (* row +nest_size) +nest_leaf))) 1) +nest_thing_size)))

;a place as a thing has it, the nearest to it of all that is there round a world
(defun nest-in :vec3 (:vec3 p :int at)
	(/ (quatw-back (nest-four (+ at +nest_thing_turn_w)) (nest-home (- p (:xyz (nest-four at))) (nest-around))) (elem-get nest_rows (+ at +nest_thing_big))))

;how far on a ray that is at a thing is out of it, for one to be seen through: of the box round
;it, that is turned as it is, or if it is met by steps, as what is hollow is, out of what is there
(defun nest-past :float (:vec3 p way :int at)
	(defq shape (int (elem-get nest_rows (+ at +nest_thing_shape))) mid (:xyz (shape-four shape)) sizes (shape-four (+ shape +nest_shape_half_x)) half (:xyz sizes)
		q (nest-in p at) w (quatw-back (nest-four (+ at +nest_thing_turn_w)) way) past (max 0.0 (:y (nest-span q (nest-over w) (- mid half) (+ mid half)))) along nest_spent)
	(if (= (int (:w sizes)) +nest_by_shared) (setq past (max 0.0 (:y (shared-span q w shape)))))
	(when (< (:w sizes) 0.5)
		(for (n 0 nest_through)
			(if (>= along past) (break))
			(defq off (:x (shape-at (+ q (* w along)) shape)))
			(if (> off nest_near) (break))
			(setq along (+ along (max (- off) nest_spent))))
		(setq past (min past along)))
	(* past (elem-get nest_rows (+ at +nest_thing_big))))

;how far on a ray that goes into a thing, from a place on it, is where it comes out of what is
;there: by a formula of a ball, a box, any one part and what is in every part, back from the
;box it is in where its edges are round, and of any other by steps as far as it is in, and then onto it
(defun nest-leaves :float (:vec3 p way :int at)
	(defq shape (int (elem-get nest_rows (+ at +nest_thing_shape))) mid (:xyz (shape-four shape)) sizes (shape-four (+ shape +nest_shape_half_x)) half (:xyz sizes) big (elem-get nest_rows (+ at +nest_thing_big))
		q (nest-in p at) w (quatw-back (nest-four (+ at +nest_thing_turn_w)) way))
	(if (or (= (int (:w sizes)) +nest_by_shared) (and (= (int (:w sizes)) +nest_by_spans) (= (int (elem-get nest_shapes (+ shape +nest_shape_parts))) 1)))
		(return (* big (max 0.0 (:y (shared-span q w shape))))))
	(defq end (max 0.0 (:y (nest-span q (nest-over w) (- mid half) (+ mid half)))) along (min end nest_spent))
	(when (= (int (:w sizes)) +nest_by_turned)
		(defq got (turned-met q w shape turned_leave (+ end nest_spent) :nil))
		(return (* big (if (< got 0.0) 0.0 got))))
	(when (= (int (:w sizes)) +nest_by_whole)
		(return (* big (- end (max 0.0 (whole-met (- (+ q (* w end)) mid) (- w) half (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball)
			(elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round)) 0.0 end))))))
	(for (n 0 nest_through)
		(defq off (:x (shape-at (+ q (* w along)) shape)))
		(if (or (> off (- nest_near)) (>= along end)) (break))
		(setq along (min end (+ along (max (- off) nest_near)))))
	(for (n 0 nest_onto)
		(setq along (clamp (- along (:x (shape-at (+ q (* w along)) shape))) 0.0 end)))
	(* big along))

;how far off a place is a thing is, and what it is of there
(defun nest-thing-off :vec2 (:vec3 p :int at)
	(defq in (nest-in p at) shape (int (elem-get nest_rows (+ at +nest_thing_shape))) stuff (elem-get nest_rows (+ at +nest_thing_stuff)) half (shape-four (+ shape +nest_shape_half_x)) got (vec2 0.0))
	(if (= (int (:w half)) +nest_by_whole)
		(progn (defq part (shape-four (+ shape +nest_shape_size)))
			(setq got (vec2 (whole-off (- in (:xyz (shape-four shape))) (:xyz half) (= (int (:x part)) +nest_kind_ball) (elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round))) (:w part))))
		(setq got (shape-at in shape)))
	(vec2 (* (:x got) (elem-get nest_rows (+ at +nest_thing_big))) (if (> stuff 0.0) stuff (:y got))))

;the way out of a thing at a place on it: of one that is whole by the edge or the side
;it is by, else by how far off it four places about that are
(defun nest-out :vec3 (:vec3 p :int at)
	(defq in (nest-in p at) shape (int (elem-get nest_rows (+ at +nest_thing_shape))) turn (nest-four (+ at +nest_thing_turn_w)) half (shape-four (+ shape +nest_shape_half_x)) out (vec3 0.0))
	(when (= (int (:w half)) +nest_by_whole)
		(defq from (- in (:xyz (shape-four shape))))
		(if (= (int (elem-get nest_shapes (+ shape +nest_shape_size))) +nest_kind_ball) (return (quatw-turn turn (normalize from))))
		(defq d (- (abs from) (- (:xyz half) (vec3 (elem-get nest_shapes (+ shape +nest_shape_size +nest_part_round))))) edge (max d (vec3 0.0))
			which (if (> (dot edge edge) "0.0000001") edge
				(if (and (>= (:x d) (:y d)) (>= (:x d) (:z d))) (vec3 1.0 0.0 0.0) (if (>= (:y d) (:z d)) (vec3 0.0 1.0 0.0) (vec3 0.0 0.0 1.0)))))
		(return (quatw-turn turn (normalize (* which (vec3 (if (< (:x from) 0.0) -1.0 1.0) (if (< (:y from) 0.0) -1.0 1.0) (if (< (:z from) 0.0) -1.0 1.0)))))))
	(if (> (:w half) 0.5) (return (quatw-turn turn (spans-out in shape))))
	(for (n 0 4)
		(defq to (vec3 (if (or (= n 0) (= n 3)) 1.0 -1.0) (if (or (= n 2) (= n 3)) 1.0 -1.0) (if (or (= n 1) (= n 3)) 1.0 -1.0)))
		(setq out (+ out (* to (:x (shape-at (+ in (* to 0.02)) shape))))))
	(normalize (quatw-turn turn out)))

;how far off what is nearest a place is of a run, no more than so far
(defun nest-run-off :float (:int run :vec3 p :float most)
	(defq best most row 0)
	(for (n 0 nest_looks)
		(setq row (nest-touch run row p best))
		(if (< row 0) (break))
		(defq at (nest-thing-of run row))
		(setq best (min best (:x (nest-thing-off p at))) row (+ row 1)))
	best)

;and of all there is to be seen
(defun nest-off :float (:vec3 p :float most)
	(nest-run-off +nest_in_moves p (nest-run-off +nest_in_still (nest-home p (nest-around)) most)))

;what a place on a thing is of: what the thing is, or if that is not said what its shape is there
(defun nest-stuff :int (:vec3 p :int at)
	(defq stuff (elem-get nest_rows (+ at +nest_thing_stuff)) shape (int (elem-get nest_rows (+ at +nest_thing_shape))))
	(if (> stuff 0.0) (return (int stuff)))
	(if (= (int (elem-get nest_shapes (+ shape +nest_shape_by))) +nest_by_whole) (return (int (elem-get nest_shapes (+ shape +nest_shape_size +nest_part_stuff)))))
	(int (:y (nest-thing-off p at))))
