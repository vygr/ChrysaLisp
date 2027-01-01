;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shapes built of parts, as numbers a shader goes by, ./shape.shader,
; which says how far off one a place is: ./names.inc has how they are
; written. A part is (nest-part), a shape (nest-shape) of them, one after
; another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/quaternion.inc")
(import "./nest.inc")

;module
(env-push)

(defun nest-part (kind stuff size &optional place join soft turn round)
	; (nest-part kind stuff (x y z) [(x y z) join soft turn round]) -> doubles
	;a part, a +nest_kind so big, by as many numbers as that kind has, of a
	;stuff, a number of the app's: its
	;middle, a +nest_join and how soft that is, its turn, and how far it is
	;rounded, that is over its size
	(cat (doubles (n2d kind) (n2d (ifn join +nest_join_add)) (n2d (ifn soft 0)) (n2d stuff))
		(apply (const doubles) (map (const n2d) (ifn place '(0 0 0)))) (doubles (n2d (ifn round 0)))
		(ifn turn (quat-unity)) (slice (cat (apply (const doubles) (map (const n2d) size)) (const (doubles 0d 0d 0d))) 0 4)))

(defun nest-block (stuff half &optional round)
	; (nest-block stuff (x y z) [round]) -> doubles
	;a box whose edges are rounded, that is so big with that, not over it: what
	;is stacked is not in what it is stacked on
	(nest-part +nest_kind_box stuff (map (# (- (n2d %0) (n2d (ifn round 0)))) half) :nil :nil :nil :nil round))

(defun nest-planes (stuff mid half round planes)
	; (nest-planes stuff (x y z) (x y z) round ((way far) ...)) -> doubles
	;a part that is what some planes leave, each a way of length 1 and how far along that from the middle of the shape:
	;in a box of that middle and half, the edges between them so round. It has them after it, (nest-shape) puts them
	;after all its parts
	(if (> (length planes) +nest_planes_most) (throw "Too many planes for a part !" (length planes)))
	;always as many of them, those over cutting nothing
	(defq planes (cat planes) none (doubles 0d 0d 0d))
	(while (< (length planes) +nest_planes_most) (push planes (list none +nest_plane_none)))
	(reduce (lambda (out (way far)) (cat out way (doubles far))) planes
		(cat (doubles (n2d +nest_kind_planes) (const (n2d +nest_join_add)) 0d (n2d stuff)) (apply (const doubles) (map (const n2d) mid)) (const (doubles 0d))
			(apply (const doubles) (map (const n2d) half)) (doubles 0d 0d (n2d round) 0d 0d))))

(defun nest-part-half (part)
	; (nest-part-half part) -> doubles
	;half the box round a part each way, as it is before it is turned
	(bind '(x y z) (slice part +nest_part_size_x (inc +nest_part_size_z)))
	(defq kind (n2i (first part)) round (elem-get part +nest_part_round))
	(nums-add (doubles round round round) (cond
		((= kind +nest_kind_ball) (doubles x x x))
		((= kind +nest_kind_rod) (doubles x y x))
		((= kind +nest_kind_cone) (doubles (max x z) y (max x z)))
		((= kind +nest_kind_ring) (doubles (+ x y) y (+ x y)))
		((= kind +nest_kind_gear) (defq out (+ x (* (/ (* x 2d) z) +nest_tooth_out))) (doubles out y out))
		((= kind +nest_kind_strands) (doubles (+ x y z) (+ y z) (+ x y z)))
		((= kind +nest_kind_band) (defq reach (vec-length (doubles y z))) (doubles (+ x reach) reach (+ x reach)))
		((= kind +nest_kind_twist) (defq corner (* x (const (sqrt 2d)))) (doubles corner y corner))
		((or (= kind +nest_kind_sheet) (= kind +nest_kind_sponge)) (doubles x x x))
		((doubles x y z)))))

(defun nest-gear-boxes (radius half teeth inner)
	; (nest-gear-boxes radius half teeth inner) -> ((half turn at) ...)
	;a gear laid flat as boxes, half of each, how it is turned and its middle: one
	;to a tooth, and its rim, or all of it in to the middle if inner is 0, one to
	;two teeth, or one more if there is one over
	(defq size (/ (* radius 2d) (n2d teeth)) out (* size +nest_tooth_out) in (* size +nest_tooth_in) root (- radius in)
		rims (/ (inc teeth) 2) step (/ +double_2pi (n2d teeth)) rim (/ +double_pi (n2d rims)) boxes (list)
		place (lambda (a mid long wide)
			(push boxes (list (doubles long half wide) (quat-axis-angle (const (doubles 0d 1d 0d)) (neg a))
				(doubles (* mid (cos a)) 0d (* mid (sin a)))))))
	(times teeth (place (* (n2d (!)) step) (+ radius (/ (- out in) 2d)) (/ (+ out in) 2d) (* size +nest_tooth_wide)))
	(times rims (place (* (n2d (!)) rim 2d) (/ (+ root inner) 2d) (/ (- root inner) 2d) (* root (/ (sin rim) (cos rim)))))
	boxes)

(defun nest-turned-half (turn half)
	; (nest-turned-half turn half) -> doubles
	;half the box square to the axes round one that is turned
	(reduce (lambda (out i)
			(defq way (doubles 0d 0d 0d))
			(elem-set way i (elem-get half i))
			(nums-add out (nums-abs (quat-vec3-rot turn way))))
		'(0 1 2) (doubles 0d 0d 0d)))

(defun nest-whole? (parts)
	; (nest-whole? (part ...)) -> :t | :nil
	;are they all that is in the box round them, one box that is not turned, or one ball
	(and (= (length parts) 1) (or (= (defq kind (n2i (first (first parts)))) +nest_kind_ball)
		(and (= kind +nest_kind_box) (= (abs (elem-get (first parts) +nest_part_turn_w)) 1d)))))

(defun nest-spans? (parts &optional join)
	; (nest-spans? (part ...) [join]) -> :t | :nil
	;does a line go into each part and out of it the once, all of them put to the
	;first the one way, only put together if not said, and none of them softly
	(setd join +nest_join_add)
	(every (lambda (part)
			(defq kind (n2i (first part)))
			(and (< kind +nest_kind_stepped_first) (= (n2i (elem-get part +nest_part_join)) (if (= (!) 0) +nest_join_add join))
				(or (= join +nest_join_add) (= (elem-get part +nest_part_soft) 0d)) (= (elem-get part +nest_part_round) 0d)))
		parts))

(defun nest-shape (&rest parts)
	; (nest-shape part ...) -> floats
	;a shape of so many, no more than +nest_parts_most. The box round it is
	;of those put to it, and as much more as they run into each other; what is
	;cut leaves that as it was
	(if (> (length parts) +nest_parts_most) (throw "Too many parts for a shape !" (length parts)))
	(defq lo :nil hi :nil)
	(each (lambda (part)
			(defq join (n2i (elem-get part +nest_part_join)))
			(when (or (= join +nest_join_add) (= join +nest_join_melt))
				(defq mid (slice part +nest_part_x +nest_part_round) more (if (= join +nest_join_melt) (* (elem-get part +nest_part_soft) 0.25d) 0d)
					half (if (= (n2i (first part)) +nest_kind_planes) (slice part +nest_part_turn_w +nest_part_turn_z) (nest-turned-half (slice part +nest_part_turn_w +nest_part_size_x) (nest-part-half part)))
					half (nums-add half (doubles more more more))
					low (nums-sub mid half) high (nums-add mid half))
				;both it and what it runs into stand out more there
				(setq lo (if lo (nums-min (nums-sub lo (doubles more more more)) low) low) hi (if hi (nums-max (nums-add hi (doubles more more more)) high) high))))
		parts)
	;the planes of any part are after them all, and it has how far on from it they are
	(defq planes (doubles) parts (map (lambda (part)
		(defq own (slice part 0 +nest_part_size))
		(when (= (n2i (first part)) +nest_kind_planes)
			(elem-set own +nest_part_size_x (n2d (+ (* (- (length parts) (!)) +nest_part_size) (length planes))))
			(setq planes (cat planes (slice part +nest_part_size -1))))
		own) parts))
	(nums-convert (cat (nums-scale (nums-add lo hi) 0.5d) (doubles (n2d (length parts))) (nums-scale (nums-sub hi lo) 0.5d) (doubles (n2d (cond ((nest-whole? parts) +nest_by_whole) ((nest-spans? parts) +nest_by_spans) ((nest-spans? parts +nest_join_both) +nest_by_shared) (+nest_by_steps))))
		(apply (const cat) parts) planes) (floats)))

(defun nest-shape-box (shape)
	; (nest-shape-box shape) -> (mid half)
	;the box round a shape, doubles
	(map (# (nums-convert (slice shape %0 (+ %0 3)) (doubles))) (list +nest_shape_mid_x +nest_shape_half_x)))

(defun nest-solid (adds &optional cuts soft cut_soft)
	; (nest-solid (shape ...) [(shape ...) soft cut_soft]) -> floats
	;shapes linked as one, all in the one place: those put together, running into each
	;other so softly if said, with what is cut out of all of them, its edges so soft if
	;said. Any number of either, as only those by a place are looked at
	(defq cuts (ifn cuts '()) soft (n2d (ifn soft 0)) lo :nil hi :nil more (if (> (length adds) 2) soft (* soft 0.25d)) more (doubles more more more)
		boxes (# (reduce (lambda (out shape)
				(bind '(mid half) (nest-shape-box shape))
				(cat out (nums-sub mid half) (nums-add mid half))) %0 (doubles)))
		add_rows (nest-of (boxes adds)) cut_rows (if (empty? cuts) (floats) (nest-of (boxes cuts)))
		at (+ +nest_shape_size +nest_solid_size (length add_rows) (length cut_rows))
		;a leaf is where its shape is, not which it is
		lay (lambda (rows shapes)
			(defq ats (map (lambda (shape) (defq was at at_next (+ at (length shape))) (setq at at_next) was) shapes))
			(times (nest-length rows)
				(when (>= (defq which (nest-leaf rows (!))) 0)
					(elem-set rows (+ (* (!) +nest_size) +nest_leaf) (n2f (inc (elem-get ats which))))))))
	(each (lambda (shape)
			(unless (> (elem-get shape +nest_shape_parts) 0f) (throw "A solid in a solid !" (length shape))))
		(cat adds cuts))
	(each (lambda (shape)
			(bind '(mid half) (nest-shape-box shape))
			(defq low (nums-sub mid half) high (nums-add mid half))
			(setq lo (if lo (nums-min lo low) low) hi (if hi (nums-max hi high) high)))
		adds)
	;by its spans if all are, and no edge of it is soft
	(defq by (if (and (= soft (n2d (ifn cut_soft 0)) 0d) (every (# (nest-spans? (partition (nums-convert (slice %0 +nest_shape_size -1) (doubles)) +nest_part_size))) (cat adds cuts)))
		+nest_by_spans +nest_by_steps))
	(setq lo (nums-sub lo more) hi (nums-add hi more))
	(lay add_rows adds)
	(lay cut_rows cuts)
	(apply (const cat) (cat (list (nums-convert (cat (nums-scale (nums-add lo hi) 0.5d) (doubles 0d) (nums-scale (nums-sub hi lo) 0.5d)) (floats))
			(floats (n2f by) (n2f (nest-length add_rows)) (n2f (nest-length cut_rows)) (n2f soft) (n2f (ifn cut_soft 0))) add_rows cut_rows) adds cuts)))

;which of a part's sizes is how many there are of something and not how long it is, by its kind
(defq *nest_counted* (list (list +nest_kind_gear +nest_part_size_z) (list +nest_kind_strands +nest_part_size_w) (list +nest_kind_band +nest_part_size_w)
	(list +nest_kind_twist +nest_part_size_z) (list +nest_kind_sponge +nest_part_size_y)))

(defun nest-scaled (shape big &optional stuff_of)
	; (nest-scaled shape big [(lambda (stuff)) -> stuff]) -> floats
	;a shape made so many times as big, and each of its parts of what is said for what it was of. Not as
	;one that is put so big, (. scenery :put), is: it is as thick as it is, so glass is as deep
	(defq out (cat shape) big (n2f big) caller (penv)
		longer (lambda (at &optional by) (elem-set out at (* (elem-get out at) (ifn by big))))
		of (lambda (at) (if stuff_of (elem-set out at (n2f (callback stuff_of caller (n2i (elem-get out at)))))))
		;one shape from where it begins: where the next does
		one (lambda (from)
			(defq many (n2i (elem-get out (+ from +nest_shape_parts))) turned (= (n2i (elem-get out (+ from +nest_shape_by))) +nest_by_turned) at (+ from +nest_shape_size))
			(each (# (longer (+ from %0))) (list +nest_shape_mid_x +nest_shape_mid_y +nest_shape_mid_z +nest_shape_half_x +nest_shape_half_y +nest_shape_half_z))
			(defq planes 0)
			(times many
				(cond
					((and (not turned) (= (n2i (elem-get out (+ at +nest_part_kind))) +nest_kind_planes))
						;its planes are after all the parts, as far off it as it says
						(defq plane (+ at (n2i (elem-get out (+ at +nest_part_size_x)))))
						(each (# (longer (+ at %0))) (list +nest_part_x +nest_part_y +nest_part_z +nest_part_turn_w +nest_part_turn_x +nest_part_turn_y +nest_part_size_y))
						(times +nest_planes_most (longer (+ plane (* (!) +nest_plane_size) 3)))
						(of (+ at +nest_part_stuff))
						(setq planes (+ planes +nest_planes_most)))
					(turned
						(each (# (longer (+ at %0))) (list +nest_band_low +nest_band_high +nest_band_slope))
						(longer (+ at +nest_band_square) (* big big))
						(of (+ at +nest_band_stuff)))
					(:t (defq kind (n2i (elem-get out (+ at +nest_part_kind))) counted (some (# (if (= (first %0) kind) (second %0))) *nest_counted*))
						(each (# (unless (eql %0 counted) (longer (+ at %0))))
							(list +nest_part_soft +nest_part_x +nest_part_y +nest_part_z +nest_part_round +nest_part_size_x +nest_part_size_y +nest_part_size_z +nest_part_size_w))
						(of (+ at +nest_part_stuff))))
				(setq at (+ at (if turned +nest_band_size +nest_part_size))))
			(setq at (+ at (* planes +nest_plane_size)))
			(if (= many 0) (+ at +nest_solid_size) at)))
	(defq at (one 0))
	(when (= (n2i (elem-get out +nest_shape_parts)) 0)
		;a solid: how soft it is, the boxes of its two nests, and then its shapes
		(each (# (longer (+ +nest_shape_size %0))) (list +nest_solid_soft +nest_solid_cut_soft))
		(times (+ (n2i (elem-get out (+ +nest_shape_size +nest_solid_adds))) (n2i (elem-get out (+ +nest_shape_size +nest_solid_cuts))))
			(each (# (longer (+ at %0))) (list +nest_lo_x +nest_lo_y +nest_lo_z +nest_hi_x +nest_hi_y +nest_hi_z))
			(setq at (+ at +nest_size)))
		(while (< at (length out)) (setq at (one at))))
	out)

;module
(export-symbols '(*nest_counted* nest-scaled nest-part nest-planes nest-block nest-shape nest-solid nest-shape-box nest-turned-half nest-part-half nest-gear-boxes))
(env-pop)
