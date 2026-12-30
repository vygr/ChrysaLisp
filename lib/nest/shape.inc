;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shapes built of parts, as numbers a shader goes by, ./shape.shader,
; which says how far off one a place is: ./names.inc has how they are
; written. A part is (nest-part), a shape (nest-shape) of them, one after
; another.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././math/quaternion.inc")
(import "./names.inc")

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
		(ifn turn (quat-unity)) (slice (cat (apply (const doubles) (map (const n2d) size)) (const (doubles +double_0 +double_0))) 0 3) (doubles +double_0)))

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
		((= kind +nest_kind_gear) (defq out (+ x (* (/ (* x +double_2) z) (const (n2d +nest_tooth_out))))) (doubles out y out))
		((doubles x y z)))))

(defun nest-gear-boxes (radius half teeth inner)
	; (nest-gear-boxes radius half teeth inner) -> ((half turn at) ...)
	;a gear laid flat as boxes, half of each, how it is turned and its middle: one
	;to a tooth, and its rim, or all of it in to the middle if inner is 0, one to
	;two teeth, or one more if there is one over
	(defq size (/ (* radius +double_2) (n2d teeth)) out (* size (const (n2d +nest_tooth_out))) in (* size (const (n2d +nest_tooth_in))) root (- radius in)
		rims (/ (inc teeth) 2) step (/ +double_2pi (n2d teeth)) rim (/ +double_pi (n2d rims)) boxes (list)
		place (lambda (a mid long wide)
			(push boxes (list (doubles long half wide) (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (neg a))
				(doubles (* mid (cos a)) +double_0 (* mid (sin a)))))))
	(times teeth (place (* (n2d (!)) step) (+ radius (/ (- out in) +double_2)) (/ (+ out in) +double_2) (* size (const (n2d +nest_tooth_wide)))))
	(times rims (place (* (n2d (!)) rim +double_2) (/ (+ root inner) +double_2) (/ (- root inner) +double_2) (* root (/ (sin rim) (cos rim)))))
	boxes)

(defun nest-turned-half (turn half)
	; (nest-turned-half turn half) -> doubles
	;half the box square to the axes round one that is turned
	(reduce (lambda (out i)
			(defq way (doubles +double_0 +double_0 +double_0))
			(elem-set way i (elem-get half i))
			(nums-add out (nums-abs (quat-vec3-rot turn way))))
		'(0 1 2) (doubles +double_0 +double_0 +double_0)))

(defun nest-shape (&rest parts)
	; (nest-shape part ...) -> floats
	;a shape of so many, no more than +nest_parts_most. The box round it is
	;of those put to it, and as much more as they run into each other; what is
	;cut leaves that as it was
	(if (> (length parts) +nest_parts_most) (throw "Too many parts for a shape !" (length parts)))
	(defq lo :nil hi :nil trust +double_1)
	(each (lambda (part)
			(defq join (n2i (elem-get part +nest_part_join)))
			(when (or (= join +nest_join_add) (= join +nest_join_melt))
				(defq mid (slice part +nest_part_x +nest_part_round) more (if (= join +nest_join_melt) (* (elem-get part +nest_part_soft) +double_1/4) +double_0)
					half (nums-add (nest-turned-half (slice part +nest_part_turn_w +nest_part_size_x) (nest-part-half part)) (doubles more more more))
					low (nums-sub mid half) high (nums-add mid half))
				(setq lo (if lo (nums-min lo low) low) hi (if hi (nums-max hi high) high)))
			;how far off one is said to be may be more than it is
			(if (= (n2i (first part)) +nest_kind_ellipsoid) (setq trust (const (n2d 0.7)))))
		parts)
	(nums-convert (cat (nums-scale (nums-add lo hi) +double_1/2) (doubles (n2d (length parts))) (nums-scale (nums-sub hi lo) +double_1/2) (doubles trust)
		(apply (const cat) parts)) (floats)))

(defun nest-shape-box (shape)
	; (nest-shape-box shape) -> (mid half)
	;the box round a shape, doubles
	(map (# (nums-convert (slice shape %0 (+ %0 3)) (doubles))) '(0 4)))

;module
(export-symbols '(nest-part nest-shape nest-shape-box nest-turned-half nest-part-half nest-gear-boxes))
(env-pop)
