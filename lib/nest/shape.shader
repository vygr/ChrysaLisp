;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shapes built of parts, how far off one a place is and what it is of
; there: a box, a ball, a rod, put together, cut out of each other, run
; into each other or made hollow, ./names.inc says how one is written.
;
; Each is a list and no code of its own, so a new one is a few numbers
; more, and a cut may be made in one as it goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sdf.shader")
(import "lib/gpu/shaders/quat.shader")
(import "./names.inc")

(defbuffer nest_shapes :float :read)

(defun shape-four :vec4 (:int at)
	(vec4 (elem-get nest_shapes at) (elem-get nest_shapes (+ at 1)) (elem-get nest_shapes (+ at 2)) (elem-get nest_shapes (+ at 3))))

;how far a place is off a gear laid flat, by the tooth it is nearest to: that is
;the sides of one, its top, and the round of it they are on
(defun gear :float (:vec3 p :float radius thick teeth)
	(defq step (/ "6.28318531" teeth) a (atan2 (:z p) (:x p)) near (- a (* step (floor (+ (/ a step) 0.5)))) out (length (:xz p))
		size (/ (* 2.0 radius) teeth) on (vec2 (* out (cos near)) (abs (* out (sin near))))
		side (* 0.94 (- (:y on) (* size +nest_tooth_wide) (* +nest_tooth_lean (- radius (:x on))))))
	(max (min (max side (- (:x on) radius (* size +nest_tooth_out))) (- out radius (* -1.0 size +nest_tooth_in))) (- (abs (:y p)) thick)))

;how far a place is off a part that is at so far on in the shapes, below 0 in it
(defun part-off :float (:vec3 p :int at)
	(defq on (shape-four (+ at +nest_part_x)) size (:xyz (shape-four (+ at +nest_part_size_x))) kind (int (elem-get nest_shapes at))
		q (quatw-back (shape-four (+ at +nest_part_turn_w)) (- p (:xyz on))) out 0.0)
	(cond
		((= kind +nest_kind_ball) (setq out (- (length q) (:x size))))
		((= kind +nest_kind_ellipsoid) (setq out (ellipsoid q size)))
		((= kind +nest_kind_rod) (setq out (rod q (:x size) (:y size))))
		((= kind +nest_kind_cone) (setq out (stood_cone q (:x size) (:z size) (:y size))))
		((= kind +nest_kind_ring) (setq out (flat_ring q (:x size) (:y size))))
		((= kind +nest_kind_gear) (setq out (gear q (:x size) (:y size) (:z size))))
		(:t (setq out (box q size))))
	(- out (:w on)))

;how far a place is off a shape, and what that is of there
(defun shape-at :vec2 (:vec3 p :int at)
	(defq parts (int (elem-get nest_shapes (+ at +nest_shape_parts))) off 100000.0 of 0.0 from (+ at +nest_shape_size))
	(for (n 0 +nest_parts_most)
		(if (>= n parts) (break))
		(defq how (shape-four from) join (int (:y how)) d (part-off p from))
		(cond
			((= join +nest_join_cut)
				(if (> (- d) off) (setq off (- d) of (if (> (:w how) 0.0) (:w how) of))))
			((= join +nest_join_both)
				(if (> d off) (setq off d of (:w how))))
			((= join +nest_join_shell)
				(if (> (- (+ off (:z how))) off) (setq off (- (+ off (:z how))) of (if (> (:w how) 0.0) (:w how) of))))
			((= join +nest_join_melt)
				(if (< d off) (setq of (:w how)))
				(setq off (smin off d (:z how))))
			((< d off) (setq off d of (:w how))))
		(setq from (+ from +nest_part_size)))
	(vec2 off of))
