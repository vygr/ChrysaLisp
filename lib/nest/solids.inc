;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shape, ./shape.inc, as boxes and balls, what lib/physics meets a thing
; by. One of boxes, balls and rods put together is those. What is cut, or
; slopes, is cut up small and asked cell by cell if it is in, by the same
; words a ray goes by, ./solids.shader, and as few boxes made of what is as
; run on, along x, then z, then y.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././gpu/vp.inc")
(import "././consts/numbers.inc")
(import "./shape.inc")

;module
(env-push)

(defq +solids_root (path-to-file) *solids_kernel* :nil
	;a rod as boxes whose corners are on its round: how wide each is and how deep
	*solids_round* (map (# (map (const n2d) %0)) '((0.9239 0.3827) (0.7071 0.7071) (0.3827 0.9239))))

(defun solids-kernel ()
	; (solids-kernel) -> (program native)
	(unless *solids_kernel*
		(defq program (shader-load (cat +solids_root "solids.shader")))
		(setq *solids_kernel* (list program (shader-vp-kernel program))))
	*solids_kernel*)

(defun solids-runs (row)
	; (solids-runs floats) -> ((from to) ...)
	(defq out (list) from :nil)
	(each (lambda (cell)
			(cond
				((> cell +float_0) (unless from (setq from (!))))
				(from (push out (list from (!))) (setq from :nil))))
		row)
	(if from (push out (list from (length row))))
	out)

(defun solids-rects (layer along)
	; (solids-rects floats num) -> ((xa xb za zb) ...)
	;what of a layer is in, a run the same as that of the row before one with it
	(defq out (list))
	(each (lambda (row)
			(defq z (!))
			(each (lambda ((xa xb))
					(if (defq had (some (# (and (= (first %0) xa) (= (second %0) xb) (= (last %0) z) %0)) out))
						(elem-set had 3 (inc z))
						(push out (list xa xb z (inc z)))))
				(solids-runs row)))
		(partition layer along))
	out)

(defun solids-boxes (cells along deep)
	; (solids-boxes floats num num) -> ((ya yb (xa xb za zb)) ...)
	;and a rect the same as one of the layer under it one with that
	(defq out (list) under (list))
	(each (lambda (layer)
			(defq y (!) tops (list))
			(each (lambda (rect)
					(defq had (some (# (if (every (const =) (last %0) rect) %0)) under))
					(if had (elem-set had 1 (inc y)) (push out (setq had (list y (inc y) rect))))
					(push tops had))
				(solids-rects layer along))
			(setq under tops))
		(partition cells (* along deep)))
	out)

(defun solids-cut (shape step)
	; (solids-cut shape step) -> ((region mid turn) ...)
	;one cut up, no cell bigger than step any way
	(bind '(mid half) (nest-shape-box shape))
	(bind '(program native) (solids-kernel))
	(defq low (nums-sub mid half) wide (nums-scale half +double_2) counts (map (# (max 1 (n2i (ceil (/ %0 step))))) wide)
		size (nums-div wide (apply (const doubles) (map (const n2d) counts))) cells (floats))
	(bind '(along high deep) counts)
	(defq n (* along high deep))
	(times n (push cells +float_0))
	(shader-vp-run program native (shader-vp-frame program native (list (list 'low low) (list 'size size) (list 'along along) (list 'deep deep))) 0 n (list shape cells))
	(map (lambda ((ya yb (xa xb za zb)))
			(defq from (nums-mul (doubles (n2d xa) (n2d ya) (n2d za)) size) half (nums-scale (nums-mul (doubles (n2d (- xb xa)) (n2d (- yb ya)) (n2d (- zb za))) size) +double_1/2))
			(list (cat '(:box) (map (const identity) half)) (nums-add (nums-add low from) half) (quat-unity)))
		(solids-boxes cells along deep)))

(defun solids-part (part)
	; (solids-part part) -> :nil | ((region mid turn) ...)
	;a part that is as it is, :nil for one that is not
	(defq join (n2i (elem-get part +nest_part_join)) kind (n2i (first part)) mid (slice part +nest_part_x +nest_part_round) turn (slice part +nest_part_turn_w +nest_part_size_x))
	(bind '(x y z) (nest-part-half part))
	(when (or (= join +nest_join_add) (= join +nest_join_melt))
		(case kind
			(+nest_kind_box (list (list (list :box x y z) mid turn)))
			(+nest_kind_ball (list (list (list :sphere x) mid turn)))
			(+nest_kind_rod (map (lambda ((wide deep)) (list (list :box (* x wide) y (* x deep)) mid turn)) *solids_round*)))))

(defun nest-solids (shape step)
	; (nest-solids shape step) -> ((region mid turn) ...)
	;what the physics may meet a shape by, each a (:box hx hy hz) or a (:sphere r), its
	;middle and its turn, where it is not boxes and balls as it is within step or so
	(defq step (n2d step) out (list) parts (n2i (elem-get shape +nest_shape_parts)))
	(if (and (> parts 0) (every (lambda (part) (if (defq got (solids-part part)) (setq out (cat out got))))
			(partition (nums-convert (slice shape +nest_shape_size -1) (doubles)) +nest_part_size)))
		out (solids-cut shape step)))

;module
(export-symbols '(nest-solids *solids_kernel* *solids_round*))
(env-pop)
