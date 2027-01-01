;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shape, ./shape.inc, as boxes and balls, what lib/physics meets a thing
; by. One of boxes, balls, rods and cones put together is those. What is cut, or
; slopes some other way, is cut up small and asked cell by cell if it is in, by the same
; words a ray goes by, ./solids.shader, and as few boxes made of what is as
; run on, along x, then z, then y.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././gpu/vp.inc")
(import "././consts/numbers.inc")
(import "./shape.inc")

;what of a layer of cells is in, from and to along it and across it, and that of some layers, from and to up
(enums +solids_rect 0
	(enum xa xb za zb))
(enums +solids_slab 0
	(enum ya yb rect))

;module
(env-push)

(defq +solids_root (path-to-file) *solids_kernel* :nil
	;a rod as boxes whose corners are on its round: how wide each is and how deep
	*solids_round* (map (# (map (const n2d) %0)) '((0.9239 0.3827) (0.7071 0.7071) (0.3827 0.9239)))
	;a cone as blades that lean as its side does, how many there are round it, how deep
	;and how wide to each side one is, of its wide end, and how thick its ends are of that
	+solids_blades 12 +solids_blade 0.16d +solids_end 0.4d)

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
				((> cell 0f) (unless from (setq from (!))))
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
					(if (defq had (some (# (and (= (elem-get %0 +solids_rect_xa) xa) (= (elem-get %0 +solids_rect_xb) xb) (= (elem-get %0 +solids_rect_zb) z) %0)) out))
						(elem-set had +solids_rect_zb (inc z))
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
					(defq had (some (# (if (every (const =) (elem-get %0 +solids_slab_rect) rect) %0)) under))
					(if had (elem-set had +solids_slab_yb (inc y)) (push out (setq had (list y (inc y) rect))))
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
	(defq low (nums-sub mid half) wide (nums-scale half 2d) counts (map (# (max 1 (n2i (ceil (/ %0 step))))) wide)
		size (nums-div wide (apply (const doubles) (map (const n2d) counts))) cells (floats))
	(bind '(along high deep) counts)
	(defq n (* along high deep))
	(times n (push cells 0f))
	(shader-vp-run program native (shader-vp-frame program native (list (list 'low low) (list 'size size) (list 'along along) (list 'deep deep))) 0 n (list shape cells))
	(map (lambda ((ya yb (xa xb za zb)))
			(defq from (nums-mul (doubles (n2d xa) (n2d ya) (n2d za)) size) half (nums-scale (nums-mul (doubles (n2d (- xb xa)) (n2d (- yb ya)) (n2d (- zb za))) size) 0.5d))
			(list (cat '(:box) (map (const identity) half)) (nums-add (nums-add low from) half) (quat-unity)))
		(solids-boxes cells along deep)))

(defun solids-disc (radius half mid turn)
	; (solids-disc radius half mid turn) -> ((region mid turn) ...)
	(map (lambda ((wide deep)) (list (list :box (* radius wide) half (* radius deep)) mid turn)) *solids_round*))

(defun solids-cone (foot top half mid turn)
	; (solids-cone foot top half mid turn) -> :nil | ((region mid turn) ...)
	;a cone, so what is on it slides or rolls down its side: a blade leans on that all round
	;it, its wide end is a disc, and its other, or a ball if that is as good as a point. :nil
	;for one too flat for it
	(if (> top foot) (setq turn (quat-mul turn (const (quat-axis-angle (doubles 0d 0d 1d) +double_pi)))))
	(defq big (max foot top) small (min foot top) long (sqrt (+ (* (- big small) (- big small)) (* half half 4d)))
		lean (/ (- big small) long) up (/ (* half 2d) long) wide (* big +solids_blade) from (/ (* wide lean) (max up +solids_blade))
		point (< small wide) to (if point (/ (- big wide) lean) long) out (list)
		put (lambda (region at way) (push out (list region (nums-add mid (quat-vec3-rot turn at)) (quat-mul turn way)))))
	(when (< (* from 3d) to)
		;its middle, on the side and in from it
		(defq along (/ (+ from to) 2d) deep (/ wide 2d) leans (quat-axis-angle (const (doubles 0d 0d 1d)) (atan (/ lean up)))
			at (doubles (- big (* along lean) (* deep up)) (- (* along up) half (* deep lean)) 0d))
		(times +solids_blades
			(defq round (quat-axis-angle (const (doubles 0d 1d 0d)) (* (n2d (!)) (const (/ +double_2pi (n2d +solids_blades))))))
			(put (list :box deep (/ (- to from) 2d) wide) (quat-vec3-rot round at) (quat-mul round leans)))
		(defq thick (* deep (max lean +solids_end))
			ends (list (list big (- thick half))))
		(if point
			(put (list :sphere (/ wide up)) (doubles 0d (- (* to up) half (* (/ wide up) lean)) 0d) (quat-unity))
			(push ends (list small (- half thick))))
		(each (lambda ((radius y))
				(setq out (cat out (solids-disc radius thick (nums-add mid (quat-vec3-rot turn (doubles 0d y 0d))) turn))))
			ends)
		out))

(defun solids-part (part)
	; (solids-part part) -> :nil | ((region mid turn) ...)
	;a part that is as it is, :nil for one that is not
	(defq join (n2i (elem-get part +nest_part_join)) kind (n2i (first part)) mid (slice part +nest_part_x +nest_part_round) turn (slice part +nest_part_turn_w +nest_part_size_x))
	(bind '(x y z) (nest-part-half part))
	(bind '(foot & top) (slice part +nest_part_size_x (inc +nest_part_size_z)))
	(when (or (= join +nest_join_add) (= join +nest_join_melt))
		(case kind
			(+nest_kind_box (list (list (list :box x y z) mid turn)))
			(+nest_kind_ball (list (list (list :sphere x) mid turn)))
			(+nest_kind_rod (solids-disc x y mid turn))
			(+nest_kind_cone (defq round (elem-get part +nest_part_round)) (solids-cone (+ foot round) (+ top round) y mid turn)))))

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
