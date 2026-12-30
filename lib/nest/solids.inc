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

;module
(env-push)

(defq +solids_root (path-to-file) *solids_kernel* :nil
	;a rod as boxes whose corners are on its round: how wide each is and how deep
	*solids_round* (map (# (map (const n2d) %0)) '((0.9239 0.3827) (0.7071 0.7071) (0.3827 0.9239)))
	;a cone as blades that lean as its side does, how many there are round it, how deep
	;and how wide to each side one is, of its wide end, and how thick its ends are of that
	+solids_blades 12 +solids_blade (n2d 0.16) +solids_end (n2d 0.4))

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

(defun solids-disc (radius half mid turn)
	; (solids-disc radius half mid turn) -> ((region mid turn) ...)
	(map (lambda ((wide deep)) (list (list :box (* radius wide) half (* radius deep)) mid turn)) *solids_round*))

(defun solids-cone (foot top half mid turn)
	; (solids-cone foot top half mid turn) -> :nil | ((region mid turn) ...)
	;a cone, so what is on it slides or rolls down its side: a blade leans on that all round
	;it, its wide end is a disc, and its other, or a ball if that is as good as a point. :nil
	;for one too flat for it
	(if (> top foot) (setq turn (quat-mul turn (const (quat-axis-angle (doubles +double_0 +double_0 +double_1) +double_pi)))))
	(defq big (max foot top) small (min foot top) long (sqrt (+ (* (- big small) (- big small)) (* half half +double_4)))
		lean (/ (- big small) long) up (/ (* half +double_2) long) wide (* big +solids_blade) from (/ (* wide lean) (max up +solids_blade))
		point (< small wide) to (if point (/ (- big wide) lean) long) out (list)
		put (lambda (region at way) (push out (list region (nums-add mid (quat-vec3-rot turn at)) (quat-mul turn way)))))
	(when (< (* from +double_3) to)
		;its middle, on the side and in from it
		(defq along (/ (+ from to) +double_2) deep (/ wide +double_2) leans (quat-axis-angle (const (doubles +double_0 +double_0 +double_1)) (atan (/ lean up)))
			at (doubles (- big (* along lean) (* deep up)) (- (* along up) half (* deep lean)) +double_0))
		(times +solids_blades
			(defq round (quat-axis-angle (const (doubles +double_0 +double_1 +double_0)) (* (n2d (!)) (const (/ +double_2pi (n2d +solids_blades))))))
			(put (list :box deep (/ (- to from) +double_2) wide) (quat-vec3-rot round at) (quat-mul round leans)))
		(defq thick (* deep (max lean +solids_end))
			ends (list (list big (- thick half))))
		(if point
			(put (list :sphere (/ wide up)) (doubles +double_0 (- (* to up) half (* (/ wide up) lean)) +double_0) (quat-unity))
			(push ends (list small (- half thick))))
		(each (lambda ((radius y))
				(setq out (cat out (solids-disc radius thick (nums-add mid (quat-vec3-rot turn (doubles +double_0 y +double_0))) turn))))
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
