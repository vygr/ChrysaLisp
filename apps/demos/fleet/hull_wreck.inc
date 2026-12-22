;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a ship's hull as what can be wrecked, lib/wreck/: its blocks,
; ./block.inc, each a mass of its own, laid end to end along x in one
; frame, joined where a red collar is. Nothing pulls on it and it has no
; floor: what comes loose drifts off as it was thrown. The turrets on it,
; ./turret.inc, or on the station, which is no blocks, are no part of it
; till one is shot at or its bay has gone: then it is a mass of its own that
; comes loose, whole, as it is turned then, (:turret_loose).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/fittings.inc")
(import "apps/demos/fleet/turret.inc")
(import "apps/demos/fleet/frame.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

;the station and the ships docked at it, as what is loose meets them
(bits +type +type_size
	(bit station))

(defun hull-keys ()
	; (hull-keys) -> (key ...)
	(cat (list +block_key) (map (const first) +fittings) +turret_leaves))

;the shapes of its leaves by their keys, in the order of their meshes, the
;kind of it, how far off a thing is let go of, and how long a piece a
;missile flies past
(defq +hull_keys `',(hull-keys) +hull_kind +double_1 +hull_lost (n2d 600) +hull_small +double_3 +turret_ids 100 +turret_out +double_2 +turret_part +double_4)

(defun hull-meshes ()
	; (hull-meshes) -> (floats ...)
	;the shapes its leaves are of, in the order of +hull_keys, but its
	;turrets', whose own come after them, *turret_meshes*
	(cat (list (block-leaf-mesh)) (map (const second) (fit-meshes))))

(defun hull-tree (blocks)
	; (hull-tree blocks) -> (masses tree)
	;blocks end to end from x 0, each a mass, its tree made flat, and as
	;each is drawn while whole
	(defq x0 +double_0 masses (list) nodes (list) cuts (list) looks (list))
	(each (lambda (block)
			(defq long (block-long block) id (n2d (inc (!))) storeys (block-storeys block x0 id))
			(bind '(lo hi) (block-box block x0))
			(push masses (list (first lo) (third lo) (first hi) (third hi) (second lo) (second hi) +hull_kind id))
			(push nodes (list :mass '() 0 :nil :nil storeys))
			(push cuts (block-cuts block x0))
			(push looks (wreck-join (block-seen storeys) '(0 2)))
			(setq x0 (+ x0 long)))
		blocks)
	(bind '(keys names flat snames) (wreck-tree nodes cuts))
	(each (lambda (mass look)
			(push mass (floats) (list (list +block_key (nums-convert (apply (const cat) look) (floats))))))
		flat looks)
	(list masses (list keys names '() flat snames)))

(defun hull-feet (tree ats)
	; (hull-feet tree ats) -> ((d p) ...)
	;the section of a hull's blocks nearest each of some places, its mass
	;and which of that's: the bay what stands there stands on
	(defq best (map (lambda (&ignore) (list :nil :nil)) ats) least (map (const (lambda (&ignore) (n2d 1000000))) ats))
	(each (lambda ((& & secs & lohi &ignore))
			(defq d (!))
			(times (/ (length secs) +sec_size)
				(defq p (!) o (* p +lohi_size))
				(when (/= (elem-get secs (+ (* p +sec_size) +sec_leaves)) 0)
					(defq lo (slice lohi o (+ o +lohi_hi_first)) hi (slice lohi (+ o +lohi_hi_first) (+ o +lohi_size)))
					(each (lambda (at far)
							(defq now (vec-dist at (nums-max lo (nums-min hi at))))
							(when (< now far)
								(elem-set least (!) now)
								(elem-set best (!) (list d p))))
						ats least))))
		(third (rest (second tree))))
	best)

(defclass Hull-wreck (render files ids mesh) (Wreck render ids (first files) (exec `(lambda (key) (+ ,mesh (ifn (find key ,+hull_keys) 0)))))
	; (Hull-wreck render files ids mesh) -> wreck
	;a ship's hull, its leaves' shapes the meshes from mesh on, what the
	;library asks for far off, of which it has none, the first; made live
	;by (:build)

	;the turrets come off it, each (id up), up the way out from its hull
	(def this :blocks 0 :turret_ups (list) :opening (list) :turret_mesh (+ mesh (- (length +hull_keys) (length +turret_leaves))))

	(defmethod :aim_small () +hull_small)

	(defmethod :leaf_verts (key)
		(if (defq k (find key +turret_leaves)) (elem-get *turret_mesh_corners* k)))

	(defmethod :anchors (mass)
		; (. hull :anchors mass) -> (p ...)
		;the cells of a block held from outside it: each wall cell of its
		;ends whose fellow across the joint stands; an end of the ship's own
		;all of it that stands; and none of a turret's, which is loose
		(bind '(perim floors wcells & ni nj d &ignore) mass)
		(defq masses (get :masses this) out (list) blocks (get :blocks this) near_by (if (> d 0) (third (elem-get masses (dec d))))
			far_by (if (< d (dec blocks)) (third (elem-get masses (inc d)))))
		(times (if (< d blocks) floors 0)
			(defq row (* (!) perim))
			(times nj
				(defq far (+ row ni nj -1 (neg (!))) near (+ row ni ni nj (!)))
				(if (/= (elem-get (ifn near_by wcells) (if near_by far near)) -1) (push out near))
				(if (/= (elem-get (ifn far_by wcells) (if far_by near far)) -1) (push out far))))
		out)

	(defmethod :stands (p r)
		; (. hull :stands p r) -> :nil | (depth out)
		;how far in r of what is left of it a place in its frame is, of what
		;it is most in, and the way out: its parts standing and the pieces
		;at rest, none that flies
		(defq world (get :world this) recs (get :recs this) most +double_0 out :nil)
		(each (lambda ((thing depth way))
				(and (> depth most) (or (elem-get (elem-get recs thing) +rec_mass) (. world :asleep? thing))
					(setq most depth out way)))
			(. world :near p r (get :loose_types this)))
		(if out (list most (nums-scale out +double_-1))))

	(defmethod :build (tree)
		; (. hull :build tree) -> hull
		;its blocks made live, (hull-tree)
		(. this :floor :nil +hull_lost)
		(. this :gravity (const (doubles +double_0 +double_0 +double_0)))
		(when tree
			(def this :blocks (length (first tree)))
			(. this :make-tree (first tree) (second tree)))
		(. this :batches))

	(defmethod :foot? (d p)
		; (. hull :foot? d p) -> :t | :nil
		;does section p of block d, (hull-feet), stand yet
		(enum-bind +mass (elem-get (get :masses this) d) wcells bcells)
		(defq walls (length wcells))
		(/= (if (< p walls) (elem-get wcells p) (elem-get bcells (- p walls))) -1))

	(defmethod :turret_loose (row type places vel spin)
		; (. hull :turret_loose row type places vel spin) -> hull
		;the turret of a row of its host's table come off it, whole, its
		;base, its house and its guns at places, (at turn) each, as they are
		;now, so fast and turning so
		(defq id (n2d (+ +turret_ids row)))
		(bind '(ms tree) (turret-tree type places id +hull_kind))
		(push (get :turret_ups this) (list id (quat-vec3-rot (second (first places)) +battery_y)))
		(defq d (length (get :masses this)))
		(. this :make-tree ms tree)
		(defq thing (first (elem-get (elem-get (get :masses this) d) +mass_wcells)))
		(wreck-wake this thing (elem-get (get :recs this) thing) vel spin)
		this)

	(defmethod :walls (key walls)
		; (. hull :walls key walls) -> hull
		;what stands round it, ((shape (at turn)) ...), in its frame, for
		;what comes loose to be knocked off, met by nothing else of it, let
		;go of by its key, (:unwall)
		(each (lambda ((shape (at turn)))
				(. (get :world this) :fix key :ground at shape :turn turn :type +type_station :mask (get :loose_types this)))
			walls)
		this)

	(defmethod :unwall (key)
		; (. hull :unwall key) -> hull
		;walls gone, (:walls)
		(. (get :world this) :unfix key)
		this)

	(defmethod :stepping ()
		; (. hull :stepping) -> hull
		;the parts of each turret come apart, (:turret_opened), meet all
		;there is again once none of them is in another
		(when (nempty? (get :opening this))
			(defq world (get :world this) mover (. world :mover) moving (get :moving this))
			(def this :opening (filter (lambda (parts)
					(defq here (filter (# (find %0 moving)) parts)
						in (some (lambda (a)
							(some (lambda ((b &ignore)) (and (/= a b) (find b here)))
								(. world :within (. world :bound a) (. mover :place a) +type_part :nil (. mover :turned a)))) here))
					(unless in (each (# (. world :mask %0 +collide_all)) here))
					in)
				(get :opening this))))
		this)

	(defmethod :turret_opened (parts up)
		; (. hull :turret_opened parts up) -> hull
		;the parts of a turret just come apart, up the way up it had as it
		;stood, sent along its own axis as it is now turned: its base, faster
		;its house, and faster still a gun over it, or two as fast as the
		;house and out either side of it, all as fast across the axis; and
		;meeting nothing loose till each is clear of the others, (:stepping),
		;so none goes through another
		(defq world (get :world this) mover (. world :mover) recs (get :recs this) lead (first parts)
			q (. mover :turned lead))
		(enum-bind +rec (elem-get recs lead) lay)
		(defq axis (quat-vec3-rot (if lay (quat-mul q (quat-conj (second lay))) q) up)
			mean (nums-scale (reduce (# (nums-add %0 (. mover :velocity %1))) parts (const (doubles +double_0 +double_0 +double_0))) (/ +double_1 (n2d (length parts))))
			mean (nums-sub mean (nums-scale axis (nums-dot mean axis)))
			;which storey each is of, and the guns if two, and the way from the
			;one to the other
			storeys (map (# (turret-leaf-storey (elem-get (elem-get (elem-get recs %0) +rec_slot) +slot_name))) parts)
			guns (filter (# (= (elem-get storeys (find %0 parts)) +storey_guns)) parts) side :nil)
		(when (= (length guns) 2)
			(setq side (nums-sub (. mover :place (first guns)) (. mover :place (second guns)))
				side (nums-scale (vec-norm (nums-sub side (nums-scale axis (nums-dot side axis)))) +turret_part)))
		(each (lambda (thing storey)
				(defq rung (if side (min storey +storey_house) storey)
					want (nums-add mean (nums-scale axis (+ +turret_out (* (n2d rung) +turret_part)))))
				(and side (= storey +storey_guns)
					(setq want ((if (= thing (first guns)) nums-add nums-sub) want side)))
				(. mover :push thing (nums-sub want (. mover :velocity thing)))
				(. world :mask thing (bit-mask +type_ground +type_whole +type_station)))
			parts storeys)
		(push (get :opening this) parts)
		this)

	(defmethod :blast (at &optional far)
		; (. hull :blast at [far]) -> broke
		;as the library's; but a turret it opens comes apart so none of it
		;goes through another, (:turret_opened); and what of a turret it
		;throws goes out from what the turret stood on, +turret_out at least,
		;never into it, where it would be seen no more nor shot
		(defq recs (get :recs this) mover (. (get :world this) :mover)
			;by their records, as a part may take the number of what it was of
			was (map (# (elem-get recs %0)) (get :moving this)) broke (.super this :blast at far))
		(each (lambda ((id up))
				(defq parts (filter (# (= (elem-get (elem-get recs %0) +rec_id) id)) (get :moving this))
					opened (filter (# (and (= (elem-get (defq rec (elem-get recs %0)) +rec_rung) +rung_leaf) (not (find rec was)))) parts))
				(if (nempty? opened) (. this :turret_opened opened up))
				(when (nempty? parts)
					(defq out (reduce (# (min %0 (nums-dot (. mover :velocity %1) up))) parts +turret_out))
					(if (< out +turret_out) (each (# (. mover :push %0 (nums-scale up (- +turret_out out)))) parts))))
			(get :turret_ups this))
		broke)

	(defmethod :hull_draws (vals pvals pics files turret_files)
		; (. hull :hull_draws vals pvals pics files turret_files) -> draws
		;this frame's draws of it, (:draws), its turrets' by shaders of
		;their own, as their shapes are the station's
		(defq turrets_from (get :turret_mesh this))
		(map (# (if (>= (first (first %0)) turrets_from) (push (most %0) turret_files) %0))
			(. this :draws vals pvals pics files files)))
	)

;module
(export-symbols '(+hull_keys hull-meshes hull-tree hull-feet))
(export-classes '(Hull-wreck))
(env-pop)
