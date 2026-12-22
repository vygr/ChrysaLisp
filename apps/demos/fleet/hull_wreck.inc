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

(defun hull-keys ()
	; (hull-keys) -> (key ...)
	(cat (list +block_key) (map (const first) +fittings) +turret_leaves))

;the shapes of its leaves by their keys, in the order of their meshes, the
;kind of it, how far off a thing is let go of, and how long a piece a
;missile flies past
(defq +hull_keys `',(hull-keys) +hull_kind +double_1 +hull_lost (n2d 600) +hull_small +double_3 +turret_ids 100 +turret_out +double_2)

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
	(def this :blocks 0 :turret_ups (list) :turret_mesh (+ mesh (- (length +hull_keys) (length +turret_leaves))))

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
		(bind '(& & wcells bcells &ignore) (elem-get (get :masses this) d))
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
		(defq thing (first (third (elem-get (get :masses this) d))))
		(wreck-wake this thing (elem-get (get :recs this) thing) vel spin)
		this)

	(defmethod :blast (at &optional far)
		; (. hull :blast at [far]) -> broke
		;as the library's; and what of a turret it throws goes out from what
		;the turret stood on, +turret_out at least, never into it, where it
		;would be seen no more nor shot
		(defq broke (.super this :blast at far) ups (get :turret_ups this))
		(when (nempty? ups)
			(defq recs (get :recs this) mover (. (get :world this) :mover))
			(each (lambda (thing)
					(defq id (elem-get (elem-get recs thing) +rec_id))
					(when (defq up (some (# (if (= (first %0) id) (second %0))) ups))
						(defq out (nums-dot (. mover :velocity thing) up))
						(if (< out +turret_out) (. mover :push thing (nums-scale up (- +turret_out out))))))
				(get :moving this)))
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
