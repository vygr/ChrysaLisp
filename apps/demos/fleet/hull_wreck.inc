;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, a ship's hull as what can be wrecked, lib/wreck/: its blocks,
; ./block.inc, each a mass of its own, laid end to end along x in one
; frame, joined where a red collar is. Nothing pulls on it and it has no
; floor: what comes loose drifts off as it was thrown.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/fleet/fittings.inc")
(import "lib/wreck/wreck.inc")

;module
(env-push)

(defun hull-keys ()
	; (hull-keys) -> (key ...)
	(cat (list +block_key) (map (const first) +fittings)))

;the shapes of its leaves by their keys, in the order of their meshes, the
;kind of it, how far off a thing is let go of, and how long a piece a
;missile flies past
(defq +hull_keys `',(hull-keys) +hull_kind +double_1 +hull_lost (n2d 600) +hull_small +double_3)

(defun hull-meshes ()
	; (hull-meshes) -> (floats ...)
	;the shapes its leaves are of, in the order of +hull_keys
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

(defclass Hull-wreck (render files ids mesh) (Wreck render ids (first files) (exec `(lambda (key) (+ ,mesh (ifn (find key ,+hull_keys) 0)))))
	; (Hull-wreck render files ids mesh) -> wreck
	;a ship's hull, its leaves' shapes the meshes from mesh on, what the
	;library asks for far off, of which it has none, the first; made live
	;by (:build)

	(defmethod :aim_small () +hull_small)

	(defmethod :anchors (mass)
		; (. hull :anchors mass) -> (p ...)
		;the cells of a block held from outside it: each wall cell of its
		;ends whose fellow across the joint stands; an end of the ship's own
		;all of it that stands
		(bind '(perim floors wcells & ni nj d &ignore) mass)
		(defq masses (get :masses this) out (list) near_by (if (> d 0) (third (elem-get masses (dec d))))
			far_by (if (< d (dec (length masses))) (third (elem-get masses (inc d)))))
		(times floors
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
		(. this :make-tree (first tree) (second tree))
		(. this :batches))
	)

;module
(export-symbols '(+hull_keys hull-meshes hull-tree))
(export-classes '(Hull-wreck))
(env-pop)
