(import "lib/task/jobs.inc")
(import "lib/gpu/vp.inc")
(import "lib/files/cache.inc")
(import "./buildings.inc")
(import "./jobs.inc")

;a child of Armour's farm: it makes a tile of the city of a seed, city.inc,
;or its buildings, buildings.inc, as seen far off, or the badlands round
;it, its corners as the shaders want them; or a building as one object,
;its leaves of the library, or its tree's sub-objects as it breaks, of
;the library's leaves too, parts.inc;
;and sends them back. Each is kept, lib/files/cache.inc, by its seed and
;number, and the files whose code makes them, this file and all it
;imports, so each is made the once, Armour keeping +cache_kept bytes of
;them
(defq +cache_kept (* 1024 1024 1024))

;the faces of a box a plinth has, (trim-box): all but its underside
(defq +plinth_faces 61)

(defun tile-made (seed k gone)
	; (tile-made seed k gone) -> str
	;tile k of the city of a seed, or its buildings but those gone, or its
	;badlands, as sent
	(shader-verts-str (cond
		((= k +bad_job) (city-badlands seed))
		((>= k +build_job) (city-buildings (city-plan seed) (- k +build_job) gone))
		((city-tile (city-plan seed) k)))))

(defun tree-of (seed k)
	; (tree-of seed k) -> (plan ms tree)
	;a building's tree, by its block and its place in it
	(defq plan (city-plan seed) b (/ k +tree_block)
		id (elem-get (parts-ids plan b) (% k +tree_block))
		ms (filter (# (= (elem-get %0 7) id)) (city-masses plan (% b +blocks) (/ b +blocks))))
	(bind '(tree &ignore) (parts-building plan ms))
	(list plan ms tree))

(defun object-leaves (ms tree)
	; (object-leaves ms tree) -> (keys counts insts sheets)
	;a building's leaves as the library has them, leaves.inc: its shapes,
	;each with the faces of it its top has, (parts-kept), how many of each,
	;their instances, one floats, a shape's after another's, and its
	;plinths as boxes; and the vertices of the whole shapes of its own, a
	;sheet's, as the app has only those it makes
	(defq groups (Fmap 31) keys (list) add (lambda (key inst)
			(unless (defq got (. groups :find key)) (push keys key) (. groups :insert key (setq got (list))))
			(push got inst))
		hook *leaf_box*)
	(defq leaves (list))
	(each (lambda (mass) (each (lambda (storey) (each (lambda (sec) (setq leaves (cat leaves (elem-get sec 5))))
		(elem-get storey 5))) (elem-get mass 5))) (elem-get tree 5))
	;each with only the faces its building drawn whole has of it, none if
	;it has none
	(each (lambda (leaf mask)
			(and (/= mask 0) (defq lk (elem-get leaf 7)) (add (first lk) (leaf-hide (second lk) mask))))
		leaves (parts-kept leaves ms))
	(setq *leaf_box* (lambda (x0 y0 z0 x1 y1 z1 kind id &)
		(defq lo (doubles x0 y0 z0))
		(add "box" (leaf-hide (leaf-inst lo (quat-unity) (doubles (- x1 x0) (- y1 y0) (- z1 z0)) kind id lo
			+double_0 +double_0 +double_0 +double_0) +plinth_faces))))
	(each (# (box-plinth :nil %0)) ms)
	(setq *leaf_box* hook)
	(defq groups (map (# (. groups :find %0)) keys))
	(list keys (map (const length) groups) (nums-convert (apply (const cat) (map (# (apply (const cat) %0)) groups)) (floats))
		(map (# (list %0 (nums-convert (leaf-shape %0) (floats))))
			(filter (# (starts-with "sheet" %0)) keys))))

(defun object-made (seed k code)
	; (object-made seed k code) -> str
	;a building as one object, its leaves as the library has them,
	;(object-leaves); and its sub-objects kept as they are made of the
	;same tree, a tree job's, so a shot at it finds them made
	(bind '(plan ms tree) (tree-of seed k))
	(cache-made "armour" (cat "tree " (str seed) " " (str k)) code (# (parts-tree-str plan ms tree)) +cache_kept)
	(defq out (string-stream (cat "")))
	(setq *plan_making* plan *far_mark* +double_0)
	(tree-save out (object-leaves ms tree) :nil :t)
	(str out))

(defun make-tile (key mbox seed k gone)
	(defq code (cache-imports "apps/demos/armour/child.lisp")
		made (cond
			((>= k +object_job)
				(defq t (- k +object_job))
				(cache-made "armour" (cat "object " (str seed) " " (str t)) code (# (object-made seed t code)) +cache_kept))
			((>= k +tree_job)
				(defq t (- k +tree_job))
				(cache-made "armour" (cat "tree " (str seed) " " (str t)) code
					(# (bind '(plan ms tree) (tree-of seed t)) (parts-tree-str plan ms tree)) +cache_kept))
			;one without what was broken is of this battle alone, not kept: they
			;had come to near half of what is, and put the buildings out of it
			((nempty? gone) (tile-made seed k gone))
			((cache-made "armour" (cat "tile " (str seed) " " (str k)) code (# (tile-made seed k gone)) +cache_kept)))
		reply (setf-> (str-alloc +city_reply_size)
			(+job_reply_key key)
			(+city_reply_num k)))
	(mail-send mbox (cat reply made)))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	;taken for an orphan after 30 s with nothing, longer than Armour keeps a
	;farm with nothing to do, +farm_idle, so no child goes of its own accord
	;while its farm is open: the farm tells them all to go
	(job-child 30000000 (lambda (msg mbox)
			(make-tile (getf msg +job_key) (getf msg +job_reply)
				(getf msg +city_job_seed) (getf msg +city_job_num)
				(push (doubles) (slice msg +city_job_data -1))))))
