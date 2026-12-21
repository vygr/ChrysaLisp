(import "lib/task/jobs.inc")
(import "lib/gpu/vp.inc")
(import "lib/mesh/field.inc")
(import "lib/mesh/rock.inc")
(import "./ring.inc")
(import "./jobs.inc")
(import "lib/math/random.inc")
(import "lib/math/vector.inc")
(import "lib/files/cache.inc")

;a child of Trench's farm: it makes a chunk of the trench of a seed,
;ring.inc, and the buildings beside it, a spoke's shaft or the hub, or the
;craft, the mesh of its field, its corners as the shaders want them, and
;sends them back. Each is kept, lib/files/cache.inc, a chunk by its seed
;and number, the rest by their number alone, and the files whose code
;makes them, this file and all it imports, so each is made the once,
;Trench keeping +cache_kept bytes of them
(defq +cache_kept (* 1024 1024 1024))

(defun make-rock (n)
	; (make-rock n) -> floats
	;stray rock n of three, lib/mesh/rock.inc, a squashed lump broken by
	;three planes with two bites out of it, of numbers of its own
	(bind '(a b c d e f g h) (rnd-picks (+ 77 n) 8))
	(rock-corners 40 (doubles (* a +double_10) (* b +double_10) (* c +double_10))
		(list +double_1 (+ (const (n2d 0.7)) (* +double_1/5 d)) (+ (const (n2d 0.6)) (* +double_1/5 e)))
		(map (lambda (u) (bind '(x y z) (vec-norm (doubles (- u +double_1/2) (- f +double_1/2) (- (* u g) +double_1/2))))
				(list x y z (const (n2d 0.55))))
			(list a c e))
		(list (list (- h +double_1/2) +double_1/2 +double_0 (const (n2d 0.3))) (list +double_0 (- b +double_1/2) +double_1/2 +double_1/4))))

(defun chunk-made (seed k)
	; (chunk-made seed k) -> str
	;chunk k of the trench of a seed and the buildings beside it, or the
	;shaft, the hub, a turret's part, the fighter or a rock of its number,
	;as sent: how long its mesh is, a long, then its mesh, then a chunk's
	;buildings
	(defq verts (shader-verts-str (cond
			((= k +part_fighter) (field-corners (field-load "apps/demos/trench/parts/fighter.shader") 48))
			((within k +part_rock) (make-rock (- k +part_rock)))
			((= k +part_turret_base) (field-corners (field-load "apps/demos/trench/parts/turret_base.shader") 40))
			((= k +part_turret_head) (field-corners (field-load "apps/demos/trench/parts/turret_head.shader") 40))
			((= k +part_hub) (ring-hub))
			((within k +part_shaft) (ring-shaft (- k +part_shaft)))
			((ring-chunk seed k)))))
	(cat (char (length verts) +long_size) verts
		(if (< k +ring_chunks) (shader-verts-str (ring-buildings-mesh seed k '())) "")))

(defun make-chunk (key mbox seed k)
	(defq made (cache-made "trench" (if (< k +ring_chunks) (cat "chunk " (str seed) " " (str k)) (cat "part " (str k)))
			(cache-imports "apps/demos/trench/child.lisp") (# (chunk-made seed k)) +cache_kept)
		reply (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_seed seed)
			(+chunk_reply_num k)
			(+chunk_reply_split (get-long made 0))))
	(mail-send mbox (cat reply (slice made +long_size -1))))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-chunk (getf msg +job_key) (getf msg +job_reply)
				(getf msg +chunk_seed) (getf msg +chunk_num)))))
