(import "lib/task/jobs.inc")
(import "lib/gpu/vp.inc")
(import "lib/mesh/field.inc")
(import "lib/mesh/rock.inc")
(import "./ring.inc")
(import "./jobs.inc")
(import "lib/math/random.inc")
(import "lib/math/vector.inc")

;a child of Trench's farm: it makes a chunk of the trench of a seed,
;ring.inc, and the buildings beside it, a spoke's shaft or the hub, or the
;craft, the mesh of its field, its corners as the shaders want them, and
;sends them back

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

(defun make-chunk (key mbox seed k)
	(defq verts (shader-verts-str (cond
			((= k +fighter_job) (field-corners (field-load "apps/demos/trench/parts/fighter.shader") 48))
			((>= k +rock_job) (make-rock (- k +rock_job)))
			((>= k +turret_job) (field-corners (field-load (cat "apps/demos/trench/parts/turret_"
				(if (= k +turret_job) "base" "head") ".shader")) 40))
			((= k +hub_job) (ring-hub))
			((>= k +shaft_job) (ring-shaft (- k +shaft_job)))
			((ring-chunk seed k))))
		split (length verts)
		reply (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_seed seed)
			(+chunk_reply_num k)
			(+chunk_reply_split split)))
	(mail-send mbox (if (< k +shaft_job)
		(cat reply verts (shader-verts-str (ring-buildings-mesh seed k '())))
		(cat reply verts))))

(defun main ()
	;work done ahead of need, in the band after the apps', (task-band
	;:background): on a node it shares with the app's frames, they come
	;first and it fills what is left
	(task-band :background)
	(job-child 1000000 (lambda (msg mbox)
			(make-chunk (getf msg +job_key) (getf msg +job_reply)
				(getf msg +chunk_seed) (getf msg +chunk_num)))))
