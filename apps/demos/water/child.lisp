(import "lib/math/scene.inc")
(import "./chunk.inc")
(import "./route.inc")
(import "./fish.inc")
(import "lib/physics/bake.inc")
(import "lib/files/cache.inc")

;a child of Water's farm: it makes a chunk of the reef, chunk.inc, and
;sends back the stones on its floors and its mesh as the shaders want it;
;or a job of one cube, the mesh of a kind of stone, stones.inc, or of
;weed, weeds.inc, the kind, before a stone's finest mesh its shape in
;the world, baked here of it, lib/physics/bake.inc; or of two cubes, the mesh of a kind of fish,
;fish.inc,
;and how fine after the job; or a job of no cubes, the line
;of the auto pilot along a tunnel or over the reef, route.inc, the curve
;it is round after the job, and back its places. Its kernels and the
;field's functions are made the first time

;a chunk, and a stone's mesh, are kept, lib/files/cache.inc, by its place
;and how fine, or its kind and how fine, and the files whose code makes
;it, this file and all it imports and the shaders they load, so each is
;made the once, Water keeping +cache_kept bytes of them
(defq kernels :nil funcs :nil +cache_kept (* 1024 1024 1024))

(defun make-route (key mbox id cave data)
	(unless funcs (setq funcs (route-funcs)))
	(defq pts (partition (push (doubles) data) 3)
		line (doubles-str (route-line funcs pts (/= cave 0)))
		reply (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_id id)))
	(mail-send mbox (cat (slice reply 0 +chunk_reply_size) line)))

(defun chunk-sent (x y z cubes)
	; (chunk-sent x y z cubes) -> str
	;a chunk as it is sent, how many stones, a long, then its stones and
	;its mesh
	(unless kernels (setq kernels (chunk-kernels)))
	(bind '(stones mesh) (chunk-mesh kernels x y z cubes))
	(cat (char (/ (length stones) +lying_size) +long_size) (doubles-str stones)
		(shader-verts-str (nums-convert mesh (floats)))))

(defun make-chunk (key mbox id x y z cubes)
	(defq sent (cache-made "water" (cat "chunk " (str x) " " (str y) " " (str z) " " (str cubes))
			(cache-imports "apps/demos/water/child.lisp") (# (chunk-sent x y z cubes)) +cache_kept)
		reply (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_id id)
			(+chunk_reply_stones (get-long sent 0))))
	(mail-send mbox (cat (slice reply 0 +chunk_reply_size) (slice sent +long_size -1))))

(defun make-stone (key mbox id kind fine)
	(defq reply (slice (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_id id)) 0 +chunk_reply_size))
	(cond
		;a stone, its finest with its shape before it
		((< kind +stone_kinds)
			(mail-send mbox (cat reply (cache-made "water" (cat "stone " (str kind) " " (str fine)) (cache-imports "apps/demos/water/child.lisp")
				(lambda ()
					(defq mesh (stone-mesh kind fine))
					(cat (if (= fine 0) (bake-mesh mesh 13) "") (shader-verts-str mesh)))
				+cache_kept))))
		((mail-send mbox (cat reply (weed-mesh (- kind +stone_kinds) fine))))))

(defun make-fish (key mbox id kind)
	(defq reply (setf-> (str-alloc +chunk_reply_size)
			(+job_reply_key key)
			(+chunk_reply_id id)))
	(mail-send mbox (cat (slice reply 0 +chunk_reply_size) (fish-mesh kind))))

(defun main ()
	;a child waits a while for its next chunk, they are wanted now and then
	;as the diver goes on, not all at once. Work done ahead of need, in the
	;band after the apps', (task-band :background): on a node it shares
	;with the app's frames, they come first and it fills what is left
	(task-band :background)
	(job-child (const (* 30 +second)) (lambda (msg mbox)
			(bind '(key reply id x y z cubes) (getf-> msg +job_key +job_reply +chunk_id
				+chunk_x +chunk_y +chunk_z +chunk_cubes))
			(case cubes
				(0 (make-route key reply id x (slice msg +chunk_size -1)))
				(1 (make-stone key reply id x y))
				(2 (make-fish key reply id x))
				(:t (make-chunk key reply id x y z cubes))))))
