(import "lib/gpu/vp.inc")
(import "lib/collections/tree.inc")
(import "./chunk.inc")
(import "./line.inc")
(import "lib/files/cache.inc")

;a child of Drive's farm: it makes a chunk of the land or a piece of the
;road, chunk.inc, and sends back its box and its mesh as the shaders want
;it, and a land's trees, each kind's a list of its instances, trees.inc;
;or a kind of tree's mesh at a level of detail, which the app draws as
;each of them; or the circuit itself, with its line and the speed it is
;driven at, line.inc, for the app, which waits on none of it. A chunk
;is of the circuit's seed and its place alone: the circuit of a seed is
;made the first time it is wanted and kept, the last +circuits_kept of
;them; each kind of tree's mesh at each level of detail is made the first
;time it is wanted, and kept. A child goes when it has had nothing to do
;for +child_waits, and the farm starts another; the app starts them all
;again for a new circuit. The circuit, each chunk of land and piece of
;road, and each kind of tree's mesh, as sent, are kept, lib/files/cache.inc, by the seed and the place
;and the files whose code makes them, this file and all it imports, so
;each is made the once, by one child of all of them, and read back by
;the rest and in every run after, Drive keeping +cache_kept bytes of
;them, chunk.inc

(defq +circuits_kept 8 circuits (list) units (Fmap 11)
	+chunk_head (* 5 +long_size))

(defun child-sources ()
	; (child-sources) -> paths
	(cache-imports "apps/demos/drive/child.lisp"))

(defun circuit-sent (seed)
	; (circuit-sent seed) -> str
	;the circuit of a seed and its line, as a tree, binary: all of it but
	;its land's native functions, made again where it comes of its shift
	;and hills, :land_of, (circuit-land). Empty if the seed has none. Kept,
	;so made the once
	(cache-made "drive" (cat "circuit " (str seed)) (child-sources)
		(lambda ()
			(cond
				((defq c (circuit-make seed))
					(line-of c)
					(defq land (. c :find :land) stream (memory-stream))
					(. c :insert :land_of (list (first land) (second land)))
					(tree-save stream c '(:land) :t)
					(defq size (stream-seek stream 0 2))
					(stream-seek stream 0 0)
					(read-blk stream size))
				("")))
		+cache_kept))

(defun circuit-of (seed)
	; (circuit-of seed) -> :nil | circuit
	;the circuit of a seed, made of what is sent of it, its land's
	;functions made again as the app makes them; kept, the most recently
	;wanted first
	(cond
		((defq at (some (# (if (= (first %0) seed) (!))) circuits))
			(defq kept (elem-get circuits at))
			(setq circuits (cat (list kept) (erase circuits at (inc at)))))
		(:t (defq c :nil)
			(when (nempty? (defq sent (circuit-sent seed)))
				(setq c (tree-load (string-stream sent)))
				(bind '(shift hills) (. c :find :land_of))
				(. c :insert :land (circuit-land shift hills)))
			(setq circuits (cat (list (defq kept (list seed c)))
				(slice circuits 0 (min (length circuits) (dec +circuits_kept)))))))
	(second kept))

(defun unit-of (kind fine)
	; (unit-of kind fine) -> floats
	(defq key (cat (str kind) " " (str fine)))
	(unless (defq unit (. units :find key))
		(. units :insert key (setq unit (tree-unit kind fine))))
	unit)

;how long a child waits for its next job before it goes of itself, so a
;ride held still does not keep a node's worth of children and what they
;made: it says so to the mailbox of its last job, which is the farm's as
;long as the circuit is, a new circuit starting every child again
(defq +child_waits 30000000)

(defun chunk-sent (kind level seed x z)
	; (chunk-sent kind level seed x z) -> str
	;a chunk of land, a piece of road or a kind of tree's mesh, as it is
	;sent: how long its mesh is and each kind's trees, five longs, then its
	;box, its mesh as the shaders want it and each kind's trees, its
	;instances
	(bind '(box mesh places) (cond
		((= kind +chunk_road) (cat (chunk-road (circuit-of seed) x) (list (list))))
		;a kind of tree's mesh, x the kind, at a level of detail
		((= kind +chunk_unit) (list (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0) (unit-of x level) (list)))
		((chunk-land (circuit-of seed) level x z))))
	(defq mesh (shader-verts-str (nums-convert mesh (floats)))
		trees (map (lambda (k) (if (and (< k (length places)) (nempty? (elem-get places k)))
				(shader-verts-str (elem-get places k)) "")) '(0 1 2 3)))
	(cat (char (length mesh) +long_size) (apply (const cat) (map (# (char (length %0) +long_size)) trees))
		(doubles-str box) mesh (apply (const cat) trees)))

(defun chunk-kept (kind level seed x z)
	; (chunk-kept kind level seed x z) -> str
	;a chunk of land, a piece of road or a kind of tree's mesh as sent,
	;kept, so made the once, a tree's by its kind and level alone
	(cache-made "drive" (cond
			((= kind +chunk_unit) (cat "tree " (str x) " " (str level)))
			((cat (if (= kind +chunk_road) "road " "land ") (str seed) " " (str level) " " (str x) " " (str z))))
		(child-sources) (# (chunk-sent kind level seed x z)) +cache_kept))

(defun main ()
	;a child waits for its next chunk, keeping what it has made, the
	;circuits and the trees' meshes, while it has work. Work done ahead of
	;need, in the band after the apps', (task-band :background): on a node
	;it shares with the app's frames, they come first and it fills what is
	;left
	(task-band :background)
	(job-child +child_waits (lambda (msg mbox)
			(bind '(key reply id kind level seed x z) (getf-> msg +job_key +job_reply +chunk_id
				+chunk_kind +chunk_level +chunk_seed +chunk_x +chunk_z))
			(cond
				((= kind +chunk_circuit)
					;the circuit, its tree where a mesh goes, and no box
					(mail-send reply (cat (slice (setf-> (str-alloc +chunk_reply_size)
							(+job_reply_key key) (+chunk_reply_id id)
							(+chunk_reply_mesh (length (defq sent (circuit-sent seed)))))
							0 +chunk_reply_size)
						(doubles-str (doubles +double_0 +double_0 +double_0 +double_0 +double_0 +double_0)) sent)))
				(:t (defq sent (chunk-kept kind level seed x z))
					(bind '(m t0 t1 t2 t3) (map (# (get-long sent (* %0 +long_size))) '(0 1 2 3 4)))
					(mail-send reply (cat (slice (setf-> (str-alloc +chunk_reply_size)
							(+job_reply_key key) (+chunk_reply_id id) (+chunk_reply_mesh m)
							(+chunk_reply_trees_0 t0) (+chunk_reply_trees_1 t1)
							(+chunk_reply_trees_2 t2) (+chunk_reply_trees_3 t3))
							0 +chunk_reply_size)
						(slice sent +chunk_head -1))))))))
