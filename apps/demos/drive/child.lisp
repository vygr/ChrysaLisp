(import "lib/gpu/vp.inc")
(import "./chunk.inc")

;a child of Drive's farm: it makes a chunk of the land or a piece of the
;road, chunk.inc, and sends back its box and its mesh as the shaders want
;it, and a land's trees, every one of them put in place by a kernel,
;trees.inc. A chunk is of the circuit's seed and its place alone: the
;circuit of a seed is made the first time it is wanted and kept, the last
;+circuits_kept of them, so going back to one costs nothing; the farm
;and its children last as long as the app, whatever circuit it is on.
;The kernel and each kind of tree's mesh at each level of detail are made
;the first time they are wanted, and kept

(defq +circuits_kept 8 circuits (list) kernel :nil units (Fmap 11))

(defun circuit-of (seed)
	; (circuit-of seed) -> circuit
	;the circuit of a seed, kept, the most recently wanted first
	(cond
		((defq at (some (# (if (= (first %0) seed) (!))) circuits))
			(defq kept (elem-get circuits at))
			(setq circuits (cat (list kept) (erase circuits at (inc at)))))
		((setq circuits (cat (list (defq kept (list seed (circuit-make seed))))
			(slice circuits 0 (min (length circuits) (dec +circuits_kept)))))))
	(second kept))

(defun unit-of (kind fine)
	; (unit-of kind fine) -> floats
	(defq key (cat (str kind) " " (str fine)))
	(unless (defq unit (. units :find key))
		(. units :insert key (setq unit (tree-unit kind fine))))
	unit)

(defun trees-of (places level)
	; (trees-of places level) -> floats
	;each kind's trees placed, a mesh of the kind as fine as the level is
	;near, all of them one mesh
	(unless kernel (setq kernel (tree-kernel)))
	(defq out (floats))
	(each (lambda (trees)
			(when (nempty? trees)
				(setq out (cat out (tree-place kernel (unit-of (!) level) trees))))
			(task-slice))
		places)
	out)

;how long a child waits for its next job before it goes of itself: an
;hour, as long as the app, which tells it to go when it closes. A child
;that went of itself would say so to the mailbox of its last job, which
;a change of circuit has let go of, (:reply_to), and the farm would not
;hear it had gone, its next jobs lost
(defq +child_waits 3600000000)

(defun main ()
	;a child waits for its next chunk, kept for the app's life, so what it
	;has made, the circuits and the trees' meshes, it keeps
	(job-child +child_waits (lambda (msg mbox)
			(bind '(key reply id kind level seed x z sx sy sz) (getf-> msg +job_key +job_reply +chunk_id
				+chunk_kind +chunk_level +chunk_seed +chunk_x +chunk_z +chunk_sun_x +chunk_sun_y +chunk_sun_z))
			(bind '(box mesh places) (cond
				((= kind +chunk_road) (cat (chunk-road (circuit-of seed) x) (list (list))))
				((= kind +chunk_shade) (cat (chunk-shade (circuit-of seed) level x z
					(doubles (/ (n2d sx) +sun_scale) (/ (n2d sy) +sun_scale) (/ (n2d sz) +sun_scale))) (list (list))))
				((chunk-land (circuit-of seed) level x z))))
			(defq mesh (shader-verts-str (nums-convert mesh (floats)))
				trees (if (nempty? places) (shader-verts-str (trees-of places level)) ""))
			(mail-send reply (cat (slice (setf-> (str-alloc +chunk_reply_size)
					(+job_reply_key key) (+chunk_reply_id id) (+chunk_reply_mesh (length mesh))) 0 +chunk_reply_size)
				(doubles-str box) mesh trees)))))
