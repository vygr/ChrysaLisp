(import "lib/gpu/vp.inc")
(import "./chunk.inc")

;a child of Drive's farm: it makes a chunk of the land or a piece of the
;road, chunk.inc, and sends back its box and its mesh as the shaders want
;it, and a land's trees, each kind's a list of its instances, trees.inc;
;or a kind of tree's mesh at a level of detail, which the app draws as
;each of them. A chunk is of the circuit's seed and its place alone: the
;circuit of a seed is made the first time it is wanted and kept, the last
;+circuits_kept of them, so going back to one costs nothing; the farm
;and its children last as long as the app, whatever circuit it is on.
;Each kind of tree's mesh at each level of detail is made the first time
;it is wanted, and kept

(defq +circuits_kept 8 circuits (list) units (Fmap 11))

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
			(bind '(key reply id kind level seed x z) (getf-> msg +job_key +job_reply +chunk_id
				+chunk_kind +chunk_level +chunk_seed +chunk_x +chunk_z))
			(bind '(box mesh places) (cond
				((= kind +chunk_road) (cat (chunk-road (circuit-of seed) x) (list (list))))
				;a kind of tree's mesh, x the kind, at a level of detail
				((= kind +chunk_unit) (list (doubles 0.0 0.0 0.0 0.0 0.0 0.0) (unit-of x level) (list)))
				((chunk-land (circuit-of seed) level x z))))
			;each kind's trees, its instances, as the shaders want them
			(defq mesh (shader-verts-str (nums-convert mesh (floats)))
				trees (map (lambda (k) (if (and (< k (length places)) (nempty? (elem-get places k)))
						(shader-verts-str (elem-get places k)) "")) '(0 1 2 3)))
			(mail-send reply (cat (slice (setf-> (str-alloc +chunk_reply_size)
					(+job_reply_key key) (+chunk_reply_id id) (+chunk_reply_mesh (length mesh))
					(+chunk_reply_trees_0 (length (first trees))) (+chunk_reply_trees_1 (length (second trees)))
					(+chunk_reply_trees_2 (length (third trees))) (+chunk_reply_trees_3 (length (elem-get trees 3))))
					0 +chunk_reply_size)
				(doubles-str box) mesh (apply (const cat) trees))))))
