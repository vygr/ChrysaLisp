;a child of train.lisp's farm: races of the drivers trained against each
;other, train.inc, and how each did sent back. A job is a tree, (key seed
;laps kept seats learner record alone): the drivers as train.lisp last kept them,
;kept (file step round keeps), the file and which keeping of it, the
;training's drivers then those it last published; a seat each on the grid
;from the back, the place of a kept driver in it, or :t for the one
;learning; learner (description kind params spreads races), its network,
;the logs of its spreads, and how many races it learns from, :nil if none
;is: so many races of it, a circuit of a seed each, from seed on, each
;learnt from as it ends, (trial-learn) (rl-learn), its network as it then
;is in the next; else the race of seed, (trial-race); so many laps; and
;record, (name), the race on the circuit of the name recorded as it runs,
;through lz4 to memory, each car named by its driver's id and in its
;colour, :nil if it is not; and alone, each seat raced alone in turn, time
;trials, (child-alone), not a race of them. Its answer, as text (key score results size
;learnt_size), then the learnt as a tree, learnt_size bytes, then the
;recording, size bytes: the score of the one learning, (trial-score), its
;mean, and its (time touches place) each race, else each seat's (time
;touches place) of the race, the times in milliseconds; learnt (params
;spreads loss acts), the learner's network and spreads as it ended, its
;mean loss and how many acts, or nothing. It keeps the drivers it has
;read and the circuits it has made, and goes when told to, or when it has
;had nothing to do a while
(import "lib/task/jobs.inc")
(import "lib/streams/stages.inc")
(import "./train.inc")

(defq +child_milli (n2d 1000)
	;the drivers read, each (id brain argb) in their order, and where and
	;when they were kept
	*child_drivers* (list) *child_kept* :nil)

(defun child-drivers (kept)
	; (child-drivers kept) -> ((id brain argb) ...)
	;the drivers kept, (file step round keeps), read again only when they were
	;kept again: the training's, then those it last published, a seat
	;past the training's one of them
	(unless (eql (str kept) *child_kept*)
		(defq training (tree-load (file-stream (first kept))))
		(setq *child_kept* (str kept)
			*child_drivers* (map (lambda (entry)
					(enum-bind +entry entry id description kind params argb)
					(list id (race-brain (nn-model description kind) params) argb))
				(cat (elem-get training +roster_drivers) (elem-get training +training_published)))))
	*child_drivers*)

(defun child-race (seed laps seats record)
	; (child-race seed laps seats record) -> (results recording)
	;the race of a job, and its recording, "" if it is not recorded
	(defq drivers *child_drivers* brains (map (# (second (elem-get drivers %0))) seats))
	(cond
		;a recording, if its stages are there, each wait for a while only
		((and record (defq sink (string-stream (cat ""))
				pipe (stages-write sink (list (stage "lib/streams/lz4.inc" 'lz4-compress)))))
			(defq recorder (cast-recorder (first pipe)) done (second pipe))
			(elem-set pipe 0 :nil)
			(defq results (trial-race seed brains laps :nil
				(list (first record) (map (# (cat "#" (str (first (elem-get drivers %0))))) seats)
					(map (# (third (elem-get drivers %0))) seats) recorder)))
			;let go of, its stages see its end and write the last of it, a
			;recording not all written in a while none
			(elem-set recorder 1 :nil)
			(list results (if (mail-read-timeout done +stages_patience) (str sink) "")))
		((list (trial-race seed brains laps) ""))))

(defun child-alone (seed laps seats)
	; (child-alone seed laps seats) -> results
	;each seat's driver alone on the circuit of seed, a time trial, in turn:
	;its (time touches place), place 1 as it raced none
	(map (# (first (trial-race seed (list (second (elem-get *child_drivers* %0))) laps)))
		seats))

(defun child-learn (seed laps seats learner)
	; (child-learn seed laps seats learner) -> (results learnt)
	;the races of a learner, each on the circuit of the next seed, learnt
	;from as it ends: its (time touches place) each race, and (params
	;spreads loss acts) as it ended
	(bind '(description kind params spreads races rate) learner)
	(defq drivers *child_drivers* at (find :t seats) agent (race-brain (nn-model description kind) params seed spreads +learn_keep rate)
		brains (map (# (if (eql %0 :t) agent (second (elem-get drivers %0)))) seats) loss +double_0 acts 0)
	(list (map! (lambda ()
				(defq result (trial-learn (+ seed (!)) brains laps at agent))
				(bind '(l n) (rl-learn agent))
				(setq loss (+ loss (* l (n2d n))) acts (+ acts n))
				result)
			'() 0 races)
		(list (elem-get agent +rl_params) (elem-get agent +rl_spreads) (/ loss (n2d (max 1 acts))) acts)))

(defun main ()
	(job-child (const (* 30 +second)) (lambda (msg mbox)
			(bind '(key seed laps kept seats learner record alone) (tree-load (string-stream (slice msg +job_size -1))))
			(child-drivers kept)
			(bind '(results learnt recording) (cond
				(learner (push (child-learn seed laps seats learner) ""))
				(alone (list (child-alone seed laps seats) :nil ""))
				(:t
					(bind '(raced recorded) (child-race seed laps seats record))
					(list raced :nil recorded))))
			(defq learnt_text "")
			(when learnt
				(tree-save (defq out (string-stream (cat ""))) learnt)
				(setq learnt_text (str out)))
			(defq score (if learnt (n2i (* (/ (reduce (# (+ %0 (trial-score %1))) results +double_0)
					(n2d (length results))) +child_milli)) 0))
			(mail-send (getf msg +job_reply)
				(cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key)))
					(str (list key score
						(map (lambda ((t touches place)) (list (n2i (* t +child_milli)) touches place)) results)
						(length recording) (length learnt_text)))
					learnt_text recording)))))
