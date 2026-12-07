;a child of train.lisp's farm: a race of the drivers trained against each
;other, train.inc, and how each did sent back. A job is a tree, (key seed
;laps kept seats tried record): the drivers as train.lisp last kept them,
;kept (file step round keeps), the file and which keeping of it, the
;training's drivers then those it last published; a seat each on the grid
;from the back, the place of a kept driver in it, or :t
;for the one tried, tried (sign sigma description kind params), its
;network made of them and moved by the noise of seed and sigma, plus with
;sign 1, minus with -1, (es-trial), :nil if none is; raced on the circuit
;of seed so many laps, (trial-race); and record, (name), the race on
;the circuit of the name recorded as it runs, through lz4 to memory, each
;car named by its driver's id and in its colour, :nil if it is not. Its
;answer, (key score results size) as text and the recording's size bytes
;after it: the tried one's score, (trial-score), and each seat's (time
;touches place), the times in milliseconds. It keeps the drivers it has
;read and the circuits it has made, and goes when told to, or when it has
;had nothing to do a while
(import "lib/task/jobs.inc")
(import "lib/nn/es.inc")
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
		(bind '(& & & drivers & published) (tree-load (file-stream (first kept))))
		(setq *child_kept* (str kept)
			*child_drivers* (map (lambda ((id & description kind params & & argb &ignore))
					(list id (race-brain (nn-model description kind) params) argb))
				(cat drivers published))))
	*child_drivers*)

(defun child-race (seed laps seats tried record)
	; (child-race seed laps seats tried record) -> (results recording)
	;the race of a job, and its recording, "" if it is not recorded
	(defq drivers *child_drivers* at (find :t seats)
		brains (map (lambda (seat)
				(if (eql seat :t)
					(progn
						(bind '(sign sigma description kind params) tried)
						(race-brain (nn-model description kind) (if (/= sign 0) (es-trial params seed sigma sign) params)))
					(second (elem-get drivers seat))))
			seats))
	(cond
		;a recording, if its stages are there, each wait for a while only
		((and record (defq sink (string-stream (cat ""))
				pipe (stages-write sink (list (stage "lib/streams/lz4.inc" 'lz4-compress)))))
			(defq recorder (cast-recorder (first pipe)) done (second pipe))
			(elem-set pipe 0 :nil)
			(defq results (trial-race seed brains laps at
				(list (first record) (map (lambda (seat) (cat "#" (str (first (elem-get drivers seat))))) seats)
					(map (lambda (seat) (third (elem-get drivers seat))) seats) recorder)))
			;let go of, its stages see its end and write the last of it, a
			;recording not all written in a while none
			(elem-set recorder 1 :nil)
			(list results (if (mail-read-timeout done +stages_patience) (str sink) "")))
		((list (trial-race seed brains laps at) ""))))

(defun main ()
	(job-child 30000000 (lambda (msg mbox)
			(bind '(key seed laps kept seats tried record) (tree-load (string-stream (slice msg +job_size -1))))
			(child-drivers kept)
			(defq at (find :t seats))
			(bind '(results recording) (child-race seed laps seats tried record))
			(mail-send (getf msg +job_reply)
				(cat (setf-> (str-alloc +job_reply_size) (+job_reply_key (getf msg +job_key)))
					(str (list key (if at (n2i (* (trial-score (elem-get results at)) +child_milli)) 0)
						(map (lambda ((t touches place)) (list (n2i (* t +child_milli)) touches place)) results)
						(length recording)))
					recording)))))
