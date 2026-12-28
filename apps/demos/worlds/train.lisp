;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the bot of Worlds taught to meet the black ball: networks of a few shapes,
; ./nerve.inc, each learning in drills, the best kept, nerve.tre, which the
; bot then has. Run by hand, as a bake is, for so many seconds:
;
;	lisp -r (import {apps/demos/worlds/train.lisp}) (nerve-train 1800)
;
; or on from one there is, its file named last, (nerve-train secs file from).
;
; A round, each network is given to some children, ./train_child.lisp, each
; of which plays drills with it and learns from those: some of its own, and
; some that were not won before, by any of the networks, as the bot wins nine
; in ten and there is little to learn of those. One that is won
; three times one after another is let go of, and is played again till then. What
; they have made of it is put together, the mean of them. Every few rounds
; each is measured, at its likeliest and learning nothing, in drills of
; levels that none learn in, and so is the bot with none, once, and the one
; that nerve.tre has already, to be better than. It is a run that the Telemetry app shows, lib/task/watch.inc:
; of each network how many of a hundred drills it did not win, a drill it
; was too slow in half a one lost, and how much better than the bot with none.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/task/watch.inc")
(import "lib/collections/tree.inc")
(import "./nerve.inc")

;what the farm of children answers to: its tasks, their answers and a tick
(enums +nerve_select 0
	(enum task reply timer))

(defq +nerve_file "apps/demos/worlds/nerve.tre" +nerve_name "Worlds bot"
	;the shapes tried, each with how fast it learns, how many children each has a round and how many drills
	;a child plays, how often they are measured, by how many children and in
	;how many drills each, how many stacks they learn in, and how long one
	;has to answer
	*nerve_shapes* (list (list '(32 32) +rl_rate) (list '(32 32) (const (n2d 0.001))) (list '(64 32) (const (n2d 0.0006)))) +nerve_kids 5 +nerve_drills 12 +nerve_hard 12 +nerve_pool 600 +nerve_every 40 +nerve_judges 15 +nerve_judged 48
	;how many slow ones one lost is as bad as, as the best is chosen
	+nerve_lost 5
	+nerve_stacks 60 +nerve_patience (* 120 +second)
	+nerve_hundred (n2d 100)
	;the farm of children, and its mailboxes, a +nerve_select
	*nerve_farm* :nil *nerve_select* :nil
	;the drills not won, to be played again
	*nerve_hard* (list)
	;the run as it is watched, the round it is in, and what its numbers are,
	;the :outs each +nerve_act, and then what it expects to earn
	*nerve_watch* :nil *nerve_round* 0
	*nerve_units* '(:units "%" :scale 1000 :step :low :measure :high :things "drills"
		:step_title "of each hundred drills those not won, a round, the fewer the better, at the top"
		:measure_title "the best's against those of the bot with no network, above nought fewer"
		:outs ("own" "on" "back" "to it" "off it" "brake" "value")))

(defun nerve-bad (played)
	; (nerve-bad played) -> num
	;how many of a hundred drills were not won, in thousandths
	(bind '(done lost slow &ignore) played)
	(/ (* (+ (* 2 lost) slow) 50000) (max 1 (+ done lost slow))))

(defun nerve-tell (&rest words)
	; (nerve-tell str ...)
	;a line for the one who runs it by hand, at once
	(print (apply (const cat) (map (const str) words)))
	(stream-flush (io-stream 'stdout)))

(defun nerve-say (thing)
	; (nerve-say thing)
	(if *nerve_watch* (watch-say *nerve_watch* thing)))

(defun nerve-job (key what cand seed count stack hard)
	; (nerve-job key what cand seed count stack hard) -> job
	(bind '(description params spreads rate) (ifn cand (list :nil :nil :nil :nil)))
	(defq out (string-stream (cat "")))
	(tree-save out (list key what description params spreads seed count rate stack hard))
	(cat (str-alloc +job_size) (str out)))

(defun nerve-taken ()
	; (nerve-taken) -> (drill ...)
	;some of those not won, of any age, taken out to be played again
	(defq taken (list))
	(times (min +nerve_hard (length *nerve_hard*))
		(defq i (random (length *nerve_hard*)))
		(push taken (elem-get *nerve_hard* i))
		(setq *nerve_hard* (erase *nerve_hard* i (inc i))))
	taken)

(defun nerve-farm (jobs &optional each_n)
	; (nerve-farm jobs [each_n]) -> Fmap
	;each answer by its key; of each_n drills a job, how many are done said
	;as they are. One farm for the whole of a training, as a child keeps the
	;stacks it has made and they take longer to make than to play
	(unless *nerve_farm*
		(setq *nerve_select* (task-mboxes +nerve_select_size)
			*nerve_farm* (Jobs "apps/demos/worlds/train_child.lisp" (elem-get *nerve_select* +nerve_select_task) (elem-get *nerve_select* +nerve_select_reply) (list) :gui)))
	(defq answers (Fmap 31) answered 0 total (length jobs) tried (. *nerve_farm* :tries))
	(. *nerve_farm* :add jobs)
	(mail-timeout (elem-get *nerve_select* +nerve_select_timer) +second 0)
	(while (< answered total)
		(defq idx (mail-select *nerve_select*) msg (mail-read (elem-get *nerve_select* idx)))
		(case idx
			(+nerve_select_task (. *nerve_farm* :launched msg))
			(+nerve_select_reply (when (> (length msg) +job_reply_size)
					(bind '(key &rest answer) (tree-load (string-stream (slice msg +job_reply_size -1))))
					(unless (. answers :find key)
						(. answers :insert key answer)
						(++ answered)
						(if each_n (nerve-say (list :progress *nerve_round* (* answered each_n) (* total each_n))))))
				(. *nerve_farm* :answered msg))
			(:t (mail-timeout (elem-get *nerve_select* +nerve_select_timer) +second 0)
				(. *nerve_farm* :refresh +nerve_patience)
				(when (> (defq tries (. *nerve_farm* :tries)) tried)
					(setq tried tries)
					(nerve-tell "a job given out again, " tries)))))
	(mail-timeout (elem-get *nerve_select* +nerve_select_timer) 0 0)
	answers)

(defun nerve-sum (played)
	; (nerve-sum ((done lost slow secs earned) ...)) -> (done lost slow secs earned)
	(reduce! (# (map (const +) %0 %1)) (list played) (first played) 1 -1))

(defun nerve-mean (vectors)
	; (nerve-mean vectors) -> vector
	(defq out (reduce! (const nums-add) (list vectors) (first vectors) 1 -1))
	(nums-scale out (recip (n2d (length vectors)))))

(defun nerve-judge (cands)
	; (nerve-judge cands) -> ((done lost slow secs earned) ...)
	;each measured in the same drills
	(defq jobs (list))
	(each (lambda (cand) (defq c (!))
			(times +nerve_judges (push jobs (nerve-job (+ (* c 100) (!)) (if cand :measure :bare) cand (+ 900000 (!)) +nerve_judged (cat "valid" (str (/ (!) 2))) '()))))
		cands)
	(defq answers (nerve-farm jobs))
	(map! (lambda () (defq c (!))
			(nerve-sum (map! (# (first (. answers :find (+ (* c 100) (!))))) '() 0 +nerve_judges)))
		'() 0 (length cands)))

(defun nerve-stop? ()
	; (nerve-stop?) -> :t | :nil
	;has one that watches asked it to stop
	(if *nerve_watch* (some (# (eql (first %0) :stop)) (watch-asked *nerve_watch*))))

(defun nerve-shown (played)
	; (nerve-shown played) -> str
	(bind '(done lost slow secs &ignore) played)
	(cat "done " (str done) " lost " (str lost) " slow " (str slow) " secs " (str secs)))

(defun nerve-train (secs &optional file from)
	; (nerve-train secs [file from])
	(defq began (pii-time) seed (logand began 0xffff) round 0 file (ifn file +nerve_file)
		cands (map (lambda ((widths rate)) (defq model (nerve-model widths))
			(list (nn-description model) (nerve-start model) (doubles) rate)) *nerve_shapes*)
		;each on from the one of a file, at its own rate
		cands (if from (progn (bind '(description params) (tree-load (file-stream from)))
			(map (# (list description (cat params) (doubles) (last %0))) cands)) cands)
		bare (first (nerve-judge (list :nil))) worst (lambda ((& lost slow &ignore)) (+ (* +nerve_lost lost) slow)) least (worst bare))
	(nerve-tell "T bare: " (nerve-shown bare))
	;the one the file has already is to be bettered too
	(when (/= 0 (age file))
		(defq had (first (nerve-judge (list (cat (tree-load (file-stream file)) (list (doubles) +rl_rate))))))
		(nerve-tell "T had: " (nerve-shown had))
		(setq least (min least (worst had))))
	(setq *nerve_watch* (watch-alone +nerve_name))
	(nerve-say (list :start +nerve_name (map (lambda ((description &ignore) (widths &ignore)) (list (list (length widths) widths :tanh) description :nil 0 (!))) cands *nerve_shapes*) *nerve_units*))
	(while (and (< (- (pii-time) began) (* secs +second)) (not (nerve-stop?)))
		(defq round_t (pii-time))
		(setq *nerve_round* round)
		(nerve-say (list :step_start round (* (length cands) +nerve_kids +nerve_drills)))
		(defq jobs (list))
		;a child each in turn, so each has as many of the hard ones
		(times +nerve_kids
			(defq kid (!))
			(each (lambda (cand) (defq c (!) own (+ (* round 100) (* c 10) kid))
					(push jobs (nerve-job (+ (* c 100) kid) :learn cand (+ seed own) +nerve_drills (cat "drill" (str (% own +nerve_stacks))) (nerve-taken))))
				cands))
		(defq answers (nerve-farm jobs +nerve_drills))
		(setq cands (map (lambda ((description params spreads rate)) (defq c (!))
				(defq kids (filter (const identity) (map! (# (. answers :find (+ (* c 100) (!)))) '() 0 +nerve_kids)) played (nerve-sum (map (const first) kids)))
				(each (# (setq *nerve_hard* (cat *nerve_hard* (last %0)))) kids)
				(setq *nerve_hard* (slice *nerve_hard* (max 0 (- (length *nerve_hard*) +nerve_pool)) -1))
				(defq bads (map (# (nerve-bad (first %0))) kids) ms (/ (- (pii-time) round_t) 1000))
				(nerve-say (list :step c round (nerve-bad played) (reduce (const min) bads (first bads)) (reduce (const max) bads (first bads)) ms (nerve-bad played)))
				(if (= (% round 20) 0) (nerve-tell "T " (/ (- (pii-time) began) +second) " s round " round " net " c " " (nerve-shown played) " earned " (n2i (* (last played) +nerve_hundred)) " acts " (reduce (# (+ %0 (elem-get %1 4))) kids 0) " hard " (length *nerve_hard*)))
				(list description (nerve-mean (map (const second) kids)) (doubles) rate))
			cands))
		(nerve-say (list :nets (map (# (list (!) (first %0) :nil (second %0))) cands)))
		(++ round)
		(when (= (% round +nerve_every) 0)
			(defq measured (nerve-judge cands))
			(nerve-say (list :measure (dec round) (map (# (list (!) (- (nerve-bad bare) (nerve-bad %0)))) measured)))
			(nerve-say (list :bench (dec round) (reduce (# (min %0 (nerve-bad %1))) measured (nerve-bad (first measured))) (nerve-bad bare)))
			(each (lambda (played cand)
					(defq bad (worst played))
					(nerve-tell "T MEASURE round " round " net " (!) " " (nerve-shown played) (if (< bad least) " BEST" ""))
					(when (< bad least)
						(setq least bad)
						(nerve-say (list :best (!) (first cand) (second cand)))
						(tree-save (file-stream file +file_open_write) (list (first cand) (second cand)))))
				measured cands)))
	(. *nerve_farm* :close)
	(setq *nerve_farm* :nil)
	(when *nerve_watch*
		(nerve-say '(:done))
		(watch-close *nerve_watch*))
	(nerve-tell "T rounds " round " best " least " bare " (worst bare)))
