;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the threat controller's network taught whom to shoot at, ./threat_school.inc. Run by
; hand, for so many seconds, the best kept in +minds_best:
;
;	lisp -r (import {apps/demos/robots/minds_train.lisp}) (minds-train 3600)
;
; Each of the children, ./minds_child.lisp, plays a bout on a ground of its own and
; learns from it, and what that changed is put to the network there is by then, a part of it,
; and the child has another: none waits for another. A bout is against itself, or one it
; was before, or those with no network. It learns to do as the rule does the first few.
; Every so many it is measured, at its best, against those with no network, on grounds that none learn on, each
; ground twice, once as either side.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/collections/tree.inc")
(import "./threat_school.inc")

;what the farm answers to
(enums +minds_select 0
	(enum task reply timer))

;the file the best is kept in, and the one it is at; how many of the first bouts copy
;the rule; and the seconds of a bout
(defq +minds_best "cache/robots/threat.tre" +minds_now "cache/robots/threat_now.tre" +minds_copies 36 +minds_secs 120
	;how many children, how often
	;it is measured, in how many bouts and how long, how often one is kept to be played against, and how many of those
	+minds_kids 12 +minds_measured 192 +minds_bouts 48 +minds_bout_secs 100 +minds_keeps 24 +minds_past 12
	+minds_rate (n2d 0.0008) +minds_copy_rate (n2d 0.002) +minds_passes 4 +minds_copy_passes 6 +minds_patience (* 180 +second)
	;what part of what one bout changed is put to it, as many as a dozen are at once
	+minds_part (n2d 0.15)
	*minds_farm* :nil *minds_mboxes* :nil
	;the jobs that are out, by their number, (what base), and the number of the next
	*minds_out* (pmap) *minds_next* 0)

(defun minds-tell (&rest words)
	; (minds-tell word ...)
	(print (apply (const cat) (map (const str) words)))
	(stream-flush (io-stream 'stdout)))

(defun minds-start ()
	; (minds-start)
	;the children, once there is a node for each and one for this, or half a minute has gone
	(defq waits 60)
	(while (and (<= (length (lisp-nodes :t)) +minds_kids) (> (-- waits) 0)) (task-sleep (/ +second 2)))
	(minds-tell "T nodes " (length (lisp-nodes :t)))
	(setq *minds_mboxes* (task-mboxes +minds_select_size)
		*minds_farm* (Jobs "apps/demos/robots/minds_child.lisp" (elem-get *minds_mboxes* +minds_select_task) (elem-get *minds_mboxes* +minds_select_reply) (list +minds_kids +minds_kids) :gui))
	(mail-timeout (elem-get *minds_mboxes* +minds_select_timer) +second 0))

(defun minds-give (job)
	; (minds-give (what params ...))
	(defq out (string-stream (cat "")))
	(tree-save out (cat (list *minds_next*) job))
	(pinsert *minds_out* *minds_next* job)
	(++ *minds_next*)
	(. *minds_farm* :add (list (cat (str-alloc +job_size) (str out)))))

(defun minds-had ()
	; (minds-had) -> (job answer)
	;the next that is done
	(defq had :nil)
	(while (not had)
		(defq idx (mail-select *minds_mboxes*) msg (mail-read (elem-get *minds_mboxes* idx)))
		(case idx
			(+minds_select_task (. *minds_farm* :launched msg))
			(+minds_select_reply
				(when (> (length msg) +job_reply_size)
					(bind '(key &rest answer) (tree-load (string-stream (slice msg +job_reply_size -1))))
					;one that was given out twice is had once
					(when (defq job (pfind *minds_out* key))
						(perase *minds_out* key)
						(setq had (list job answer))))
				(. *minds_farm* :answered msg))
			(:t (mail-timeout (elem-get *minds_mboxes* +minds_select_timer) +second 0)
				(. *minds_farm* :refresh +minds_patience))))
	had)

(defun minds-sum (marks)
	; (minds-sum (marks ...)) -> marks
	(reduce (# (map (# (map (const +) %0 %1)) %0 %1)) marks (map (const (lambda (&ignore) (list 0 0))) '(0 1 2))))

(defun minds-measures (params again)
	; (minds-measures params again) -> (job ...)
	;each ground twice, once as either side; again on others
	(map! (lambda ()
		(defq which (+ (/ (!) 2) (if again +minds_bouts 0)))
		(list :measure params (cat "measure " (str which)) (+ 1 (% which 4)) 6 +minds_bout_secs (% (!) 2) :nearest +double_0 0)) '() 0 +minds_bouts))

(defun minds-lesson (params past copying)
	; (minds-lesson params past copying) -> job
	(defq how (random 4))
	(list (if copying :copy :learn) params (cat "learn " (str (random 1000000))) (random 6) (+ 2 (random 7)) +minds_secs (random 2)
		(cond ((or copying (< how 2)) :self) ((or (= how 2) (empty? past)) :nearest) ((elem-get past (random (length past)))))
		(if copying +minds_copy_rate +minds_rate) (if copying +minds_copy_passes +minds_passes)))

(defun minds-worth (marks)
	; (minds-worth marks) -> num
	;how much better than the other it did, a core brought home as good as three done for
	(bind '((goals theirs) & (downs lost)) marks)
	(+ (* 3 (- goals theirs)) (- downs lost)))

(defun minds-train (secs &optional from)
	; (minds-train secs [from])
	;from a new one, or on from one of a file
	(minds-start)
	(defq began (pii-time) given 0 done 0 best :nil past (list) params (if from (tree-load (file-stream from)) (chooser-params *threat_models*)) copies (if from 0 +minds_copies)
		;what is measured: which it is, how many of its bouts are done, and their marks
		judged :nil marks (list) before :nil lessons (list) losses +double_0 choices 0 next-one (lambda () (minds-give (minds-lesson params past (< given copies))) (++ given)))
	;one gone on from is measured first, to be bettered
	(if from (each (const minds-give) (minds-measures (setq judged (cat params)) :nil)))
	(times +minds_kids (next-one))
	(while (< (- (pii-time) began) (* secs +second))
		(bind '(job answer) (minds-had))
		(bind '(what base &ignore) job)
		(bind '(played learnt loss many) answer)
		(cond
			((eql what :measure)
				(push marks played)
				(when (= (length marks) +minds_bouts)
					(defq all (minds-sum marks) worth (minds-worth all) better (or (not best) (> worth best)))
					(minds-tell "T " (/ (- (pii-time) began) +second) " s MEASURE bout " done " against none " all " worth " worth)
					(setq marks (list))
					(tree-save (file-stream +minds_now +file_open_write) params)
					(cond
						;one that seems the best is measured again, as the luckiest seems so
						((and better (not before))
							(setq before worth)
							(each (const minds-give) (minds-measures judged :t)))
						(:t (when (and before (or (not best) (> (defq worth (/ (+ worth before) 2)) best)))
								(setq best (/ (+ worth before) 2))
								(minds-tell "T " (/ (- (pii-time) began) +second) " s BEST yet, worth " best)
								(tree-save (file-stream +minds_best +file_open_write) judged))
							(setq judged :nil before :nil)))))
			(:t (setq params (nums-add params (nums-scale (nums-sub learnt base) +minds_part)) losses (+ losses loss) choices (+ choices many))
				(++ done)
				(push lessons played)
				(when (= (% done +minds_keeps) 0)
					(when (> done copies)
						(push past params)
						(if (> (length past) +minds_past) (setq past (slice past 1 -1))))
					(minds-tell "T " (/ (- (pii-time) began) +second) " s bouts " done " loss " (n2i (* (const (n2d 1000)) (/ losses (n2d +minds_keeps)))) " choices " choices " marks " (minds-sum lessons))
					(setq lessons (list) losses +double_0 choices 0))
				;those that measure go before any more lessons
				(and (not judged) (or (= done (max copies +minds_kids)) (= (% done +minds_measured) 0))
					(each (const minds-give) (minds-measures (setq judged (cat params)) :nil)))))
		;as many out as there are children
		(while (< (length (partition *minds_out* 2)) +minds_kids) (next-one)))
	(. *minds_farm* :close)
	(minds-tell "T done, bouts " done " best " best))
