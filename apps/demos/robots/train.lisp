;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the crew of Robots trained: ./school.inc run for so many seconds, the best
; of each kind kept where a robot of a game looks for it, (robot-net). Run by
; hand, on a machine with a GPU, for a night say:
;
;	lisp -r (import {apps/demos/robots/train.lisp}) (robots-train 28800)
;
; It goes on from where the last one left off, kept in +train_state, else from
; the best there are, or new networks if there are none. Every so many turns each kind sits an exam, on
; pieces that are always the same ones, alone and at its likeliest, and what it
; has learnt is kept as its best if it cleared more of them than any before. It
; may be stopped at any time and has lost no more than what it learnt since the
; last exam. It is a run the Telemetry app shows, lib/task/watch.inc: of each
; kind how many of a hundred pieces it did not clear, as it learns, and of a
; hundred in its exams how many it did.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")
(import "./looks.inc")
(import "./school.inc")

(defq +train_name "Robots crew" +train_state "cache/robots/school.tre" +train_before "cache/robots/school_before.tre"
	;how many squads, and courses of each level; how many turns a step that is
	;told of is, how many of those from exam to exam, how long an exam is,
	;seconds, and of which levels, the first of them and the last
	+train_squads 512 +train_names 24 +train_turns 10 +train_exam 24 +train_secs 12 +train_levels ''(3 7)
	;how far a turn's acts are to move, by which each kind's rate is set, how
	;much it is changed by, and the least, the first and the most of it
	+train_moved_least (n2d 0.006) +train_moved_most (n2d 0.02) +train_change (n2d 1.5)
	+train_rate_least (n2d 0.00003) +train_rate (n2d 0.0005) +train_rate_most (n2d 0.0015)
	;a hundred of a hundred, as it is told
	+train_all 100000
	*train_units* '(:units "%" :scale 1000 :step :low :measure :high :things "pieces"
		:step_title "of each hundred pieces those not cleared as it learns, the fewer the better, at the top"
		:measure_title "of each hundred pieces of its exam, alone, those cleared"
		:outs ("far 1" "far 2" "far 3" "far 4" "far 5" "far 6" "high 1" "high 2" "high 3" "high 4" "high 5" "high 6" "stride" "turn" "tempo" "worth")))

(defun train-tell (&rest words)
	; (train-tell word ...)
	;a line for the one who runs it by hand, at once
	(print (apply (const cat) (map (const str) words)))
	(stream-flush (io-stream 'stdout)))

(defun train-argb (kind)
	; (train-argb kind) -> argb
	;the paint of one of the crew, a little lighter, as a line on black
	(reduce (# (+ (* %0 256) (n2i (* (const (n2d 255)) (min +double_1 (+ (* %1 (const (n2d 0.8))) +double_1/5)))))) (doubles-of (first (elem-get +crew_looks kind))) 0xff))

(defun train-counts (minds)
	; (train-counts minds) -> (metres falls stucks treats)
	;what the robots of a kind have done since they started
	(map (lambda (which) (reduce (# (+ %0 (elem-get %1 which))) minds +double_0)) (list +keep_metres +keep_falls +keep_stucks +keep_treats)))

(defun train-score (exams)
	; (train-score (marks ...)) -> num
	;of all the pieces of some exams how many were cleared, +train_all all
	(defq good 0 all 0)
	(each (# (each (lambda ((& cleared fell stuck &ignore)) (setq good (+ good cleared) all (+ all cleared fell stuck))) %0)) exams)
	(/ (* good +train_all) (max 1 all)))

(defun train-kinds (exams)
	; (train-kinds (marks ...)) -> (num ...)
	;of a hundred of each kind of piece how many were cleared, -1 of none met
	(map! (lambda () (defq kind (!) rows (map (# (elem-get %0 kind)) exams)
				good (reduce (# (+ %0 (elem-get %1 +marks_cleared))) rows 0) all (reduce (# (+ %0 (elem-get %1 +marks_cleared) (elem-get %1 +marks_fell) (elem-get %1 +marks_stuck))) rows 0))
			(if (= all 0) -1 (/ (* good 100) all))) '() 0 +kind_size))

(defun train-exam (school)
	; (train-exam school) -> ((marks ...) ...)
	;of each of the crew its marks, a list of them for each level sat
	(defq levels (elem-get school +school_levels)
		sat (map (lambda (level) (school-exam school (if (= level 0) 0 (elem-get levels (dec level))) (elem-get levels level) +train_secs)) +train_levels))
	(map! (lambda () (defq who (!)) (map (# (elem-get %0 who)) sat)) '() 0 (length (elem-get school +school_crew))))

(defun train-keep (school bests)
	; (train-keep school bests)
	;all of it as it is, to go on from, what was there before kept beside it.
	;It is there under its name only once it is whole, however it is stopped
	(defq made (cat +train_state ".new"))
	(tree-save (file-stream made +file_open_write) (list bests (school-nets school)))
	(pii-rename +train_state +train_before)
	(pii-rename made +train_state))

(defun train-had (crew)
	; (train-had crew) -> :nil | (bests nets)
	;what was kept last, or the time before if that is gone, of as many kinds
	(some (lambda (file)
			(defq stream (file-stream file) had (if stream (tree-load stream)))
			(and had (= (length (second had)) (length crew)) had))
		(list +train_state +train_before)))

(defun robots-train (secs &optional crew)
	; (robots-train secs [crew])
	;so many seconds of it, for all of the crew or those kinds
	(setd crew (map! (const !) '() 0 +crew_size))
	(defq had (train-had crew)
		;one whose numbers are of another make is begun again
		long (length (nn-init (robot-model))) nets (map (# (and %0 (= (length (first %0)) long) %0))
			(if had (second had) (map (lambda (kind) (if (defq net (robot-net kind)) (list (second net) :nil))) crew)))
		bests (if (and had (every (const identity) nets)) (first had) (map (const (lambda (&ignore) 0)) crew))
		school (school-make crew +train_squads +train_names nets) watch (watch-alone +train_name)
		began (pii-time) turn 0 step 0 on :t)
	(cond
		((not watch) (train-tell "One is going already !"))
		((not school) (train-tell "This machine has no GPU that can train them !"))
		(:t
		(defq to (last (elem-get school +school_levels)) rates (map (const (lambda (&ignore) +train_rate)) crew) sound (school-nets school)
			description (nn-description (robot-model)) kind_of (nn-kind (robot-model)) was (map (const (lambda (&ignore) (list +double_0 +double_0 +double_0 +double_0))) crew))
		(train-tell "T " (school-many school) " robots, " (cond (had "on from the last") ((some (const identity) nets) "on from the best") ("from new")))
		(watch-say watch (list :start +train_name
			(map (lambda (kind) (list (list (length +robot_wide) +robot_wide (sym (cat ":" (first (elem-get +crew_frames kind))))) description (train-argb kind) 0 (!))) crew) *train_units*))
		(while (and on (< (- (pii-time) began) (* secs 1000000)))
			(defq step_t (pii-time))
			(watch-say watch (list :step_start step +train_turns))
			(times +train_turns
				(defq said (school-turn school turn rates to))
				(setq rates (map (lambda (rate (& far &ignore)) (cond ((> far +train_moved_most) (max +train_rate_least (/ rate +train_change)))
					((< far +train_moved_least) (min +train_rate_most (* rate +train_change))) (rate))) rates said))
				;one that has come apart is put back as it was at its last exam
				(each (lambda ((loss &ignore) kind net rate)
						(when (/= loss loss)
							(train-tell "T " (first (elem-get +crew_frames kind)) " put back, turn " turn)
							(school-again school (!) net)
							(elem-set rates (!) (/ rate (* +train_change +train_change))))) said crew sound (cat rates))
				(++ turn)
				(watch-say watch (list :progress step (inc (!)) +train_turns)))
			(defq now (map (const train-counts) (school-minds school)) ms (/ (- (pii-time) step_t) 1000))
			(each (lambda (a b)
					(bind '(& falls stucks treats) (map (const -) b a))
					(defq bad (n2i (/ (* (+ falls stucks) (n2d +train_all)) (max +double_1 (+ falls stucks treats)))))
					(watch-say watch (list :step (!) step bad bad bad ms bad))) was now)
			(setq was now)
			(++ step)
			(when (= (% step +train_exam) 0)
				(defq exams (train-exam school) scores (map (const train-score) exams) nets (school-nets school))
				(watch-say watch (list :measure (dec step) (map (# (list (!) %0)) scores)))
				(each (lambda (kind score exam net best)
						(defq name (first (elem-get +crew_frames kind)) better (> score best))
						(train-tell "T " (/ (- (pii-time) began) 1000000) " s turn " turn " " name " cleared " (/ score 1000) " of 100 " (train-kinds exam) (if better " BEST" ""))
						(when better
							(elem-set bests (!) score)
							(nn-save (robot-model) (first net) (file-stream (robot-net-file kind) +file_open_write))
							(watch-say watch (list :best (!) description (first net)))))
					crew scores exams nets (cat bests))
				(watch-say watch (list :nets (map (# (list (!) description kind_of (first %0))) nets)))
				(setq sound nets)
				;what they have done is counted afresh after an exam
				(setq was (map (const train-counts) (school-minds school)))
				(train-keep school bests))
			(if (some (# (eql (first %0) :stop)) (watch-asked watch)) (setq on :nil)))
		(train-keep school bests)
		(school-free school)
		(watch-say watch '(:done))
		(watch-close watch)
		(train-tell "T turns " turn " bests " bests))))
