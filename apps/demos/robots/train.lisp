;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the crew of Robots trained: ./school.inc run till it is told to stop, or for so
; many seconds, the best of each kind offered to the user, (train-offer), who puts
; what they like of them in the game. The Telemetry app starts it, ./train_task.lisp,
; stops it and shows it; or by hand, on a machine with a GPU, for a night say:
;
;	lisp -r (import {apps/demos/robots/train.lisp}) (robots-train 28800)
;
; It goes on from where the last one left off, kept in +train_state, else from
; those of the game, or new networks if there are none; one that is another robot
; than it was then begins anew. Every so many turns each kind sits an exam, on
; pieces that are always the same ones, alone and then among its mates, half of
; them coming the other way, at its likeliest, and what it
; has learnt is kept as its best if it cleared more of them than any before. It
; may be stopped at any time and has lost no more than what it learnt since the
; last exam, and asked to stop, by the Telemetry app, it keeps that too. It is
; a run the Telemetry app shows, lib/task/watch.inc: of each kind how many of a
; hundred pieces it did not clear, as it learns, and of a hundred in its exams
; how many it did.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")
(import "./looks.inc")
(import "./school.inc")

(defq +train_name "Robots crew" +train_state "cache/robots/school.tre" +train_before "cache/robots/school_before.tre"
	;its history, through every run of it, and the run as it is watched
	*train_history* (list) *train_watch* :nil
	;how many squads, and courses of each level; how many turns a step that is
	;told of is, how many of those from exam to exam, and what an exam is of: each a
	;+sit, for how long, seconds, and the levels it is sat on
	+train_squads 512 +train_names 24 +train_turns 10 +train_exam 24 +train_sits `'((,+sit_alone 10 3 7) (,+sit_among 16 3 5))
	;which exam it is that they sit, by number: a best of another one is worth nothing
	+train_exams 2
	;how far a turn's acts are to move, by which each kind's rate is set, how
	;much it is changed by, and the least, the first and the most of it
	+train_moved_least (n2d 0.006) +train_moved_most (n2d 0.02) +train_change (n2d 1.5)
	+train_rate_least (n2d 0.00003) +train_rate (n2d 0.0005) +train_rate_most (n2d 0.0015)
	;a hundred of a hundred, as it is told
	+train_all 100000
	;how much of what the best are chosen by is how well they do as asked, the rest
	;being the pieces cleared, one part of so many
	+train_obeys 4
	*train_units* '(:units "%" :scale 1000 :step :low :measure :high :each :t :things "turns"
		:step_title "of each hundred pieces those not cleared as it learns, the fewer the better, at the top"
		:measure_title "of each hundred pieces of its exam, alone and among its mates, those cleared"))

(defun train-tell (&rest words)
	; (train-tell word ...)
	;a line for the one who runs it by hand, at once, if one does
	(when (defq out (io-stream 'stdout))
		(print (apply (const cat) (map (const str) words)))
		(stream-flush out)))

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

(defun train-obeyed (minds)
	; (train-obeyed minds) -> (num ...)
	;of each +ask how near the robots of a kind did to it, +train_all just so
	(defq sum (lambda (which) (reduce (# (+ %0 (elem-get %1 which))) minds +double_0)))
	(map! (# (n2i (/ (* (sum (+ +keep_obeyed (!))) (const (n2d +train_all))) (max +double_1 (sum (+ +keep_asked (!))))))) '() 0 +ask_size))

(defun train-packs (minds)
	; (train-packs minds) -> num
	;of the charge packs the robots of a kind came by, hurt, how many they had, all
	;of them +train_all
	(defq sum (lambda (which) (reduce (# (+ %0 (elem-get %1 which))) minds +double_0)) had (sum +keep_charges))
	(n2i (/ (* had (const (n2d +train_all))) (max +double_1 (+ had (sum +keep_missed))))))

(defun train-worth (score obeyed)
	; (train-worth score (num ...)) -> num
	;what the best are chosen by, of pieces cleared, and of doing as asked and of
	;the charge packs it had, (train-obeys)
	(/ (+ (* score (dec +train_obeys)) (/ (reduce (const +) obeyed 0) (max 1 (length obeyed)))) +train_obeys))

(defun train-kinds (exams)
	; (train-kinds (marks ...)) -> (num ...)
	;of a hundred of each kind of piece how many were cleared, -1 of none met
	(map! (lambda () (defq kind (!) rows (map (# (elem-get %0 kind)) exams)
				good (reduce (# (+ %0 (elem-get %1 +marks_cleared))) rows 0) all (reduce (# (+ %0 (elem-get %1 +marks_cleared) (elem-get %1 +marks_fell) (elem-get %1 +marks_stuck))) rows 0))
			(if (= all 0) -1 (/ (* good 100) all))) '() 0 +kind_size))

(defun train-exam (school)
	; (train-exam school) -> ((marks ...) ...)
	;of each of the crew its marks, a list of them for each level sat alone, and then
	;for each sat among its mates
	(defq levels (elem-get school +school_levels)
		sat (apply (const cat) (map (lambda ((sit secs &rest on)) (map (lambda (level) (school-exam school (if (= level 0) 0 (elem-get levels (dec level))) (elem-get levels level) secs sit)) on)) +train_sits)))
	(map! (lambda () (defq who (!)) (map (# (elem-get %0 who)) sat)) '() 0 (length (elem-get school +school_crew))))

(defun train-obeys (school)
	; (train-obeys school) -> ((num ...) ...)
	;of each of the crew how near it did to each +ask, and then its charge packs
	(map (# (push (train-obeyed %0) (train-packs %0))) (school-minds school)))

(defun train-log (thing)
	; (train-log thing)
	;a thing of its history said, and kept
	(watch-say *train_watch* thing)
	(setq *train_history* (watch-trim (push *train_history* thing))))

(defun train-names (crew)
	; (train-names crew) -> (name ...)
	;what each of them is called, kept with what it learns
	(map (# (first (elem-get +crew_frames %0))) crew))

(defun train-keep (school bests step turn)
	; (train-keep school bests step turn)
	;all of it as it is, to go on from, what was there before kept beside it.
	;It is there under its name only once it is whole, however it is stopped
	(defq made (cat +train_state ".new"))
	(tree-save (file-stream made +file_open_write) (list bests (school-nets school) step turn *train_history* (train-names (elem-get school +school_crew)) +train_exams))
	(pii-rename +train_state +train_before)
	(pii-rename made +train_state))

(defun train-known (had names)
	; (train-known had names) -> (bests nets step turn history)
	;what was kept, but nothing of a place in it that is another robot's by now,
	;by the names: that one has all to learn, and no history
	(bind '(bests nets step turn history was) had)
	(defq new (filter (const identity) (map (# (if (nql %0 %1) (!))) was names))
		less (lambda (seq) (map (# (unless (find (!) new) %0)) seq)))
	(list (less bests) (less nets) step turn
		(reduce (lambda (out thing)
				(case (first thing)
					(:step (if (find (second thing) new) out (push out thing)))
					(:measure (push out (list :measure (second thing) (filter (# (not (find (first %0) new))) (third thing)))))
					(:t (push out thing))))
			history (list))))

(defun train-had (crew)
	; (train-had crew) -> :nil | (bests nets step turn history)
	;what was kept last, or the time before if that is gone, of as many kinds, each
	;of a network of the make there is now, widened if it need be, or of none,
	;(train-known)
	(defq model (robot-model) long (nn-params model)
		;one that learnt before there was more to sense goes on from what it had, but
		;what its best was worth is of another exam
		widened (lambda ((bests nets &rest more))
			(cat (list (map (lambda (best net) (and net (= (length (first net)) long) best)) bests nets)
				(map (# (and %0 (defq params (net-widen model (first %0))) (cat (list params) (rest %0)))) nets)) more)))
	(some (lambda (file)
			(defq stream (file-stream file) had (if stream (tree-load stream)))
			(and (list? had) (<= 6 (length had) 7) (= (length (second had)) (length crew))
				(some (const identity) (second (setq had (widened (if (eql (last had) +train_exams) (most had) (cat (list (map (const (lambda (&ignore) :nil)) crew)) (slice had 1 6))))))) (train-known had (train-names crew))))
		(list +train_state +train_before)))

(defun train-offer (kind net worth turn)
	; (train-offer kind net worth turn)
	;the best that one of the crew has learnt put where the Telemetry app finds it,
	;how long it learnt and what it is worth with it, ./brains.inc. The game's own,
	;(robot-net), are the user's to change, never written here
	(defq model (robot-model))
	(brain-write (brain-file kind +brains_new) (list :nn (nn-description model) (nn-kind model) net turn worth +brains_new_from)))

(defun robots-train (&optional secs crew)
	; (robots-train [secs crew])
	;so many seconds of it, or till it is asked to stop, for all of the crew or
	;those kinds
	(setd crew (map! (const !) '() 0 +crew_size))
	;the best of a kind is what its own was worth at first, till that is known :nil
	(defq none (map (const (lambda (&ignore) :nil)) crew))
	(bind '(bests nets step turns history) (ifn (train-had crew) (list none none 0 0 (list))))
	;one that nothing is kept of has the game's, if it has one
	(setq nets (map (lambda (net kind) (or net (if (defq own (robot-net kind)) (list (second own) :nil)))) nets crew))
	(setq *train_history* history *train_watch* (watch-alone +train_name))
	(defq school (if *train_watch* (school-make crew +train_squads +train_names nets)) began (pii-time) turn 0 on :t stopped :nil)
	(cond
		((not *train_watch*) (train-tell "One is going already !"))
		((not school) (train-tell "This machine has no GPU that can train them !") (watch-close *train_watch*))
		(:t
		;those that know something begin slowly, their rates to find: what they know
		;is soon lost by a rate that was right for one that knew nothing
		(defq to (last (elem-get school +school_levels)) rates (map (# (if %0 +train_rate_least +train_rate)) nets) sound (school-nets school) model (robot-model)
			description (nn-description model) kind_of (nn-kind model) was (map (const (lambda (&ignore) (list +double_0 +double_0 +double_0 +double_0))) crew)
			tell-nets (lambda (nets) (watch-say *train_watch* (list :nets (map (# (list (!) description kind_of (first %0))) nets))))
			;what is told again is not counted twice, and one that came later
			;than the rest has learnt no more than what is told of it
			told (reduce (lambda (counts thing)
					(if (eql (first thing) :step) (elem-set counts (second thing) (inc (elem-get counts (second thing))))) counts)
				history (map (const (lambda (&ignore) 0)) crew))
			most (reduce (const max) told 0))
		(train-tell "T " (school-many school) " robots, on from turn " turns)
		(watch-say *train_watch* (list :start +train_name
			(map (lambda (kind of_it) (list (list (length +robot_wide) +robot_wide (sym (cat ":" (first (elem-get +crew_frames kind))))) description (look-argb kind) (if (< of_it most) 0 (- step most)) (!))) crew told) *train_units*))
		(tell-nets sound)
		(each (# (watch-say *train_watch* %0)) history)
		;those begun with sit the exam first, what is learnt to be better than they are
		(defq first_scores (if (some (# (not %0)) bests) (map (const train-score) (train-exam school))))
		(while on
			(defq step_t (pii-time))
			(watch-say *train_watch* (list :step_start step +train_turns))
			(times +train_turns
				(when on
					(defq said (school-turn school turn rates to))
					(setq rates (map (lambda (rate (& far &ignore)) (cond ((> far +train_moved_most) (max +train_rate_least (/ rate +train_change)))
						((< far +train_moved_least) (min +train_rate_most (* rate +train_change))) (rate))) rates said))
					;one that has come apart is put back as it was at its last exam
					(each (lambda ((loss &ignore) kind net rate)
							(when (/= loss loss)
								(train-tell "T " (first (elem-get +crew_frames kind)) " put back, turn " turn)
								(school-again school (!) net)
								(elem-set rates (!) (/ rate (* +train_change +train_change))))) said crew sound (cat rates))
					(++ turn) (++ turns)
					(watch-say *train_watch* (list :progress step (inc (!)) +train_turns))
					(each (lambda (asked) (case (first asked)
							(:stop (setq on :nil stopped :t))
							;its history forgotten, its steps counted from none again
							(:clear (setq *train_history* (list) step 0)
								(watch-forget *train_watch* +watch_history)
								(watch-say *train_watch* '(:cleared)))))
						(watch-asked *train_watch*))))
			(defq now (map (const train-counts) (school-minds school)) ms (/ (- (pii-time) step_t) 1000))
			(each (lambda (a b)
					(bind '(& falls stucks treats) (map (const -) b a))
					(defq bad (n2i (/ (* (+ falls stucks) (n2d +train_all)) (max +double_1 (+ falls stucks treats)))))
					(train-log (list :step (!) step bad bad bad ms bad))) was now)
			(setq was now)
			(++ step)
			(and first_scores (not stopped)
				(setq bests (map (lambda (best score obeys) (ifn best (train-worth score obeys))) bests first_scores (train-obeys school)) first_scores :nil))
			;its time up, it ends with an exam, so all that it did is told of; asked to
			;stop, it does so at once, and what it learnt is kept
			(and secs (>= (- (pii-time) began) (* secs +second)) (setq on :nil))
			(if stopped (train-keep school bests step turns))
			(when (and (not stopped) (or (not on) (= (% step +train_exam) 0)))
				(defq obeyed (train-obeys school) exams (train-exam school) scores (map (const train-score) exams) nets (school-nets school))
				(train-log (list :measure (dec step) (map (# (list (!) %0)) scores)))
				(tell-nets nets)
				(each (lambda (kind score obeys exam net best)
						(defq name (first (elem-get +crew_frames kind)) worth (train-worth score obeys) better (> worth best))
						(train-tell "T " (/ (- (pii-time) began) +second) " s turn " turn " " name " cleared " (/ score 1000) " of 100 " (train-kinds exam) " holds slows backs packs " (map (# (/ %0 1000)) obeys) " alone " (/ (train-score (slice exam 0 2)) 1000) " among " (/ (train-score (slice exam 2 -1)) 1000) (if better " BEST" ""))
						(when better
							(elem-set bests (!) worth)
							(train-offer kind (first net) worth turns)
							(watch-say *train_watch* (list :best (!) description (first net)))))
					crew scores obeyed exams nets (cat bests))
				(setq sound nets)
				;what they have done is counted afresh after an exam
				(setq was (map (const train-counts) (school-minds school)))
				(train-keep school bests step turns)))
		(school-free school)
		(watch-say *train_watch* '(:done))
		(watch-close *train_watch*)
		(train-tell "T turns " turns " bests " bests))))
