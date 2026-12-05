;a child of train.lisp: the drivers being trained raced against each other
;as they are watched, in time, on named circuits one after another, and
;all of it said to those that watch the run, lib/task/watch.inc, as a voice of
;it: each race's circuit as it begins, every car's place, lap, gaps, laps
;and where it is every quarter second, and the finish.
;
;It is sent a mailbox, and sends back its voice's for the run to give it
;those that watch, (watch-relay); then (:field ((id description kind
;params argb) ...)), the drivers best first, each its colour, raced from the next race on, the
;best at the back of the grid, a car each, the rule's in any seat left; and
;"" to go. It goes too when the run is no longer there to watch.
(import "lib/task/watch.inc")
(import "lib/text/dictionary.inc")
(import "lib/math/random.inc")
(import "./train.inc")
(import "./cast.inc")

(defq
	;the circuits raced, each named by two words of the dictionary picked by
	;a seed, as the app makes a circuit of a name, so any race can be driven
	;in it by its name: the words, the least and most letters of one; how
	;many laps, how long the result stands, and every how many seconds the
	;run is looked for
	+live_words "lib/text/english.txt" +live_least 4 +live_most 8 +live_a (code "a") +live_z (code "z")
	+live_laps 3 +live_rest 10 +live_look 10
	;microseconds in a second; how much longer than its slowest a race may go;
	;the most it is behind the clock, seconds, a frame of the app's
	+live_micro (n2d 1000000) +live_spare (n2d 60) +live_behind (n2d 0.05)
	;how long the drivers are waited for before the first race, microseconds
	+live_first 10000000
	;the drivers of the next race, ((id brain) ...), whether to go on, and
	;the run watched; the words circuits are named of
	*live_field* (list) *live_on* :t *live_run* :nil *live_dict* :nil)

(defun live-hear ()
	; (live-hear)
	;what the run has sent, if anything: the drivers, or to go
	(while (mail-poll (list (task-mbox)))
		(defq msg (mail-read (task-mbox)))
		(cond
			((eql msg "") (setq *live_on* :nil))
			((eql (first (defq thing (watch-heard msg))) :field)
				(setq *live_field* (map (lambda ((id description kind params argb))
						(list id (race-brain (nn-model description kind) params) argb))
					(second thing)))))))

(defun live-name (seed)
	; (live-name seed) -> str
	;a circuit's name of a seed, two words of the dictionary: of plain
	;letters, neither too short nor too long, loaded the once
	(unless *live_dict*
		(setq *live_dict* (Dictionary 1009))
		(lines! (lambda (line)
				(task-slice)
				(each (lambda (word)
						(and (<= +live_least (length word) +live_most) (every (# (<= +live_a (code %0) +live_z)) word)
							(. *live_dict* :insert_word word)))
					(split line " "))
				;on to the next line, (lines!) stops at the first that gives more
				:nil)
			(file-stream +live_words)))
	(defq words (. *live_dict* :words))
	(join (map (# (elem-get words (n2i (floor (* %0 (n2d (length words))))))) (rnd-picks seed 2)) " "))

(defun live-there? ()
	; (live-there?) -> :t | :nil
	;the run still there to be watched
	(some (lambda ((& mbox)) (eql mbox *live_run*)) (watch-runs)))

(defun live-wait (voice secs)
	; (live-wait voice secs)
	;so many seconds, those that come to watch told all, the run heard
	(defq until (+ (pii-time) (* secs 1000000)))
	(while (and *live_on* (< (pii-time) until))
		(watch-poll voice)
		(live-hear)
		(task-sleep 100000)))

(defun live-race (voice name)
	; (live-race voice name)
	;a race on the circuit of a name, +live_laps, in time, said as it goes,
	;./cast.inc
	(defq seed (circuit-seed name) c (trial-circuit seed) race (race-make c) cars (trial-field race seed)
		field *live_field* lap_len (. c :find :length)
		;each seat's brain, name and colour, the drivers' first, the rule's after
		brains (map (lambda (&ignore) (if (< (!) (length field)) (second (elem-get field (!))))) cars)
		names (map (lambda (rule_name) (if (< (!) (length field)) (cat "#" (str (first (elem-get field (!))))) rule_name))
			+livery_names)
		argbs (map (lambda (argb) (if (< (!) (length field)) (third (elem-get field (!))) argb)) +livery_argbs)
		cast (cast-start voice name +live_laps race names argbs)
		clock_most (+ (/ (* (n2d +live_laps) lap_len) +trial_slowest) +live_spare)
		clock +double_0 look_at (n2d +live_look) t0 (pii-time))
	;a driver's car as quick as any
	(each (lambda (car brain) (if brain (elem-set car +car_skill +double_1))) cars brains)
	(while (and *live_on* (< clock clock_most) (not (cast-home? cast)))
		;as far as the clock, but never more than a frame behind it: a node
		;busy, the race goes on a little slow, never in rushes to catch up
		(defq clock_due (/ (n2d (- (pii-time) t0)) +live_micro))
		(when (> (- clock_due clock) +live_behind)
			(setq t0 (- (pii-time) (n2i (* clock +live_micro))) clock_due clock))
		(while (< clock clock_due)
			;each car driven a step, what its driver asked of it kept
			(task-slice)
			(each (lambda (car brain)
					(defq xy (if brain (race-nn brain race car) (race-rule race car)))
					(cast-asked cast (!) xy)
					(bind '(x y) xy)
					(race-drive race car x y +trial_dt))
				cars brains)
			(setq clock (+ clock +trial_dt))
			(cast-laps cast cars clock))
		(cast-frame cast race clock)
		(when (>= clock look_at)
			(setq look_at (+ look_at (n2d +live_look)))
			(unless (live-there?) (setq *live_on* :nil)))
		(live-hear)
		(task-sleep 20000))
	(cast-end cast cars)
	(live-wait voice +live_rest))

(defun main ()
	(defq reply (mail-read (task-mbox)) voice (watch-voice))
	(mail-send reply (elem-get voice 1))
	;the run's mailbox as the plain string (watch-runs) gives, not a net id
	(setq *live_run* (cat "" (mail-read (task-mbox))))
	;the drivers, sent at once, waited for a little before the first race,
	;so it is theirs and not the rule's
	(defq until (+ (pii-time) +live_first))
	(while (and (empty? *live_field*) *live_on* (< (pii-time) until))
		(live-hear)
		(task-sleep 50000))
	;a seed of its own each run, so each run races circuits of its own
	(defq k (random 1000000))
	(while *live_on*
		(live-race voice (live-name k))
		(setq k (inc k))))
