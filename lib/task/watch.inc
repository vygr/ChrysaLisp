;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; telemetry: a run, headless, says what it does as it goes to any that
; watch it, on any machine of the mesh, the Telemetry app say: a training,
; a race, anything that runs and has things to say
;
; A run declares the service *Telemetry, its info its name, (watch-open), so
; every node of the mesh sees it, and says each thing that happens,
; (watch-say), a tree: to each that watches, and kept, so one that comes to
; watch late is told all that was said before, then the rest as it is
; said, of :best and a race's start and end only the last, all of it in
; one message, a bundle. Mail does not keep one message's place behind
; another's, so each thing said is numbered, and the bundle says the
; number of the next: one that watches reads what comes to it in the
; order it was said, (watch-read), a thing come early held till those
; before it have, one the bundle had let go of. One that would watch sends
; the run's mailbox its own, (watch-join), reads what comes to it,
; (watch-read), and sends it again with a byte more to stop,
; (watch-leave). It sends its mailbox again every +watch_renew while it
; watches, a lease: one the run has not heard from in +watch_lease is let
; go of, so one that died or was cut off is said no more to, and its
; leaving only shortens that, as everything ends of inactivity. What is said is the run's: a list headed by a keyword,
; the kind of thing it is. One that watches may ask a run a thing,
; (watch-ask), a tree as what is said is, (:stop) say, which the run hears
; when it will, (watch-asked), and does as it does; a run asked to stop
; stops, and every run of a name is asked so by (watch-stop). A run of
; which there is to be one at a time is declared by (watch-alone).
;
; A run training candidates says, as Drive's trainer,
; apps/demos/drive/train.lisp, does:
;
;	(:start name ((hp description argb learnt c) ...) units)	what it
;		tries, each candidate's colour, a car's, how many steps it has
;		learnt already, a run started again going on, and its id, and what
;		its numbers are: (:units "s" :scale 1000 :step :low :measure :high)
;		times in thousandths of seconds, of steps the lower the better;
;		and :each :t of one whose candidates' measures are each to be drawn
;	(:step_start step races)	a step's races sent, how many
;	(:progress step done races)	how many of them answered, each second,
;		the last kept, so one that comes to watch mid step has it
;	(:trial c step sign score place)	a candidate's races as they land, not kept
;	(:step c step mean low high ms place)	a candidate's step, its trials'
;		scores, how long it took and its mean place, 1000ths
;	(:measure step ((c gain) ...))	each candidate's measure, on the rule
;	(:drop c)	a candidate left behind
;	(:join c hp description from argb)	a candidate come in its place,
;		copied of the candidate from, its colour
;	(:best c description params)	the best so far, its network
;	(:nets ((c description kind params) ...))	every candidate's network,
;		best first, each round
;	(:done)
;
; and a race, as Drive says what its game shows, apps/demos/drive/cast.inc:
;
;	(:race_start name laps length plan cars [look code terms])	a race begun, its
;		circuit's name, its laps, 0 none, a race that goes on, a lap's
;		length in metres, its plan, (:plan width height layers),
;		lib/nav/race_plan.inc, each car (name colour) in the order of the
;		:race cars, the car to look at first, the player's of a game, the
;		race's code, and what it calls things if they are not a car's, its
;		terms, lib/nav/race_records.inc
;	(:race t ((place lap at x y angle kmh gap last best touches across
;		lane pace braking gone s) ...) [day]) every quarter second of it, t ms:
;		each car's place, the lap it is on, how far round it, 1000ths,
;		where it is in the picture, decimetres, its way, 1000ths of a
;		turn, its speed, its gap to the leader, its last and best lap, ms,
;		0 none, its touches, how far across the road, decimetres, plus to
;		the left, what its driver asks, its lane and its pace, -1000 to
;		1000, 1 braking, metres gone, and how far round the circuit from
;		its start, decimetres, to place it on the road, and the race's
;		time of day, minutes past midnight, if it has one; the last kept
;	(:lap car lap ms gap)	a car's lap, by its place in the :race cars,
;		timed line to line, and its gap to the leader as it crossed, ms,
;		kept till the next race, the last 256
;	(:sector car sector ms)	a car's third of a lap, 0 to 2, timed, kept
;		till the next race, the last 768
;	(:race_end ((place name time best touches) ...))	the finish
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././collections/tree.inc")
(import "./jobs.inc")

;a run there is to watch, (watch-runs); a run as it says things,
;(watch-open); and what one that watches reads it by, (watch-reader)
(enums +watch_run 0
	(enum name mbox))
(enums +watch_state 0
	(enum entry mbox watchers said asked next))
(enums +watch_reader 0
	(enum next held))
;of a history of a training, (watch-trim), how many of its last steps, and of its
;tests, measures and publishings, are kept, and of its joins and drops
(defq +watch_steps 16 +watch_moves 64
	;the kinds of thing it is of
	+watch_history ''(:step :measure :join :drop :bench :published))
;what a training says, as above, those of more than one or two: its start,
;each candidate of it, a race of a step as it lands, a candidate's step
;and one come in another's place; and any that is of a step alone
(enums +said_start 0
	(enum what name tried units))
(enums +tried 0
	(enum hp description argb learnt id))
(enums +said_trial 0
	(enum what id step sign score place))
(enums +said_step 0
	(enum what id step mean low high ms place))
(enums +said_join 0
	(enum what id hp description from argb))
(enums +said_round 0
	(enum what step))

;the name every run is declared as; the kinds of which only the last is
;kept for one that comes to watch late; and those kept only till another
;kind is said, (kind until), a step's races as they land kept till the
;next step starts, so one that comes in the middle of a step has it all
(defq +watch_service "*Telemetry" +watch_last ''(:best :nets :race_start :race_end :progress :race)
	+watch_until ''((:trial :step_start) (:lap :race_start) (:sector :race_start))
	;and of those the most kept, the oldest let go of, a race that goes on
	;for ever keeping its last laps and sectors, not all of them
	+watch_most ''((:lap 256) (:sector 768))
	;how long a run of one at a time waits for the mesh to hear of it, and
	;of any other started with it, (watch-alone); how often one that
	;watches sends its mailbox again, and how long a run says to one it has
	;not heard from, microseconds
	+watch_settle 2000000 +watch_renew 5000000 +watch_lease 15000000
	;how long a gap in what a run said is waited on, a thing lost to a node
	;gone or the mesh split, and a bundle waited for, before it is given up
	+watch_gap 3000000)

(defun watch-open (name)
	; (watch-open name) -> watch
	;a run to be watched, declared, named: (entry mbox watchers said asked
	;next), each that watches (mbox heard), its mailbox and when it was last
	;heard, next the number the next thing said is given
	(defq mbox (mail-mbox))
	(list (mail-declare mbox +watch_service name) mbox (list) (list) (list) 0))

(defun watch-text (thing)
	; (watch-text thing) -> str
	;a thing said as a tree's text
	(defq out (string-stream (cat "")))
	(tree-save out thing)
	(str out))

(defun watch-heard (msg)
	; (watch-heard msg) -> thing
	;what a run said, as it said it
	(tree-load (string-stream msg)))

(defun watch-bundle (texts next)
	; (watch-bundle texts next) -> str
	;things said, as text, in one message: "B", the number of the thing said
	;next, ":", and each its length and text, in order, (watch-read)
	(defq out (string-stream (cat "")))
	(each (lambda (text) (write-int out (length text)) (write-blk out text)) texts)
	(cat "B" (str next) ":" (str out)))

(defun watch-reader ()
	; (watch-reader) -> reader
	;what one that watches keeps to read a run in order, (watch-read): (next
	;held), the number of the thing it reads next, :nil till the bundle has
	;come, and those come early by their numbers, each (text when)
	(list :nil (Fmap 31)))

(defun watch-stalled? (reader)
	; (watch-stalled? reader) -> :t | :nil
	;no bundle come though things have, the oldest +watch_gap ago: the bundle
	;lost, to a node gone or the mesh split, and the run, which takes this
	;one to watch already, never to send another. One that watches lets it
	;go, its mailbox too, and joins again with fresh ones, (watch-join), so
	;the run sends all again
	(bind '(next held) reader)
	(and (not next) (defq now (pii-time))
		(. held :some (lambda (k (& when)) (> (- now when) +watch_gap)))))

(defun watch-read (reader msg)
	; (watch-read reader msg) -> (bundle things)
	;what a message a run sent says, in the order it was said: the bundle,
	;bundle :t, all said before it and then any held that come after it; a
	;thing, numbered "S", ":", its text, with any held that follow it, if it
	;is the next; held if it is early or no bundle has come; let go of if
	;the bundle had it
	;one it cannot read, of no number, or a run of another make of this,
	;passed over, never taken for a length to read
	(bind '(next held) reader)
	(defq at (find ":" msg) things (list)
		bundle (and at (> at 1) (starts-with "B" msg))
		n (and at (> at 1) (not (some! (# (not (find %0 "0123456789"))) (list msg) :nil 1 at))
			(str-to-num (slice msg 1 at))))
	(cond
		((not n) (setq bundle :nil))
		(bundle
			(defq body (slice msg (inc at) -1) in (string-stream body) left (length body))
			(while (and (defq len (read-int in)) (<= 0 len (setq left (- left +int_size))))
				(setq left (- left len))
				(push things (watch-heard (read-blk in len))))
			(setq next n))
		((and next (= n next))
			(push things (watch-heard (slice msg (inc at) -1)))
			(setq next (inc n)))
		((or (not next) (> n next)) (. held :insert n (list (slice msg (inc at) -1) (pii-time)))))
	;those held that follow on now, and those the bundle had let go of; a
	;gap waited on +watch_gap, the thing in it lost, a node gone or the mesh
	;split, given up, so no run is held up for ever, and those after it read
	(when next
		(defq now (pii-time) on :t)
		(while on
			(while (defq kept (. held :find next))
				(. held :erase next)
				(push things (watch-heard (first kept)))
				(setq next (inc next)))
			(each (lambda ((k &ignore)) (if (< k next) (. held :erase k))) (. held :tolist))
			(setq on (and (. held :some (lambda (k (& when)) (> (- now when) +watch_gap)))
				(defq keys (map (const first) (. held :tolist)))
				(setq next (reduce (const min) keys (first keys)))
				(. held :find next)))))
	(elem-set reader +watch_reader_next next)
	(list bundle things))

(defun watch-poll (watch)
	; (watch-poll watch) -> watch
	;each that has come to watch since told all that was said before, now,
	;so one that joins a run that is quiet a while is not left waiting; one
	;that watches already its lease renewed; and those not heard from in
	;+watch_lease let go of
	(enum-bind +watch_state watch mbox watchers said)
	(defq now (pii-time))
	(while (mail-poll (list mbox))
		(defq msg (mail-read mbox))
		(cond
			;a thing asked of the run, longer than a mailbox and a byte
			((> (length msg) (inc +net_id_size))
				(push (elem-get watch +watch_state_asked) (watch-heard msg)))
			;one that watches no longer, its mailbox and a byte more, as a plain
			;str, a mailbox heard being a :netid, which eql holds apart
			((> (length msg) +net_id_size)
				(defq gone (slice msg 0 +net_id_size))
				(setq watchers (filter (lambda ((m &ignore)) (nql (cat "" m) gone)) watchers)))
			;one that watches already, its lease renewed
			((defq known (some (lambda (w) (if (eql (first w) msg) w)) watchers))
				(elem-set known 1 now))
			;one come to watch: all said before, in one bundle
			(:t (mail-send msg (watch-bundle (map (const second) said) (elem-get watch +watch_state_next)))
				(push watchers (list msg now)))))
	(elem-set watch +watch_state_watchers (filter (lambda ((& heard)) (< (- now heard) +watch_lease)) watchers))
	watch)

(defun watch-say (watch thing)
	; (watch-say watch thing) -> watch
	;a thing said to each that watches and kept, one of +watch_last in
	;place of the last of its kind; one that ends the kinds of +watch_until
	;kept till it, those let go of; first each that has come to watch
	;since is told all that was said before
	(watch-poll watch)
	(defq said (elem-get watch +watch_state_said))
	(defq text (watch-text thing) kind (first thing)
		gone (reduce (lambda (out (k until)) (if (eql until kind) (push out k) out)) +watch_until
			(if (find kind +watch_last) (list kind) (list))))
	(if (nempty? gone) (elem-set watch +watch_state_said (setq said (filter (lambda ((k &ignore)) (not (find k gone))) said))))
	(push said (list kind text))
	;past the most of its kind kept, its oldest let go of
	(when (defq most (some (lambda ((k n)) (if (eql k kind) n)) +watch_most))
		(defq over (- (reduce (lambda (n (k &ignore)) (if (eql k kind) (inc n) n)) said 0) most))
		(if (> over 0) (elem-set watch +watch_state_said (setq said (filter (lambda ((k &ignore))
				(or (nql k kind) (< (setq over (dec over)) 0)))
			said)))))
	;numbered, so one that watches reads it in its place, (watch-read)
	(defq next (elem-get watch +watch_state_next) sent (cat "S" (str next) ":" text))
	(elem-set watch +watch_state_next (inc next))
	(each (lambda ((m &ignore)) (mail-send m sent)) (elem-get watch +watch_state_watchers))
	watch)

(defun watch-step-of (thing)
	; (watch-step-of thing) -> :nil | step
	;the step a thing of a training's history is of, if it is of one
	(case (first thing)
		(:step (elem-get thing +said_step_step))
		((:measure :bench :published) (elem-get thing +said_round_step))))

(defun watch-trim (history)
	; (watch-trim history) -> history
	;of a training's history, or of more it said with that, only its last steps,
	;+watch_steps of them, as many of its last measures, tests and publishings,
	;that are a round or more apart, and its last joins and drops
	(defq newest (reduce (lambda (m h) (if (eql (first h) :step) (max m (watch-step-of h)) m)) history -1)
		seen (map (const (lambda (&ignore) 0)) +watch_history)
		kept? (lambda (kind most) (defq i (find kind +watch_history)) (<= (elem-get (elem-set seen i (inc (elem-get seen i))) i) most)))
	(reverse (rfilter (lambda (h)
			(case (first h)
				((:measure :bench :published) (kept? (first h) +watch_steps))
				((:join :drop) (kept? :join +watch_moves))
				(:step (> (watch-step-of h) (- newest +watch_steps)))
				(:t :t)))
		history)))

(defun watch-forget (watch kinds)
	; (watch-forget watch kinds) -> watch
	;the things kept of those kinds let go of, so one that comes to watch
	;from now is not told them, a run's history cleared
	(elem-set watch +watch_state_said (filter (lambda ((k &ignore)) (not (find k kinds))) (elem-get watch +watch_state_said)))
	watch)

(defun watch-close (watch)
	; (watch-close watch)
	;the run no longer declared
	(elem-set watch +watch_state_entry :nil))

(defun watch-runs ()
	; (watch-runs) -> ((name mbox) ...)
	;each run there is to watch, its name and its mailbox
	(map (lambda (entry)
			;name,mailbox,system,info
			(bind '(& id & &rest info) (split entry ","))
			(list (join info ",") (hex-decode id)))
		(mail-enquire (cat +watch_service ","))))

(defun watch-mine (what)
	; (watch-mine what) -> watch
	;a run of the user's to be watched, (watch-open), named by what it is and
	;who they are, no comma in it, a service's info its last field: a second
	;of theirs numbered, so that each has a name, and a tab, of its own
	(defq taken (map (const first) (watch-runs)) who (ifn (get :user *env*) "You") name (cat what " (" who ")") n 1)
	(while (find name taken)
		(setq n (inc n) name (cat what " (" who " " (str n) ")")))
	(watch-open name))

(defun watch-alone (name)
	; (watch-alone name) -> :nil | watch
	;a run of which there is one at a time declared, (watch-open), unless one
	;of its name is going already; of two started at once the one whose
	;mailbox comes first goes on, the other let go of, :nil
	(unless (some (lambda ((n &ignore)) (eql n name)) (watch-runs))
		(defq watch (watch-open name))
		(task-sleep +watch_settle)
		(defq me (cat "" (elem-get watch +watch_state_mbox)))
		(if (every (lambda ((n mbox)) (or (nql n name) (>= (cmp mbox me) 0))) (watch-runs))
			watch
			(watch-close watch)
			:nil)))

(defun watch-start (task name)
	; (watch-start task name) -> :t | :nil
	;the run of a task started, its main the run, on a node of this machine,
	;where its files are, that shows no desktop, unless there is a run of
	;its name already; :t if it was started. Not waited on: the kernel's
	;word that it started goes to a mailbox of its own no one reads, so a
	;node gone meanwhile holds nothing up, (watch-runs) seeing the run
	(unless (some (lambda ((n &ignore)) (eql n name)) (watch-runs))
		(defq nodes (off-desktops (lisp-nodes :t)))
		(open-task task (elem-get nodes (random (length nodes))) +kn_call_pin 0 (mail-mbox))
		:t))

(defun watch-join (run mbox)
	; (watch-join run mbox)
	;a run's mailbox told to say all it says to mbox; sent again every
	;+watch_renew while it watches, the lease renewed, or the run lets it go
	(mail-send run mbox))

(defun watch-leave (run mbox)
	; (watch-leave run mbox)
	;a run told to say no more to mbox
	(mail-send run (cat (cat "" mbox) "-")))

(defun watch-ask (run thing)
	; (watch-ask run thing)
	;a run asked a thing, a tree as what is said is, (:stop) say
	(defq text (watch-text thing))
	;longer than a mailbox and a byte, so it is not taken for one
	(while (<= (length text) (inc +net_id_size)) (setq text (cat text " ")))
	(mail-send run text))

(defun watch-stop (name)
	; (watch-stop name)
	;every run of a name asked to stop, whoever started it and wherever
	(each (lambda ((n mbox)) (if (eql n name) (watch-ask mbox '(:stop)))) (watch-runs)))

(defun watch-asked (watch)
	; (watch-asked watch) -> (thing ...)
	;what the run has been asked since, and no more
	(watch-poll watch)
	(defq asked (elem-get watch +watch_state_asked))
	(elem-set watch +watch_state_asked (list))
	asked)

