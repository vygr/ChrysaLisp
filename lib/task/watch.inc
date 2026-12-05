;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; telemetry: a run, headless, says what it does as it goes to any that
; watch it, on any machine of the mesh, the Telemetry app say: a training,
; a race, anything that runs and has things to say
;
; A run declares the service *Telemetry, its info its name, (watch-open), so
; every node of the mesh sees it, and says each thing that happens,
; (watch-say), a tree: to each that watches, and kept, so one that comes to
; watch late is told all that was said before, then the rest as it is
; said, of :best and a race's start and end only the last. One that would
; watch sends the run's mailbox its own, (watch-join), reads what comes to
; it, (watch-heard), and sends it again with a byte more to stop,
; (watch-leave). What is said is the run's: a list headed by a keyword,
; the kind of thing it is. One that watches may ask a run a thing,
; (watch-ask), a tree as what is said is, (:stop) say, which the run hears
; when it will, (watch-asked), and does as it does; a run asked to stop
; stops, and every run of a name is asked so by (watch-stop). A run of
; which there is to be one at a time is declared by (watch-alone).
;
; A run of more than one task speaks with more than one voice: another
; task makes a voice, (watch-voice), its mailbox given to the run, which
; sends it each that comes to watch, (watch-relay), and it says what it
; has to say to them, (watch-say), as the run does.
;
; A run of evolution strategies over candidates says, as Drive's trainer,
; apps/demos/drive/train.lisp, does:
;
;	(:start name ((hp description argb learnt c) ...) units)	what it
;		tries, each candidate's colour, a car's, how many steps it has
;		learnt already, a run started again going on, and its id, and what
;		its numbers are: (:units "s" :scale 1000 :step :low :measure :high)
;		times in thousandths of seconds, of steps the lower the better
;	(:step_start step races)	a step's races sent, how many
;	(:progress step done races)	how many of them answered, each second,
;		the last kept, so one that comes to watch mid step has it
;	(:trial c step sign score)	a race of a trial as it lands, not kept
;	(:step c step mean low high secs)	a candidate's step, its trials' scores
;	(:measure step ((c gain) ...))	each candidate's measure, on the rule
;	(:drop c)	a candidate left behind
;	(:join c hp description from argb)	a candidate come in its place,
;		copied of the candidate from, its colour
;	(:best c description params)	the best so far, its network
;	(:nets ((c description kind params) ...))	every candidate's network,
;		best first, each round
;	(:done)
;
; and a race, as it is run, train_live.lisp's:
;
;	(:race_start name laps length plan cars [look])	a race begun, its
;		circuit's name, its laps, 0 none, a race that goes on, a lap's
;		length in metres, its plan, (:plan width height layers),
;		lib/race/plan.inc, each car (name colour) in the order of the
;		:race cars, and the car to look at first, the player's of a game
;	(:race t ((place lap at x y angle kmh gap last best touches across
;		lane pace braking gone s) ...)) every quarter second of it, t ms:
;		each car's place, the lap it is on, how far round it, 1000ths,
;		where it is in the picture, decimetres, its way, 1000ths of a
;		turn, its speed, its gap to the leader, its last and best lap, ms,
;		0 none, its touches, how far across the road, decimetres, plus to
;		the left, what its driver asks, its lane and its pace, -1000 to
;		1000, 1 braking, metres gone, and how far round the circuit from
;		its start, decimetres, to place it on the road; not kept
;	(:race_end ((place name time best touches) ...))	the finish
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/tree.inc")
(import "lib/task/jobs.inc")

;the name every run is declared as; the kinds of which only the last is
;kept for one that comes to watch late, and those not kept at all, said
;as they pass, many a second
(defq +watch_service "*Telemetry" +watch_last ''(:best :nets :race_start :race_end :progress :race)
	+watch_passing ''(:trial)
	;how long a run of one at a time waits for the mesh to hear of it, and
	;of any other started with it, (watch-alone)
	+watch_settle 2000000)

(defun watch-open (name)
	; (watch-open name) -> watch
	;a run to be watched, declared, named: (entry mbox watchers said relays
	;asked)
	(defq mbox (mail-mbox))
	(list (mail-declare mbox +watch_service name) mbox (list) (list) (list) (list)))

(defun watch-alone (name)
	; (watch-alone name) -> :nil | watch
	;a run of which there is one at a time declared, (watch-open), unless one
	;of its name is going already; of two started at once the one whose
	;mailbox comes first goes on, the other let go of, :nil
	(unless (some (lambda ((n &ignore)) (eql n name)) (watch-runs))
		(defq watch (watch-open name))
		(task-sleep +watch_settle)
		(defq me (cat "" (elem-get watch 1)))
		(if (every (lambda ((n mbox)) (or (not (eql n name)) (>= (cmp mbox me) 0))) (watch-runs))
			watch
			(watch-close watch)
			:nil)))

(defun watch-voice ()
	; (watch-voice) -> watch
	;another voice of a run, not declared: those that come to watch it are
	;sent to its mailbox, (elem-get voice 1), by the run, (watch-relay)
	(list :nil (mail-mbox) (list) (list) (list) (list)))

(defun watch-relay (watch mbox)
	; (watch-relay watch mbox) -> watch
	;a voice's mailbox, sent each that watches and each that comes to
	(each (# (mail-send mbox %0)) (elem-get watch 2))
	(push (elem-get watch 4) mbox)
	watch)

(defun watch-text (thing)
	; (watch-text thing) -> str
	;a thing said as a tree's text
	(defq out (string-stream (cat "")))
	(tree-save out thing)
	(str out))

(defun watch-poll (watch)
	; (watch-poll watch) -> watch
	;each that has come to watch since told all that was said before, now,
	;so one that joins a run that is quiet a while is not left waiting
	(bind '(& mbox watchers said relays &ignore) watch)
	(while (mail-poll (list mbox))
		(defq msg (mail-read mbox))
		(cond
			;a thing asked of the run, longer than a mailbox and a byte
			((> (length msg) (inc +net_id_size))
				(push (elem-get watch 5) (watch-heard msg)))
			;one come or gone told to each voice too, (watch-relay)
			((progn (each (# (mail-send %0 msg)) relays) :nil))
			;one that watches no longer, its mailbox and a byte more
			((> (length msg) +net_id_size)
				(defq gone (slice msg 0 +net_id_size))
				(elem-set watch 2 (setq watchers (filter (# (not (eql %0 gone))) watchers))))
			(:t (each (lambda ((& text)) (mail-send msg text)) said)
				(push watchers msg))))
	watch)

(defun watch-say (watch thing)
	; (watch-say watch thing) -> watch
	;a thing said to each that watches and kept, one of +watch_last in
	;place of the last of its kind, one of +watch_passing not; first each
	;that has come to watch since is told all that was said before
	(watch-poll watch)
	(bind '(& mbox watchers said &ignore) watch)
	(defq text (watch-text thing) kind (first thing))
	(if (find kind +watch_last) (elem-set watch 3 (setq said (filter (lambda ((k &ignore)) (not (eql k kind))) said))))
	(unless (find kind +watch_passing) (push said (list kind text)))
	(each (# (mail-send %0 text)) watchers)
	watch)

(defun watch-close (watch)
	; (watch-close watch)
	;the run no longer declared
	(elem-set watch 0 :nil))

(defun watch-runs ()
	; (watch-runs) -> ((name mbox) ...)
	;each run there is to watch, its name and its mailbox
	(map (lambda (entry)
			;name,mailbox,system,info
			(bind '(& id & &rest info) (split entry ","))
			(list (join info ",") (hex-decode id)))
		(mail-enquire (cat +watch_service ","))))

(defun watch-start (task name)
	; (watch-start task name) -> :t | :nil
	;the run of a task started, its main the run, on a node of this machine,
	;where its files are, that shows no desktop, unless there is a run of
	;its name already; :t if it was started
	(unless (some (lambda ((n &ignore)) (eql n name)) (watch-runs))
		(defq nodes (off-desktops (lisp-nodes :t)))
		(open-remote task (elem-get nodes (random (length nodes))) +kn_call_pin)
		:t))

(defun watch-join (run mbox)
	; (watch-join run mbox)
	;a run's mailbox told to say all it says to mbox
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
	(defq asked (elem-get watch 5))
	(elem-set watch 5 (list))
	asked)

(defun watch-heard (msg)
	; (watch-heard msg) -> thing
	;what a run said, as it said it
	(tree-load (string-stream msg)))
