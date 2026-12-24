;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a driver trained: networks of many shapes, each learning by racing, the
; better kept, the best kept as a file the app drives with. Run by hand,
; as a bake is:
;
;	lisp -r (import {apps/demos/drive/train.lisp}) (train-run)
;
; The file only defines; (train-run) runs it once all of it is read, so
; the file edited as a run goes on is nothing to that run, an import
; reading a form at a time.
;
; A driver is a shape and its network, (depth widths act): a network of
; depth hidden layers, so many units each, of act, then its outputs, its
; steering wheel, its foot and its value, (race-brain), the car's two
; settings as the user's hand has them. Its weights are learnt by
; reinforcement, lib/nn/rl.inc, PPO: it races the others, ten laps, its
; acts drawn as its chances have them, each told what it earned, the
; metres it went, places gained, its order across the line each lap, the
; kerb and the grey it used and its place at the finish, train.inc, and
; after each race it learns from them. Its seat on the grid and the others
; in its races are picked by a seed, so it learns to race from the front,
; the middle and the back.
;
; The drivers are trained as a population, Jaderberg et al. 2017, as many
; as there are, a race seating +trial_cars of them: a round, each learns
; from a few steps of races, then each is timed alone on circuits none
; learnt on, time trials, measured by how much sooner it is home than the
; circuit's mean, a grid's place counting for nothing, and in races of
; them together, *train_traffic* a circuit, by how much sooner it is home
; than its race's mean, its touches by their blame against it. The best +train_elite go on as they
; are; each place after them a copy of one picked by its measure, its
; network and all it has learnt, its shape at times a step wider,
; narrower, deeper or shallower, as near the network it was as can be,
; lib/nn/shape.inc. Only the shape is bred, never the weights: those are
; learnt. The training keeps its own state as it starts, before they are
; measured, and after each round, apps/demos/drive/training.tre, the
; drivers the farm's races seat, and a run starts from it, so it may be
; stopped and started at any time.
;
; Each step's races of every driver are one farm's work, train_child.lisp,
; a child a node, a job a driver learning. All of it is said as it goes,
; lib/task/watch.inc, to the Telemetry app on any machine of the mesh. The
; measure's races are recorded as they run, lz4 to memory, and of each
; round the best driver's race it won, or its first, kept,
; apps/demos/drive/race.lz4, the race the app's live mode plays, round and
; round.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/nn/shape.inc")
(import "lib/task/watch.inc")
(import "./train.inc")

;what is tried and kept, unless the one who runs it has said, before it:
;the shapes of the drivers to start from, new ones of them in turn; how
;many drivers there are, the population, as many as like, the app racing
;the best +trial_cars; the steps of a round, how many rounds more, :nil on
;and on, how many races they are measured on, how many are given up a
;round, :nil a quarter of them; where the training keeps its own state,
;every driver, its history and the drivers it last published, git leaving
;it out; where the drivers are published, the app's, and the race
;published with them, the app's to play, only ever better ones than the
;last; and on how many fixed circuits they are tested for that
(defq *train_candidates* (ifn (get '*train_candidates*) '(
		(2 32 :relu) (3 32 :relu) (4 32 :relu) (2 64 :relu)
		(2 16 :relu) (3 16 :relu) (2 48 :relu) (3 48 :relu)))
	*train_population* (ifn (get '*train_population*) 15)
	*train_steps* (ifn (get '*train_steps*) 4) *train_rounds* (get '*train_rounds*)
	*train_measures* (ifn (get '*train_measures*) 16) *train_traffic* (ifn (get '*train_traffic*) 2)
	*train_drivers* (ifn (get '*train_drivers*) "apps/demos/drive/drivers.tre")
	;what the training publishes, its best of a round when they beat those
	;it published before: offered to the user, never the roster, drivers.tre,
	;which only they change, Telemetry's Drivers tab
	*train_trained* (ifn (get '*train_trained*) "apps/demos/drive/trained.tre")
	*train_race* (ifn (get '*train_race*) "apps/demos/drive/race.lz4")
	*train_work* (ifn (get '*train_work*) "apps/demos/drive/training.tre")
	*train_bench* (ifn (get '*train_bench*) 4))

(defq
	;the seeds of the races measured on, past those learnt on; the bias of
	;the throttle's score a network starts with, so it drives from the
	;first; what a job may take a lap of a race before it is given out
	;again, five times or more what a lap takes a node; and the laps and
	;how many races a driver learns from in a step, a job
	+train_measure_seed 900001 +train_measure_laps 1 +train_go +double_1 +train_patience 15000000
	;the jobs' times are ms, a second so many; the traffic of a measure
	;raced on its first circuits alone, races of so many laps
	+train_milli (n2d 1000) +train_traffic_circuits 4 +train_traffic_laps 10
	+train_laps 10 +train_races 1
	;each round's breeding: how many of the best go on as they are; the
	;least weight a driver's measured gain gives it to be picked a parent,
	;ms, so the worst has a chance; the chance a copy's shape changes a
	;step; and the limits of a shape, (nn-reshape), hidden layers 2 to 5 of
	;8 to 64 units, 8 a step, a floor and a ceiling none goes past, as many
	;as learn and show well
	+train_elite 4 +train_roulette_least 100 +train_reshape +double_1/2 +train_shapes ''(2 5 8 8 64)
	;parsimony: what a driver's size costs it, ms a race of its measured
	;gain each 1000 weights, so a bigger network earns its size or is bred
	;less, and shapes do not grow for nothing
	+train_parsimony 50
	*train_answers* (Fmap 101) *train_watch* :nil
	;where and when the drivers the farm's races seat were kept, (file step
	;round)
	*train_kept* :nil
	;the history of the training, through every run of it, kept with the
	;drivers: each thing said of its drivers' steps, measures, joins and
	;drops, (train-log), told again to one that watches as a run starts;
	;and the state last kept, (train-keep), kept again as it is cleared
	*train_history* (list) *train_state* :nil *train_cleared* :nil
	+train_logged ''(:step :measure :join :drop :bench :published)
	;the drivers last published, each as drivers.tre has it, and the seed
	;of the first circuit they are tested on, named by it
	*train_published* (list) +train_bench_seed 700001 *train_keeps* 0
	;how many steps of history are kept, and how many of the drivers'
	;joins and drops, which have no step
	+train_history_steps 16 +train_history_moves 64
	;milliseconds in a second
	+train_milli (n2d 1000)
	;the ids of the drivers whose races are out, by their place, and the step
	*train_ids* :nil *train_step* 0
	;the run's name, of which there is one at a time
	+train_name "Drive drivers"
	;asked to stop, by one that watches, (watch-ask); the races of the step
	;out answered, and how many
	*train_stop* :nil *train_done* 0 *train_total* 0 *train_each* 1)

(defun hp-description (hp)
	; (hp-description hp) -> description
	;the network of a driver, a hidden layer each of its widths, then the
	;outputs of a brain, +race_outs, of no activation, its heads' own
	(bind '(depth widths act &ignore) hp)
	(cat (list (list :input +sight_size)) (map (# (list :dense %0 act)) widths)
		`((:dense ,+race_outs :none) (:loss :mse))))

(defun hp-start (model)
	; (hp-start model) -> params
	;a network at random, but its foot on the throttle, its second output
	;biased, so it drives from the first
	(defq params (nn-init model))
	(elem-set params (inc (elem-get (last (nn-layers model)) +nn_layer_biases)) +train_go)
	params)

(defun train-job (key seed laps seats learner &optional record alone)
	; (train-job key seed laps seats learner [record alone]) -> str
	;a job of the farm, train_child.lisp, races of the drivers kept as a
	;tree: its seats, each the place of a kept driver or :t, the one
	;learning, learner (model params spreads races rate), :nil if none is;
	;record, (name), the race recorded, :nil if it is not; and alone, each
	;seat's driver raced alone, a time trial, in turn, not a race of them
	(defq out (string-stream (cat "")))
	(tree-save out (list key seed laps *train_kept* seats
		(when learner
			(bind '(model params spreads races rate) learner)
			(list (nn-description model) (nn-kind model) params spreads races rate))
		record alone))
	(cat (str-alloc +job_size) (str out)))

(defun train-order (seed n)
	; (train-order seed n) -> (i ...)
	;0 to n, in an order of a seed
	(defq picks (rnd-picks seed n))
	(sort (map! (const !) '() 0 n) (# (if (< (elem-get picks %0) (elem-get picks %1)) -1 1))))

(defun train-seats (c seed n)
	; (train-seats c seed n) -> seats
	;the seats of a race of candidate c tried, of n: the others picked by
	;the seed, as many as fill the grid, and c's seat among them by it
	(defq others (filter (# (/= %0 c)) (train-order seed n))
		field (slice others 0 (min (dec +trial_cars) (length others))) seat (% seed (inc (length field))))
	(cat (slice field 0 seat) (list :t) (slice field seat -1)))

;a driver, all of it in one: its shape, network and params, id, the steps
;it has learnt, its gain when last measured, its colour, and the logs of
;its spreads, (rl-agent)
(enums +driver 0
	(enum hp model params id learnt gain argb spreads))

(defun train-entries (cands &optional spreads)
	; (train-entries cands [spreads]) -> (entry ...)
	;each driver as it is kept, a +entry, lib/race/records.inc, and with
	;spreads the logs of its spreads, the training's own, as its more,
	;which the roster's entries have not
	(map (lambda ((hp model params id n gain argb logs))
			(defq entry (list id hp (nn-description model) (nn-kind model) params n gain argb))
			(if spreads (push entry logs) entry))
		cands))

(defun train-keep (step round next cands)
	; (train-keep step round next cands)
	;the training's own state kept, its working file, a +training,
	;lib/race/records.inc: every driver, (train-entries), the history
	;*train_history*, (train-log), and the drivers last published; what the
	;farm's races seat from then, the drivers then the published, (file
	;step round keeps), keeps how many times it has been kept, so each is
	;told apart. Never drivers.tre, which is only published to,
	;(train-publish)
	(tree-save (file-stream *train_work* +file_open_write)
		(list step round next (train-entries cands :t) *train_history* *train_published*))
	(setq *train_keeps* (inc *train_keeps*) *train_kept* (list *train_work* step round *train_keeps*)
		*train_state* (list step round next cands)))

(defun train-heard ()
	; (train-heard)
	;what those that watch have asked: to stop, from the next answer on
	(when *train_watch*
		(each (lambda (asked)
				(case (first asked)
					(:stop (setq *train_stop* :t))
					;its history forgotten, kept so, and those that watch told,
					;its steps and rounds counted from 0 again, (train-main)
					(:clear
						(setq *train_history* (list) *train_cleared* :t)
						(watch-forget *train_watch* +train_logged)
						(if *train_state* (apply (const train-keep) *train_state*))
						(watch-say *train_watch* '(:cleared)))))
			(watch-asked *train_watch*))))

(defun history-step (thing)
	; (history-step thing) -> :nil | step
	;the step a thing of the history is of, if it is of one
	(case (first thing)
		(:step (elem-get thing +said_step_step))
		((:measure :bench :published) (elem-get thing +said_round_step))))

(defun history-trim (history steps moves)
	; (history-trim history steps moves) -> history
	;of a history only its last steps, its last moves joins and drops, and
	;its last steps rounds' tests and publishings, a round being so many
	;steps, a chart of them as long as one of the steps
	(defq newest (reduce (lambda (m h) (if (defq s (history-step h)) (max m s) m)) history -1)
		kept_moves 0 kept_benches 0 kept_published 0)
	(reverse (rfilter (lambda (h)
			(case (first h)
				(:bench (<= (setq kept_benches (inc kept_benches)) steps))
				(:published (<= (setq kept_published (inc kept_published)) steps))
				((:join :drop) (<= (setq kept_moves (inc kept_moves)) moves))
				(:t (if (defq s (history-step h)) (> s (- newest steps)) :t))))
		history)))

(defun train-log (thing)
	; (train-log thing)
	;a thing of the drivers' history said and kept, (train-keep), only the
	;last +train_history_steps of it
	(watch-say *train_watch* thing)
	(push *train_history* thing)
	(setq *train_history* (history-trim *train_history* +train_history_steps +train_history_moves)))

(defun train-answer (msg herd)
	; (train-answer msg herd) -> :nil | num
	;an answer of the farm kept by its key, (score results recording
	;learnt): after its answer's text, what a learner learnt, a tree, and
	;a race recorded, "" if none; a learner's races said as they land; and
	;the farm told, (:answered), or ended at once if asked to stop
	(bind '(key score results size learnt_size) (first (read (string-stream (slice msg +job_reply_size -1)))))
	(defq end (length msg) at (- end size))
	(. *train_answers* :insert (str key) (list score results (if (> size 0) (slice msg at end) "")
		(if (> learnt_size 0) (tree-load (string-stream (slice msg (- at learnt_size) at))))))
	(setq *train_done* (inc *train_done*))
	(train-heard)
	;a learner's races said as they land, each its own: its id, the
	;race's time, a touch +trial_touch more, and its place in it
	(and (= (length key) 1) *train_ids*
		(each (lambda ((t touches place))
				(watch-say *train_watch* (list :trial (elem-get *train_ids* (first key)) *train_step* 1
					(+ t (* touches (const (n2i (* +trial_touch +train_milli))))) place)))
			results))
	;asked to stop, the farm ended at once, the step not learnt of
	(if *train_stop* 0 (. herd :answered msg)))

(defun train-farm (jobs laps &optional per)
	; (train-farm jobs laps [per]) -> Fmap
	;each job raced on a farm, a herd of this machine, where its files are,
	;(Local), a child a node but a desktop's: its answer, (score results
	;recording learnt), milliseconds, by its key, train_child.lisp; per,
	;the races of a job, 1 if not said, its progress said in races
	(setq *train_answers* (Fmap 101) *train_done* 0 *train_total* (length jobs) *train_each* (ifn per 1))
	(jobs-farm "apps/demos/drive/train_child.lisp" jobs (list) (* laps +train_patience)
		(lambda (msg herd)
			;a child going of its own accord, idle while others still race,
			;says only so, its farm's to hear, no answer
			(if (<= (length msg) +job_reply_size) (. herd :answered msg)
				(train-answer msg herd)))
		(lambda (tries)
			(if (>= tries 3) (print "Error: no answer from the racers")))
		;each second one come to watch told all, and what it asks heard:
		;asked to stop, the farm done at once, no answer waited for; and a
		;step's progress said, so one that comes to watch has it at once
		(lambda (&ignore)
			(train-heard)
			(if *train_ids* (watch-say *train_watch* (list :progress *train_step* (* *train_done* *train_each*) (* *train_total* *train_each*))))
			(if *train_stop* :stop))
		;never on a desktop's node, so its apps keep their pace
		:gui)
	*train_answers*)

(defun train-nets (cands)
	; (train-nets cands)
	;every driver's network said, :nets, only the last kept for one that
	;comes to watch
	(watch-say *train_watch* (list :nets (map (lambda (driver) (enum-bind +driver driver model params id) (list id (nn-description model) (nn-kind model) params)) cands))))

(defun train-step (cands step)
	; (train-step cands step)
	;each driver a step learnt: a job each, +train_races races of it
	;against others picked by a seed, its seat among them by it, learnt
	;from as each ends, train_child.lisp, every driver's on the same
	;circuits, the step's; its network and spreads as it ended, and its
	;races said as times
	(defq jobs (list) seed (inc (* step 1000)) n (length cands) touch (n2i (* +trial_touch +train_milli)))
	(each (lambda (driver)
			(enum-bind +driver driver model params learnt spreads)
			(push jobs (train-job (list (!)) seed +train_laps (train-seats (!) (+ seed (!)) n)
				(list model params spreads +train_races (learn-rate (* learnt +train_races +train_laps))))))
		cands)
	(setq *train_ids* (map (# (elem-get %0 +driver_id)) cands) *train_step* step)
	(watch-say *train_watch* (list :step_start step (* (length jobs) +train_races)))
	(defq took (pii-time) answers (train-farm jobs (* +train_laps +train_races) +train_races))
	(setq *train_ids* :nil)
	(unless *train_stop*
		(each (lambda (driver)
				(bind '(score results recording learnt) (. answers :find (str (list (!)))))
				(bind '(params spreads &ignore) learnt)
				(elem-set driver +driver_params params)
				(elem-set driver +driver_spreads spreads)
				;its races as times, ms, the less the better, a touch +trial_touch
				;more, and its mean place, 1000ths
				(defq times (map (lambda ((t touches &ignore)) (+ t (* touches touch))) results)
					place (/ (* (reduce (lambda (s (t touches p)) (+ s p)) results 0) 1000) (max 1 (length results))))
				(train-log (list :step (elem-get driver +driver_id) step
					(/ (reduce (const +) times 0) (max 1 (length times)))
					(reduce (const min) times (first times)) (reduce (const max) times (first times))
					(/ (- (pii-time) took) 1000) place)))
			cands)
		;every driver's network as it now is, for one that watches
		(train-nets cands)))

(defun train-measure (cands round)
	; (train-measure cands round) -> (gain ...)
	;the drivers as kept, each alone on the circuits of a round measured
	;on, never learnt on, time trials of +train_measure_laps, a job a
	;driver a circuit, (child-alone), so a grid's place or another's mistake
	;counts for nothing: how much sooner each was home than the circuit's
	;mean, ms a lap, one stood still its time as called off; and with
	;*train_traffic*, so many races of them on each of the first
	;+train_traffic_circuits, of +train_traffic_laps, a lap's worth counted, grids of
	;+trial_cars turned on each time so each meets the others, each car's
	;time and +trial_touch a touch against its race's mean added, so one
	;that hangs back behind another, or runs into it, is measured so
	(defq n (length cands) jobs (list) keys (list) grids (list))
	(times *train_measures*
		(defq c (!) seed (rnd-name-seed (trial-name (+ +train_measure_seed (* round *train_measures*) (!)))))
		(push keys (map! (lambda ()
				(defq key (list :m seed (!)))
				(push jobs (train-job key seed +train_measure_laps (list (!)) :nil :nil :t))
				key)
			'() 0 n))
		(times (if (< c +train_traffic_circuits) *train_traffic* 0)
			(defq at (* (+ (* c *train_traffic*) (!)) +trial_cars)
				seats (map! (# (% (+ at (!)) n)) '() 0 (min n +trial_cars)) key (list :g seed (!)))
			(push jobs (train-job key seed +train_traffic_laps seats :nil))
			(push grids (list key seats))))
	(defq answers (train-farm jobs (if (nempty? grids) +train_traffic_laps +train_measure_laps)) gains (fill (list) n +double_0)
		raced (fill (list) n +double_0) raced_n (fill (list) n 0))
	;asked to stop, the measure not done
	(unless *train_stop*
		(each (lambda (circuit)
				(defq times (map (# (n2d (first (first (second (. answers :find (str %0))))))) circuit)
					mean (/ (reduce (const +) times +double_0) (n2d n)))
				(setq gains (map (# (+ %0 (- mean %1))) gains times)))
			keys)
		(each (lambda ((key seats))
				(defq scores (map (lambda ((t touches &ignore)) (+ (n2d t) (* (n2d touches) +trial_touch +train_milli)))
						(second (. answers :find (str key))))
					mean (/ (reduce (const +) scores +double_0) (n2d (length scores))))
				(each (lambda (seat score)
						(elem-set raced seat (+ (elem-get raced seat) (- mean score)))
						(elem-set raced_n seat (inc (elem-get raced_n seat))))
					seats scores))
			grids)
		(map (lambda (g r rn) (+ (/ g (n2d *train_measures*)) (if (> rn 0) (/ r (n2d (* rn +train_traffic_laps))) +double_0)))
			gains raced raced_n)))

(defun hp-held (hp)
	; (hp-held hp) -> hp
	;a driver's shape, (depth widths act), a width each hidden layer, held
	;to the floor and ceiling of +train_shapes, its last layer's width more
	;of it if it has too few; one of an older kind, all one width, so many
	;of it, and what more it held passed over
	(bind '(depth width act &ignore) hp)
	(bind '(least_depth most_depth width_step least_width most_width) +train_shapes)
	(defq widths (map (# (max least_width (min most_width %0))) (if (list? width) width (fill (list) depth width))))
	(setq widths (slice widths 0 (min most_depth (length widths))))
	(while (< (length widths) least_depth) (push widths (last widths)))
	(list (length widths) widths act))

(defun train-fit (driver)
	; (train-fit driver) -> ms
	;a driver's fitness to breed and be kept: its measured gain, less what
	;its size costs it, +train_parsimony
	(- (elem-get driver +driver_gain) (/ (* (nn-params (elem-get driver +driver_model)) +train_parsimony) 1000)))

(defun train-roulette (drivers weights total r)
	; (train-roulette drivers weights total r) -> driver
	;a driver picked by roulette, its chance its weight of the total, r 0 to 1
	(defq at (* r (n2d total)) out (first drivers))
	(some (# (if (< (setq at (- at (n2d %1))) +double_0) (setq out %0))) drivers weights)
	out)

(defun driver-make (hp params id learnt gain argb &optional spreads)
	; (driver-make hp params id learnt gain argb [spreads]) -> driver
	;a driver, +driver, of its shape, held to its limits, its network's
	;params, :nil new, or new if they are not its network's, one kept of an
	;older network, id, steps learnt, gain, colour and its spreads' logs,
	;new if not given or not its heads'
	(setq hp (hp-held hp))
	(defq model (nn-model (hp-description hp)) fits (and params (= (length params) (nn-params model))))
	(list hp model (if fits params (hp-start model)) id learnt gain argb
		(if (and fits spreads (= (length spreads) (rl-spreads-size +race_heads)))
			spreads (fill (doubles) (rl-spreads-size +race_heads) +rl_spread))))

(defun train-child (parents weights total seed id argb)
	; (train-child parents weights total seed id argb) -> (driver parent_id)
	;a copy of a driver picked by roulette, (train-roulette), its network
	;and all it has learnt, its spreads and steps learnt too; +train_reshape
	;of the time its shape changed a step, (nn-reshape), what it has learnt
	;kept as far as its shape lets; its colour argb; and the parent's id
	(bind '(r0 r1) (rnd-picks seed 2))
	(defq parent (train-roulette parents weights total r0))
	(enum-bind +driver parent hp model params learnt spreads)
	(bind '(description params) (if (< r1 +train_reshape)
		(nn-reshape model params (+ seed 200) +train_shapes)
		(list (nn-description model) (cat params))))
	(defq widths (map! (const second) (list description) 1 (- (length description) 2)))
	(list (driver-make (list (length widths) widths (third hp)) params id learnt 0 argb (cat spreads))
		(elem-get parent +driver_id)))

(defun train-argb (i)
	; (train-argb i) -> argb
	;the colour of the driver in place i of a new population, a car's
	(elem-get +livery_argbs (% i (length +livery_argbs))))

(defun train-argb-least (cands)
	; (train-argb-least cands) -> argb
	;the car's colour fewest of the drivers have, the first of those, so no
	;colour is had by more than its share
	(defq counts (map (lambda (argb) (reduce (# (if (= (elem-get %1 +driver_argb) argb) (inc %0) %0)) cands 0))
			+livery_argbs)
		least (reduce (const min) counts (first counts)))
	(elem-get +livery_argbs (find least counts)))

(defun train-argbs-shared (cands)
	; (train-argbs-shared cands) -> cands
	;each colour had by no more than its share, as many as there are drivers
	;to each colour, so two of a colour at most of sixteen: one past it
	;given the colour fewest have, the drivers' order kept
	(defq share (/ (+ (length cands) (dec (length +livery_argbs))) (length +livery_argbs)) kept (list))
	(each (lambda (driver)
			(defq argb (elem-get driver +driver_argb))
			(if (>= (reduce (# (if (= (elem-get %1 +driver_argb) argb) (inc %0) %0)) kept 0) share)
				(elem-set driver +driver_argb (train-argb-least kept)))
			(push kept driver))
		cands)
	cands)

(defun train-start ()
	; (train-start) -> (step round next cands history)
	;the training's own state, its working file; else the drivers it last
	;published, trained.tre, its steps and rounds counted on, or the user's
	;roster, drivers.tre, counted from 0, its next id kept, to train on
	;from; else new ones of the candidates. The drivers published as they
	;are, *train_published*
	(defq work (if (defq f (file-stream *train_work*)) (tree-load f))
		trained (file-stream *train_trained*)
		published (if (defq f (ifn trained (file-stream *train_drivers*))) (tree-load f))
		kept (cond
			((and (list? work) (= (length work) +training_size))
				(setq *train_published* (elem-get work +training_published))
				work)
			((and (list? published) (= (length published) +roster_size))
				(setq *train_published* (slice (elem-get published +roster_drivers) 0 (min +trial_cars (length (elem-get published +roster_drivers)))))
				(list (if trained (elem-get published +roster_step) 0) (if trained (elem-get published +roster_round) 0)
					(elem-get published +roster_next) (elem-get published +roster_drivers) (list)))))
	(cond
		(kept
			(bind '(step round next drivers history &ignore) kept)
			(list step round next
				;each driver of its entry, (train-entries), one kept before
				;colours its place's colour, its spreads the training's own, an
				;entry of the roster's who it came from there instead
				(map (lambda (entry)
						(enum-bind +entry entry id hp params learnt gain)
						(driver-make hp params id learnt gain (if (> (length entry) +entry_argb) (elem-get entry +entry_argb) (train-argb (!)))
							(and (> (length entry) +entry_more) (doubles? (defq logs (elem-get entry +entry_more))) logs)))
					drivers)
				;of the things logged, older kinds of history passed over
				(filter (lambda (thing) (and (list? thing) (find (first thing) +train_logged))) history)))
		(:t (list 0 0 (length *train_candidates*)
				(map (lambda (hp) (driver-make hp :nil (!) 0 0 (train-argb (!)))) *train_candidates*)
				(list)))))

(defun train-show (round n)
	; (train-show round n) -> :nil | bytes
	;a race of the best +trial_cars, the first of the drivers as kept, on
	;the round's first circuit measured on, recorded, to be published with
	;them if they are, (train-publish), the race the app's live mode plays
	(defq name (trial-name (+ +train_measure_seed (* round *train_measures*))) seed (rnd-name-seed name)
		key (list :s seed))
	(defq answers (train-farm (list (train-job key seed +train_measure_laps (map! (const !) '() 0 (min n +trial_cars)) :nil (list name)))
		+train_measure_laps))
	(unless *train_stop* (third (. answers :find (str key)))))

(defun train-bench (n p)
	; (train-bench n p) -> :nil | (new published)
	;the new best n, the first of the p drivers kept, and those last
	;published, each alone on +train_bench circuits named of fixed seeds,
	;the same each round, time trials, a job a driver a circuit: each
	;side's mean time a lap, ms. :nil if none are published, or asked to
	;stop
	(defq m (min n (length *train_published*)) jobs (list) keys (list))
	(when (> m 0)
		(defq seats (cat (map! (const !) '() 0 n) (map! (# (+ p (!))) '() 0 m)))
		(times *train_bench*
			(defq seed (rnd-name-seed (trial-name (+ +train_bench_seed (!)))))
			(each (lambda (seat)
					(push keys (list (defq key (list :b seed seat)) seat))
					(push jobs (train-job key seed +train_measure_laps (list seat) :nil :nil :t)))
				seats))
		(defq answers (train-farm jobs +train_measure_laps) new_sum +double_0 pub_sum +double_0)
		(unless *train_stop*
			(each (lambda ((key seat))
					(defq t (n2d (first (first (second (. answers :find (str key)))))))
					(if (< seat p) (setq new_sum (+ new_sum t)) (setq pub_sum (+ pub_sum t))))
				keys)
			(list (n2i (/ new_sum (n2d (* n *train_bench*)))) (n2i (/ pub_sum (n2d (* m *train_bench*))))))))

(defun train-publish (step round next cands race)
	; (train-publish step round next cands race)
	;the best, a grid's worth, published, trained.tre, offered to the user
	;by Telemetry, and the race with them, race.lz4, if there is one: the
	;drivers the training tests against from then. Never the roster,
	;drivers.tre, the user's
	(defq n (min +trial_cars (length cands))
		top (train-entries (slice cands 0 n)))
	(tree-save (file-stream *train_trained* +file_open_write) (list step round next top (list)))
	(if race (save race *train_race*))
	(setq *train_published* top))

(defun train-main ()
	; (train-main)
	;the drivers trained, round after round, from those kept
	;watched from the first, a panel that joins now told all as it comes
	(bind '(step round next cands history) (train-start))
	;a population smaller than was kept, the first of them, kept best first
	(if (> (length cands) *train_population*) (setq cands (slice cands 0 *train_population*)))
	(setq *train_history* history)
	;new drivers logged as they join, the population's first too, so the
	;history has each driver from its start
	(if (empty? history)
		(each (lambda (driver) (enum-bind +driver driver hp model id argb) (push *train_history* (list :join id hp (nn-description model) -1 argb)))
			cands))
	;grown to the population, drivers new to it of the shapes in turn
	(while (< (length cands) *train_population*)
		(defq grown (driver-make (elem-get *train_candidates* (% (length cands) (length *train_candidates*))) :nil next
			0 0 (train-argb-least cands)))
		(push cands grown)
		(push *train_history* (list :join next (elem-get grown +driver_hp) (nn-description (elem-get grown +driver_model)) -1 (elem-get grown +driver_argb)))
		(setq next (inc next)))
	;no colour had by more than its share, a training begun from drivers
	;published and grown with more
	(train-argbs-shared cands)
	(watch-say *train_watch* (list :start +train_name (map (lambda (driver) (enum-bind +driver driver hp model id learnt argb) (list hp (nn-description model) argb learnt id)) cands)
		;what its numbers are: the times of :step and :trial, the gains of
		;:measure, so many to a second, and which way is better
		'(:units "s" :scale 1000 :step :low :measure :high)))
	;every driver's network from the first, for one that watches to look at
	;before a round is done
	(train-nets cands)
	;its history, through every run of it, told as it was
	(each (# (watch-say *train_watch* %0)) *train_history*)
	;the drivers the farm's races seat, as they start
	(train-keep step round next cands)
	;so many rounds more, or on and on; a run of so many said as each step
	;is done, its steps of all of them, as the tests command says them, to
	;the one who started it by hand
	(defq until (if *train_rounds* (+ round *train_rounds*)) done 0)
	(while (and (not *train_stop*) (or (not until) (< round until)))
		(times *train_steps*
			(train-heard)
			;cleared, its steps and rounds counted from 0 again, as many rounds
			;left as there were
			(when *train_cleared*
				(if until (setq until (- until round)))
				(setq step 0 round 0 *train_cleared* :nil)
				(train-keep step round next cands))
			(unless *train_stop*
				(train-step cands step)
				(unless *train_stop*
					(setq step (inc step) done (inc done))
					(when *train_rounds*
						(print "=p= step " done " " (* *train_rounds* *train_steps*))
						(stream-flush (io-stream 'stdout))))))
		;kept as they have learnt, so they are measured as they are
		(unless *train_stop*
			(train-keep step round next cands)
			(if (defq gains (train-measure cands round))
				(each (# (elem-set %0 +driver_gain (n2i %1))) cands gains)))
		;stopped, what is kept is as they learnt, not yet measured
		(unless *train_stop*
			(each (# (elem-set %0 +driver_learnt (+ (elem-get %0 +driver_learnt) *train_steps*))) cands)
			(train-log (list :measure step (map (# (list (elem-get %0 +driver_id) (elem-get %0 +driver_gain))) cands)))
			;best first
			(setq cands (sort cands (# (if (> (elem-get %0 +driver_gain) (elem-get %1 +driver_gain)) -1 1))))
			(enum-bind +driver (first cands) model params id)
			(watch-say *train_watch* (list :best id (nn-description model) params))
			;the best a grid's worth tested against those published, kept so
			;first that the farm seats them, best first; published if they are
			;quicker, or if none are yet
			(train-keep step round next cands)
			;a race of the best, to be published with them if they are
			(defq race (train-show round (length cands))
				n (min +trial_cars (length cands)) bench (train-bench n (length cands)))
			(unless *train_stop*
				(if bench (train-log (list :bench step (first bench) (second bench))))
				(when (or (empty? *train_published*) (and bench (< (first bench) (second bench))))
					(train-publish step round next cands race)
					(train-log (list :published step (if bench (- (second bench) (first bench)) 0)))))
			;the next generation: the fittest +train_elite kept as they are,
			;(train-fit), each place after them a child, (train-child), its
			;parents picked of all of them by roulette, as their fitness weighs
			;them, each child
			;the colour of the one whose place it takes
			(setq cands (sort cands (# (if (> (train-fit %0) (train-fit %1)) -1 1))))
			(defq fits (map (const train-fit) cands) floor (reduce (const min) fits (first fits))
				weights (map (# (+ (- %0 floor) +train_roulette_least)) fits)
				total (reduce (const +) weights 0) parents (cat cands))
			(each! (lambda ()
					(defq k (!) worst (elem-get cands k) seed (+ (* round 1000) k))
					(bind '(child parent_id) (train-child parents weights total seed next (elem-get worst +driver_argb)))
					(train-log (list :drop (elem-get worst +driver_id)))
					(elem-set cands k child)
					(train-log (list :join next (elem-get child +driver_hp) (nn-description (elem-get child +driver_model))
						parent_id (elem-get child +driver_argb)))
					(setq next (inc next)))
				'() (min +train_elite (length cands)) (length cands))
			(setq round (inc round))
			;every driver's network, the copies and any new one with them
			(train-nets cands)
			(train-keep step round next cands)))
	(watch-say *train_watch* (list :done)))

(defun train-run ()
	; (train-run)
	;one training at a time: none if another is going, whoever started it
	(if (setq *train_watch* (watch-alone +train_name)) (train-main)))
