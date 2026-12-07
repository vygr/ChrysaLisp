;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a driver trained: networks of many shapes and ways of learning tried
; against each other, the better kept, the best trained on and kept as a
; file the app drives with. Run by hand, as a bake is:
;
;	lisp -r (import {apps/demos/drive/train.lisp}) (train-run)
;
; The file only defines; (train-run) runs it once all of it is read, so
; the file edited as a run goes on is nothing to that run, an import
; reading a form at a time.
;
; A driver is a set of hyperparameters and its network, (depth width act
; sigma rate pairs laps): a network of depth layers of width units of act,
; the last two outputs of tanh, x and y, (race-brain); learnt by evolution
; strategies, lib/nn/es.inc, so much noise, so fast, so many pairs of trials
; a step, each a race of so many laps against the other drivers, its score
; its time, train.inc. A trial's seat on the grid and the others in the
; race are picked by its seed, so a driver learns to race from the front,
; the middle and the back, and its pair of trials, plus and minus, are the
; same race but for it.
;
; The drivers are trained as a population, Jaderberg et al. 2017, one
; driver a candidate, as many as there are, a race seating +trial_cars of
; them: a round, each learns a few steps, then all race each other on
; races none learnt on, in races of a grid's worth, each measured by how
; much sooner it is home than its race's mean; the worst two are given up,
; and the best two copied in their place, network and all, their noise and
; rate moved up or down a little, so the hyperparameters are learnt as the
; networks are, and a good shape of network spreads by being copied. The
; drivers are kept, apps/demos/drive/drivers.tre, as they start, before
; they are measured, and after each round, the drivers the farm's races
; seat and the app's, and a run starts from them, so it may be stopped and
; started at any time.
;
; Each step's races of every driver are one farm's work, train_child.lisp,
; a child a node. All of it is said as it goes, lib/task/watch.inc, to the
; Telemetry app on any machine of the mesh. The measure's races are
; recorded as they run, lz4 to memory, and of each round the best driver's
; race it won, or its first, kept, apps/demos/drive/race.lz4, the race the
; app's live mode plays, round and round.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/nn/es.inc")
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
		(2 32 :relu 0.1 0.05 16 1) (3 32 :relu 0.1 0.05 16 1) (4 32 :relu 0.1 0.05 16 1)
		(2 64 :relu 0.1 0.05 16 1) (2 32 :relu 0.05 0.02 16 1) (3 32 :relu 0.05 0.02 16 1)
		(2 32 :relu 0.1 0.05 32 1) (2 16 :relu 0.1 0.05 16 1)))
	*train_population* (ifn (get '*train_population*) 16)
	*train_steps* (ifn (get '*train_steps*) 4) *train_rounds* (get '*train_rounds*)
	*train_measures* (ifn (get '*train_measures*) 16) *train_replace* (get '*train_replace*)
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
	;y a network starts with, its pace at the most, so it drives from the
	;first, and what a job may take a lap of its race before it is given out
	;again, five times or more what a lap takes a node
	+train_measure_seed 900001 +train_measure_laps 1 +train_go (n2d 2) +train_patience 15000000
	;how much a copied driver's noise and rate are moved, down or up, and
	;the least and most pairs it may have
	+train_nudge ''(0.8 1.25) +train_pairs_least 16 +train_pairs_most 64
	;the least and most noise and rate a driver may have
	+train_sigma_least 0.03 +train_sigma_most 0.25 +train_rate_least 0.01 +train_rate_most 0.1
	;how much better, ms a race, the best must be measured than the worst
	;to take its place; every how many rounds a driver new to the race,
	;one of the candidates, takes the worst place; and how many steps a
	;driver learns before it may be given up, a new one its chance
	+train_margin 300 +train_fresh 4 +train_young 8
	*train_answers* (Fmap 101) *train_watch* :nil
	;where and when the drivers the farm's races seat were kept, (file step
	;round)
	*train_kept* :nil
	;the measure's races of the round, each (key seats)
	*train_raced* (list)
	;the history of the training, through every run of it, kept with the
	;drivers: each thing said of its drivers' steps, measures, joins and
	;drops, (train-log), told again to one that watches as a run starts;
	;and the state last kept, (train-keep), kept again as it is cleared
	*train_history* (list) *train_state* :nil
	+train_logged ''(:step :measure :join :drop :bench :published)
	;the drivers last published, each as drivers.tre has it, and the seed
	;of the first circuit they are tested on, named by it
	*train_published* (list) +train_bench_seed 700001 *train_keeps* 0
	;how many steps of history are kept, and how many of the drivers'
	;joins and drops, which have no step
	+train_history_steps 16 +train_history_moves 64
	;milliseconds in a second
	+train_milli (n2d 1000)
	;the ids of the candidates whose trials are out, by their place, and the step
	*train_ids* :nil *train_step* 0
	;the seat each trial's driver had, by (c pair), as its trials are out
	*train_seats_of* (Fmap 101)
	;the run's name, of which there is one at a time
	+train_name "Drive drivers"
	;asked to stop, by one that watches, (watch-ask); the races of the step
	;out answered, and how many
	*train_stop* :nil *train_done* 0 *train_total* 0)

(defun hp-description (hp)
	; (hp-description hp) -> description
	;the network of a candidate
	(bind '(depth width act &ignore) hp)
	(cat (list (list :input +sight_size)) (map! (lambda () (list :dense width act)) '() 0 depth)
		'((:dense 2 :tanh) (:loss :mse))))

(defun hp-start (model)
	; (hp-start model) -> params
	;a network at random, but its y at its most, so it drives from the first
	(defq params (nn-init model))
	(elem-set params (inc (elem-get (last (nn-layers model)) +nn_layer_biases)) +train_go)
	params)

(defun train-job (key seed laps seats tried &optional record)
	; (train-job key seed laps seats tried [record]) -> str
	;a job of the farm, train_child.lisp, a race of the drivers kept as a
	;tree: its seats, each the place of a kept driver or :t, the one tried,
	;(sign sigma model params), :nil if none is, and record, (name path),
	;the race recorded to a file, :nil if it is not
	(defq out (string-stream (cat "")))
	(tree-save out (list key seed laps *train_kept* seats
		(when tried
			(bind '(sign sigma model params) tried)
			(list sign sigma (nn-description model) (nn-kind model) params))
		record))
	(cat (str-alloc +job_size) (str out)))

(defun train-order (seed n)
	; (train-order seed n) -> (i ...)
	;0 to n, in an order of a seed
	(defq picks (rnd-picks seed n))
	(sort (map! (lambda () (!)) '() 0 n) (lambda (a b) (if (< (elem-get picks a) (elem-get picks b)) -1 1))))

(defun train-seats (c seed n)
	; (train-seats c seed n) -> seats
	;the seats of a race of candidate c tried, of n: the others picked by
	;the seed, as many as fill the grid, and c's seat among them by it
	(defq others (filter (# (/= %0 c)) (train-order seed n))
		field (slice others 0 (min (dec +trial_cars) (length others))) seat (% seed (inc (length field))))
	(cat (slice field 0 seat) (list :t) (slice field seat -1)))

;a driver, all of it in one: its hyperparameters, network and params,
;id, the steps it has learnt, its gain when last measured, and its colour
(enums +driver 0
	(enum hp model params id learnt gain argb))

(defun train-entries (cands)
	; (train-entries cands) -> (entry ...)
	;each driver as it is kept, (id hp description kind params learnt gain
	;argb), argb its colour
	(map (lambda ((hp model params id n gain argb)) (list id hp (nn-description model) (nn-kind model) params n gain argb))
		cands))

(defun train-keep (step round next cands)
	; (train-keep step round next cands)
	;the training's own state kept, its working file, (step round next
	;drivers history published): every driver, (train-entries), the history
	;*train_history*, (train-log), and the drivers last published; what the
	;farm's races seat from then, the drivers then the published, (file
	;step round keeps), keeps how many times it has been kept, so each is
	;told apart. Never drivers.tre, which is only published to,
	;(train-publish)
	(tree-save (file-stream *train_work* +file_open_write)
		(list step round next (train-entries cands) *train_history* *train_published*))
	(setq *train_keeps* (inc *train_keeps*) *train_kept* (list *train_work* step round *train_keeps*)
		*train_state* (list step round next cands)))

(defun train-heard ()
	; (train-heard)
	;what those that watch have asked: to stop, from the next answer on
	(when *train_watch*
		(each (lambda (asked)
				(case (first asked)
					(:stop (setq *train_stop* :t))
					;its history forgotten, kept so, and those that watch told
					(:clear
						(setq *train_history* (list))
						(watch-forget *train_watch* +train_logged)
						(if *train_state* (apply (const train-keep) *train_state*))
						(watch-say *train_watch* '(:cleared)))))
			(watch-asked *train_watch*))))

(defun history-step (thing)
	; (history-step thing) -> :nil | step
	;the step a thing of the history is of, if it is of one
	(case (first thing)
		(:step (third thing))
		((:measure :bench :published) (second thing))))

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

(defun train-farm (jobs laps)
	; (train-farm jobs laps) -> Fmap
	;each job raced on a farm, a herd of this machine, where its files are,
	;(Local), a child a node but a desktop's: its answer, (score time
	;touches place), milliseconds, by its key
	(setq *train_answers* (Fmap 101) *train_done* 0 *train_total* (length jobs))
	(jobs-farm "apps/demos/drive/train_child.lisp" jobs (list) (* laps +train_patience)
		(lambda (msg herd)
			(bind '(key &rest answer) (first (read (string-stream (slice msg +job_reply_size -1)))))
			;a race recorded, its bytes after its answer's text, "" if none
			(push answer (if (> (defq size (last answer)) 0) (slice msg (- (length msg) size) -1) ""))
			(. *train_answers* :insert (str key) answer)
			(setq *train_done* (inc *train_done*))
			(train-heard)
			;a trial's race said as it lands, (c pair sign), its candidate's id,
			;its time and its place in the race
			(and (= (length key) 3) *train_ids*
				(defq at (. *train_seats_of* :find (str (slice key 0 2))))
				(watch-say *train_watch* (list :trial (elem-get *train_ids* (first key)) *train_step* (third key) (neg (first answer))
					(third (elem-get (second answer) at)))))
			;asked to stop, the farm ended at once, the step not learnt of
			(if *train_stop* 0 (. herd :answered msg)))
		(lambda (tries)
			(if (>= tries 3) (print "Error: no answer from the racers")))
		;each second one come to watch told all, and what it asks heard:
		;asked to stop, the farm done at once, no answer waited for; and a
		;step's progress said, so one that comes to watch has it at once
		(lambda (&ignore)
			(train-heard)
			(if *train_ids* (watch-say *train_watch* (list :progress *train_step* *train_done* *train_total*)))
			(if *train_stop* :stop))
		;never on a desktop's node, so its apps keep their pace
		:gui)
	*train_answers*)

(defun train-nets (cands)
	; (train-nets cands)
	;every driver's network said, :nets, only the last kept for one that
	;comes to watch
	(watch-say *train_watch* (list :nets (map (lambda ((& model params id &ignore)) (list id (nn-description model) (nn-kind model) params)) cands))))

(defun train-step (cands step)
	; (train-step cands step)
	;each candidate a step learnt: its pairs of trials raced, plus and
	;minus, the same seeds of race and noise as every other's, (es-step)
	;a pair of each in turn, so all of them are raced through the step
	;together, every one's places coming in from its start
	(defq jobs (list) seats_of (setq *train_seats_of* (Fmap 101))
		most (reduce (lambda (most (hp &ignore)) (max most (elem-get hp 5))) cands 0))
	(times most
		(defq p (!))
		(each (lambda ((hp model params &ignore))
				(defq c (!))
				(bind '(& & & sigma & pairs laps &ignore) hp)
				(when (< p pairs)
					(defq seed (+ (* step 1000) p 1) seats (train-seats c seed (length cands)))
					(. seats_of :insert (str (list c p)) (find :t seats))
					(push jobs (train-job (list c p 1) seed laps seats (list 1 (n2d sigma) model params))
						(train-job (list c p -1) seed laps seats (list -1 (n2d sigma) model params)))))
			cands))
	(setq *train_ids* (map (# (elem-get %0 3)) cands) *train_step* step)
	(watch-say *train_watch* (list :step_start step (length jobs)))
	(defq took (pii-time) answers (train-farm jobs (reduce (lambda (most (hp &ignore)) (max most (elem-get hp 6))) cands 1)))
	(setq *train_ids* :nil)
	(unless *train_stop* (each (lambda ((hp model params id &ignore))
			(defq c (!))
			(bind '(& & & sigma rate pairs &ignore) hp)
			(defq trials (map! (lambda ()
					(list (+ (* step 1000) (!) 1)
						(n2d (first (. answers :find (str (list c (!) 1)))))
						(n2d (first (. answers :find (str (list c (!) -1)))))))
				'() 0 pairs))
			(defq scores (reduce (lambda (out (& p m)) (push out p m)) trials (list))
				mean (n2i (/ (reduce (const +) scores +double_0) (n2d (length scores))))
				low (n2i (reduce (const min) scores (first scores))) high (n2i (reduce (const max) scores (first scores)))
				;its place in each of its races, the cars home before it, its mean
				;a thousand times, as like a step as another whatever the circuits
				places (reduce (lambda (out p)
						(defq at (. seats_of :find (str (list c p))))
						(each (lambda (sign)
								(push out (third (elem-get (second (. answers :find (str (list c p sign)))) at))))
							'(1 -1))
						out)
					(map! (lambda () (!)) '() 0 pairs) (list))
				place (/ (* (reduce (const +) places 0) 1000) (max 1 (length places))))
			;said as times, ms, the less the better, and its mean place, 1000ths
			(train-log (list :step id step (neg mean) (neg high) (neg low) (/ (- (pii-time) took) 1000) place))
			(es-step params trials (n2d sigma) (n2d rate)))
		cands)
		;every driver's network as it now is, for one that watches
		(train-nets cands)))

(defun train-measure (cands round)
	; (train-measure cands round) -> (gain ...)
	;the drivers as kept raced against each other on the races of a round
	;measured on, never learnt on, each of +train_measure_laps: on each
	;circuit, named by a seed, (trial-name), all of them, in races of a
	;grid's worth picked by it, so each races once a circuit, each race
	;recorded to memory, (train-raced); how much sooner each was home than
	;its race's mean, a touch +trial_touch more time, ms a race
	(defq n (length cands) jobs (list) races (list) touch (* +trial_touch +train_milli))
	(times *train_measures*
		(defq name (trial-name (+ +train_measure_seed (* round *train_measures*) (!))) seed (circuit-seed name)
			order (train-order seed n) from 0)
		(while (< from n)
			(defq seats (slice order from (min n (+ from +trial_cars))) key (list :m seed from))
			(push jobs (train-job key seed +train_measure_laps seats :nil (list name)))
			(push races (list key seats))
			(setq from (+ from +trial_cars))))
	(setq *train_raced* races)
	(defq answers (train-farm jobs +train_measure_laps) gains (fill (list) (length cands) +double_0))
	;asked to stop, the measure not done
	(unless *train_stop*
		(each (lambda ((key seats &ignore))
				(defq times (map (lambda ((t touches &ignore)) (+ (n2d t) (* (n2d touches) touch)))
						(second (. answers :find (str key))))
					mean (/ (reduce (const +) times +double_0) (n2d (length times))))
				(each (lambda (c t) (elem-set gains c (+ (elem-get gains c) (- mean t)))) seats times))
			races)
		(map (# (/ %0 (n2d *train_measures*))) gains)))

(defun hp-nudge (hp seed)
	; (hp-nudge hp seed) -> hp
	;a driver's hyperparameters, its noise and rate each moved down or up a
	;little, and now and then its pairs halved or doubled, of a seed
	(bind '(depth width act sigma rate pairs laps) hp)
	(bind '(a b c) (rnd-picks seed 3))
	(bind '(down up) +train_nudge)
	(list depth width act (* sigma (if (< a +double_1/2) down up)) (* rate (if (< b +double_1/2) down up))
		(cond
			((< c +double_1/4) (max +train_pairs_least (/ pairs 2)))
			((> c (- +double_1 +double_1/4)) (min +train_pairs_most (* pairs 2)))
			(:t pairs))
		laps))

(defun hp-held (hp)
	; (hp-held hp) -> hp
	;a driver's hyperparameters held to their limits, its noise, rate and
	;pairs, so none drifts where it cannot learn
	(bind '(depth width act sigma rate pairs laps) hp)
	(list depth width act (max +train_sigma_least (min +train_sigma_most sigma))
		(max +train_rate_least (min +train_rate_most rate))
		(max +train_pairs_least (min +train_pairs_most pairs)) laps))

(defun driver-make (hp params id learnt gain argb)
	; (driver-make hp params id learnt gain argb) -> driver
	;a driver, +driver, of its hyperparameters, held to their limits, its
	;network's params, :nil new, id, steps learnt, gain and colour
	(setq hp (hp-held hp))
	(defq model (nn-model (hp-description hp)))
	(list hp model (if params params (hp-start model)) id learnt gain argb))

(defun train-argb (i)
	; (train-argb i) -> argb
	;the colour of the driver in place i of a new population, a car's
	(elem-get +livery_argbs (% i (length +livery_argbs))))

(defun train-argb-least (cands)
	; (train-argb-least cands) -> argb
	;the car's colour fewest of the drivers have, the first of those, so no
	;colour is had by more than its share
	(defq counts (map (lambda (argb) (reduce (lambda (n d) (if (= (elem-get d +driver_argb) argb) (inc n) n)) cands 0))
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
			(if (>= (reduce (lambda (n d) (if (= (elem-get d +driver_argb) argb) (inc n) n)) kept 0) share)
				(elem-set driver +driver_argb (train-argb-least kept)))
			(push kept driver))
		cands)
	cands)

(defun train-start ()
	; (train-start) -> (step round next cands history)
	;the training's own state, its working file; else the drivers it last
	;published, trained.tre, or the user's roster, drivers.tre, to train on
	;from; else new ones of the candidates. The drivers published as they
	;are, *train_published*
	(defq work (if (defq f (file-stream *train_work*)) (tree-load f))
		published (if (defq f (ifn (file-stream *train_trained*) (file-stream *train_drivers*))) (tree-load f))
		kept (cond
			((and (list? work) (= (length work) 6))
				(setq *train_published* (elem-get work 5))
				work)
			((and (list? published) (= (length published) 5))
				(setq *train_published* (slice (elem-get published 3) 0 (min +trial_cars (length (elem-get published 3)))))
				(list (first published) (second published) (third published) (elem-get published 3) (list)))))
	(cond
		(kept
			(bind '(step round next drivers history &ignore) kept)
			(list step round next
				;each driver of its entry, (train-entries), one kept before
				;colours its place's colour
				(map (lambda (entry)
						(bind '(id hp & & params learnt gain &ignore) entry)
						(driver-make hp params id learnt gain (if (> (length entry) 7) (elem-get entry 7) (train-argb (!)))))
					drivers)
				;of the things logged, older kinds of history passed over
				(filter (lambda (thing) (and (list? thing) (find (first thing) +train_logged))) history)))
		(:t (list 0 0 (length *train_candidates*)
				(map (lambda (hp) (driver-make hp :nil (!) 0 0 (train-argb (!)))) *train_candidates*)
				(list)))))

(defun train-raced (best)
	; (train-raced best) -> :nil | bytes
	;of the measure's recorded races, driver best's place among them as
	;they were raced, the one it won, or its first, the race published with
	;the drivers if they are, (train-publish); the rest let go of
	(defq kept :nil)
	(each (lambda ((key seats))
			(bind '(& results & bytes) (. *train_answers* :find (str key)))
			(and (defq at (find best seats)) (nempty? bytes)
				(or (not kept) (= (third (elem-get results at)) 1)) (setq kept bytes)))
		*train_raced*)
	(setq *train_raced* (list))
	kept)

(defun train-bench (n p)
	; (train-bench n p) -> :nil | (new published)
	;the new best n, the first of the p drivers kept, raced against those
	;last published on +train_bench circuits named of fixed seeds, the same
	;each round: a race a grid's worth, the new and the published
	;alternating, and again the other way round, so the grid favours
	;neither; each side's mean time a race, a touch +trial_touch more, ms.
	;:nil if none are published, or asked to stop
	(defq pubs (length *train_published*) m (min n pubs) jobs (list) races (list)
		touch (* +trial_touch +train_milli) half (/ +trial_cars 2))
	(when (> m 0)
		(times *train_bench*
			(defq name (trial-name (+ +train_bench_seed (!))) seed (circuit-seed name) at 0)
			(while (< at m)
				(defq pairs (map! (lambda () (!)) '() at (min m (+ at half))))
				(each (lambda (new_first)
						;the new the places of the drivers kept, the published after all p
						(defq seats (reduce (lambda (out k)
								(defq a k b (+ p k))
								(if new_first (push out a b) (push out b a)))
							pairs (list)) key (list :b seed at (if new_first 1 0)))
						(push jobs (train-job key seed +train_measure_laps seats :nil))
						(push races (list key seats)))
					'(:t :nil))
				(setq at (+ at half))))
		(defq answers (train-farm jobs +train_measure_laps) new_sum +double_0 pub_sum +double_0 counted 0)
		(unless *train_stop*
			(each (lambda ((key seats))
					(each (lambda (seat (t touches &ignore))
							(defq ms (+ (n2d t) (* (n2d touches) touch)))
							(if (< seat p) (setq new_sum (+ new_sum ms)) (setq pub_sum (+ pub_sum ms)))
							(setq counted (inc counted)))
						seats (second (. answers :find (str key)))))
				races)
			(defq each_side (n2d (/ counted 2)))
			(list (n2i (/ new_sum each_side)) (n2i (/ pub_sum each_side))))))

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
	(setq *train_history* history)
	;new drivers logged as they join, the population's first too, so the
	;history has each driver from its start
	(if (empty? history)
		(each (lambda ((hp model & id & & argb)) (push *train_history* (list :join id hp (nn-description model) -1 argb)))
			cands))
	;grown to the population, drivers new to it of the shapes in turn
	(while (< (length cands) *train_population*)
		(defq grown (driver-make (elem-get *train_candidates* (% (length cands) (length *train_candidates*))) :nil next
			0 0 (train-argb-least cands)))
		(push cands grown)
		(push *train_history* (list :join next (first grown) (nn-description (second grown)) -1 (elem-get grown +driver_argb)))
		(setq next (inc next)))
	;no colour had by more than its share, a training begun from drivers
	;published and grown with more
	(train-argbs-shared cands)
	(watch-say *train_watch* (list :start +train_name (map (lambda ((hp model & id n & argb)) (list hp (nn-description model) argb n id)) cands)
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
	;so many rounds more, or on and on
	(defq until (if *train_rounds* (+ round *train_rounds*)))
	(while (and (not *train_stop*) (or (not until) (< round until)))
		(times *train_steps*
			(train-heard)
			(unless *train_stop*
				(train-step cands step)
				(unless *train_stop* (setq step (inc step)))))
		;kept as they have learnt, so they are measured as they are
		(unless *train_stop*
			(train-keep step round next cands)
			(if (defq gains (train-measure cands round))
				(each (lambda (driver gain) (elem-set driver +driver_gain (n2i gain))) cands gains)))
		;stopped, what is kept is as they learnt, not yet measured
		(unless *train_stop*
			(each (# (elem-set %0 +driver_learnt (+ (elem-get %0 +driver_learnt) *train_steps*))) cands)
			(train-log (list :measure step (map (lambda ((& & & id & gain &ignore)) (list id gain)) cands)))
			;the best's race, to be published with it if it is, by its place
			;as they were raced
			(defq best 0)
			(each (# (if (> (elem-get %0 +driver_gain) (elem-get (elem-get cands best) +driver_gain)) (setq best (!)))) cands)
			(defq race (train-raced best))
			;best first
			(setq cands (sort cands (lambda (a b) (if (> (elem-get a +driver_gain) (elem-get b +driver_gain)) -1 1))))
			(bind '(& best_model best_params best_id &ignore) (first cands))
			(watch-say *train_watch* (list :best best_id (nn-description best_model) best_params))
			;the best a grid's worth tested against those published, kept so
			;first that the farm seats them, best first; published if they are
			;quicker, or if none are yet
			(train-keep step round next cands)
			(defq n (min +trial_cars (length cands)) bench (train-bench n (length cands)))
			(unless *train_stop*
				(if bench (train-log (list :bench step (first bench) (second bench))))
				(when (or (empty? *train_published*) (and bench (< (first bench) (second bench))))
					(train-publish step round next cands race)
					(train-log (list :published step (if bench (- (second bench) (first bench)) 0)))))
			;the worst given up, the best copied in their place, moved a little,
			;each copy the colour of the one it takes the place of: only when
			;the best is clearly better, and the worst has had its chance
			(defq given_up (list))
			(times (ifn *train_replace* (max 1 (/ (length cands) 4)))
				(defq k (- (length cands) 1 (!)) from (elem-get cands (!)) worst (elem-get cands k))
				(when (and (> (- (elem-get from +driver_gain) (elem-get worst +driver_gain)) +train_margin)
						(>= (elem-get worst +driver_learnt) +train_young))
					(bind '(hp & params id learnt &ignore) from)
					(train-log (list :drop (elem-get worst +driver_id)))
					(defq copy (driver-make (hp-nudge hp (+ (* round 100) (!))) (cat params) next learnt 0 (elem-get worst +driver_argb)))
					(elem-set cands k copy)
					(push given_up k)
					(train-log (list :join next (first copy) (nn-description (second copy)) id (elem-get copy +driver_argb)))
					(setq next (inc next))))
			;every so many rounds a driver new to the race, of one of the
			;candidates' shapes, in the worst place left that has had its
			;chance, so the search goes on looking
			(when (and (= (% round +train_fresh) (dec +train_fresh))
					(defq k (rsome (lambda (driver) (and (not (find (!) given_up)) (>= (elem-get driver +driver_learnt) +train_young) (!)))
						cands)))
				(defq hp (elem-get *train_candidates* (% round (length *train_candidates*))) worst (elem-get cands k)
					fresh (driver-make hp :nil next 0 0 (elem-get worst +driver_argb)))
				(train-log (list :drop (elem-get worst +driver_id)))
				(elem-set cands k fresh)
				(train-log (list :join next (first fresh) (nn-description (second fresh)) -1 (elem-get fresh +driver_argb)))
				(setq next (inc next)))
			(setq round (inc round))
			;every driver's network, the copies and any new one with them
			(train-nets cands)
			(train-keep step round next cands)))
	(watch-say *train_watch* (list :done)))

(defun train-run ()
	; (train-run)
	;one training at a time: none if another is going, whoever started it
	(if (setq *train_watch* (watch-alone +train_name)) (train-main)))
