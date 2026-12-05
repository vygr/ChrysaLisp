;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a driver trained: networks of many shapes and ways of learning tried
; against each other, the better kept, the best trained on and kept as a
; file the app drives with. Run by hand, as a bake is:
;
;	lisp -r (import {apps/demos/drive/train.lisp})
;
; A driver is a set of hyperparameters and its network, (depth width act
; sigma rate pairs laps): a network of depth layers of width units of act,
; the last two outputs of tanh, x and y, (race-brain); learnt by evolution
; strategies, lib/nn/es.inc, so much noise, so fast, so many pairs of trials
; a step, each a race of so many laps, its score the car's time, train.inc.
; Each driver's races are the same as every other's, seed for seed, and in
; each the one car it drives is the only one that differs, so a score is
; its own.
;
; Eight drivers are kept, and trained as a population, Jaderberg et al.
; 2017: a round, each learns a few steps, then all are raced on races none
; learnt on, measured by how much sooner each is home than the rule in its
; seat; the worst two are given up, and the best two copied in their
; place, network and all, their noise and rate moved up or down a little,
; so the hyperparameters are learnt as the networks are, and a good shape
; of network spreads by being copied. The eight are kept after each round,
; apps/demos/drive/drivers.tre, the app's drivers, and a run starts from
; them, so it may be stopped and started at any time.
;
; Each step's races of every driver are one farm's work, train_child.lisp,
; a child a node. All of it is said as it goes, lib/task/watch.inc, to the
; Telemetry app on any machine of the mesh, and the eight race each other
; as they are, in time, as it is watched, train_live.lisp.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/nn/es.inc")
(import "lib/task/watch.inc")
(import "./train.inc")

;what is tried and kept, unless the one who runs it has said, before it:
;the drivers to start from if none are kept, the steps of a round, how
;many rounds more, :nil on and on, how many races they are measured on, how
;many are given up a round, and where the drivers are kept
(defq *train_candidates* (ifn (get '*train_candidates*) '(
		(2 32 :relu 0.1 0.05 16 1) (3 32 :relu 0.1 0.05 16 1) (4 32 :relu 0.1 0.05 16 1)
		(2 64 :relu 0.1 0.05 16 1) (2 32 :relu 0.05 0.02 16 1) (3 32 :relu 0.05 0.02 16 1)
		(2 32 :relu 0.1 0.05 32 1) (2 16 :relu 0.1 0.05 16 1)))
	*train_steps* (ifn (get '*train_steps*) 4) *train_rounds* (get '*train_rounds*)
	*train_measures* (ifn (get '*train_measures*) 16) *train_replace* (ifn (get '*train_replace*) 2)
	*train_drivers* (ifn (get '*train_drivers*) "apps/demos/drive/drivers.tre"))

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
	*train_answers* (Fmap 101) *train_t0* (pii-time) *train_watch* :nil
	;the ids of the candidates whose trials are out, by their place, and the step
	*train_ids* :nil *train_step* 0
	;the race watched as it is run, train_live.lisp
	+train_live "apps/demos/drive/train_live.lisp"
	;asked to stop, by one that watches, (watch-ask); the races of the step
	;out answered, and how many
	*train_stop* :nil *train_done* 0 *train_total* 0)

(defun train-say (&rest words)
	; (train-say word ...)
	;said, with how long since the start, minutes
	(print (str (/ (- (pii-time) *train_t0*) 60000000)) "m " (apply (const cat) (map (const str) words))))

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

(defun train-job (key seed sign sigma laps model params)
	; (train-job key seed sign sigma laps model params) -> str
	;a job of the farm, train_child.lisp: the trial, the network as a tree,
	;:nil model the rule
	(defq out (string-stream (cat "")))
	(tree-save out (list key seed sign sigma laps (if model (nn-description model)) (if model (nn-kind model)) params))
	(cat (str-alloc +job_size) (str out)))

(defun train-heard ()
	; (train-heard)
	;what those that watch have asked: to stop, from the next answer on
	(when *train_watch*
		(each (lambda (asked) (if (eql (first asked) :stop) (setq *train_stop* :t)))
			(watch-asked *train_watch*))))

(defun train-farm (jobs laps)
	; (train-farm jobs laps) -> Fmap
	;each job raced on a farm, a herd of this machine, where its files are,
	;(Local), a child a node but a desktop's: its answer, (score time
	;touches place), milliseconds, by its key
	(setq *train_answers* (Fmap 101) *train_done* 0 *train_total* (length jobs))
	(jobs-farm "apps/demos/drive/train_child.lisp" jobs (list) (* laps +train_patience)
		(lambda (msg herd)
			(bind '(key &rest answer) (first (read (string-stream (slice msg +job_reply_size -1)))))
			(. *train_answers* :insert (str key) answer)
			(setq *train_done* (inc *train_done*))
			(train-heard)
			;a trial's race said as it lands, (c pair sign), its candidate's id
			(and (= (length key) 3) *train_ids*
				(watch-say *train_watch* (list :trial (elem-get *train_ids* (first key)) *train_step* (third key) (neg (first answer)))))
			;asked to stop, the farm ended at once, the step not learnt of
			(if *train_stop* 0 (. herd :answered msg)))
		(lambda (tries)
			(if (>= tries 3) (train-say "Error: no answer from the racers")))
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

(defun train-step (cands step)
	; (train-step cands step)
	;each candidate a step learnt: its pairs of trials raced, plus and
	;minus, the same seeds of race and noise as every other's, (es-step)
	(defq jobs (list))
	(each (lambda ((hp model params &ignore))
			(defq c (!))
			(bind '(& & & sigma & pairs laps &ignore) hp)
			(times pairs
				(defq seed (+ (* step 1000) (!) 1))
				(push jobs (train-job (list c (!) 1) seed 1 (n2d sigma) laps model params)
					(train-job (list c (!) -1) seed -1 (n2d sigma) laps model params))))
		cands)
	(setq *train_ids* (map (# (elem-get %0 3)) cands) *train_step* step)
	(watch-say *train_watch* (list :step_start step (length jobs)))
	(defq took (pii-time) answers (train-farm jobs (reduce (lambda (most (hp &ignore)) (max most (elem-get hp 6))) cands 1)))
	(setq *train_ids* :nil)
	(unless *train_stop* (each (lambda ((hp model params id))
			(defq c (!))
			(bind '(& & & sigma rate pairs &ignore) hp)
			(defq trials (map! (lambda ()
					(list (+ (* step 1000) (!) 1)
						(n2d (first (. answers :find (str (list c (!) 1)))))
						(n2d (first (. answers :find (str (list c (!) -1)))))))
				'() 0 pairs))
			(defq scores (reduce (lambda (out (& p m)) (push out p m)) trials (list))
				mean (n2i (/ (reduce (const +) scores +double_0) (n2d (length scores))))
				low (n2i (reduce (const min) scores (first scores))) high (n2i (reduce (const max) scores (first scores))))
			;said as times, ms, the less the better
			(train-say "  " hp " trials " (/ (neg mean) 1000) " s, " (/ (neg high) 1000) " to " (/ (neg low) 1000))
			(watch-say *train_watch* (list :step id step (neg mean) (neg high) (neg low) (/ (- (pii-time) took) 1000)))
			(es-step params trials (n2d sigma) (n2d rate)))
		cands)))

(defun train-measure (cands round)
	; (train-measure cands round) -> (gain ...)
	;each driver raced as it is on the races of a round measured on, never
	;learnt on, and the rule in
	;its seat on the same, each of +train_measure_laps: how much sooner it
	;was home than the rule, ms a race
	(defq jobs (list))
	(times *train_measures*
		(defq seed (+ +train_measure_seed (* round *train_measures*) (!)))
		(push jobs (train-job (list :rule (!)) seed 0 +double_0 +train_measure_laps :nil :nil))
		(each (lambda ((hp model params &ignore))
				(push jobs (train-job (list (!) seed) seed 0 +double_0 +train_measure_laps model params)))
			cands))
	(defq answers (train-farm jobs +train_measure_laps))
	;asked to stop, the measure not done
	(unless *train_stop* (map (lambda (cand)
			(defq c (!) gain +double_0)
			(times *train_measures*
				(defq seed (+ +train_measure_seed (* round *train_measures*) (!)))
				(setq gain (+ gain (- (n2d (first (. answers :find (str (list c seed)))))
					(n2d (first (. answers :find (str (list :rule (!))))))))))
			(/ gain (n2d *train_measures*)))
		cands)))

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

(defun driver-make (hp params id)
	; (driver-make hp params id) -> (hp model params id)
	;a driver of its hyperparameters, held to their limits, its network's
	;params, :nil new, and id
	(setq hp (hp-held hp))
	(defq model (nn-model (hp-description hp)))
	(list hp model (if params params (hp-start model)) id))

(defun train-argb (i)
	; (train-argb i) -> argb
	;the colour of the driver in place i of a new population, a car's
	(elem-get +livery_argbs (% i (length +livery_argbs))))

(defun train-keep (state)
	; (train-keep state)
	;the drivers kept, (step round next drivers history), each driver (id
	;hp description kind params learnt gain argb), best first, argb its
	;colour, the history each
	;round's (round step ((id gain) ...))
	(tree-save (file-stream *train_drivers* +file_open_write) state))

(defun train-start ()
	; (train-start) -> (step round next cands learnt gains argbs history)
	;the drivers kept, or new ones of the candidates
	(defq kept (if (defq f (file-stream *train_drivers*)) (tree-load f)))
	(cond
		((and (list? kept) (= (length kept) 5))
			(bind '(step round next drivers history) kept)
			(list step round next
				(map (lambda ((id hp & & params &ignore)) (driver-make hp params id)) drivers)
				(map (lambda ((& & & & & learnt &ignore)) learnt) drivers)
				(map (lambda ((& & & & & & gain &ignore)) gain) drivers)
				(map (lambda (driver) (if (> (length driver) 7) (elem-get driver 7) (train-argb (!)))) drivers)
				history))
		(:t (list 0 0 (length *train_candidates*)
				(map (lambda (hp) (driver-make hp :nil (!))) *train_candidates*)
				(map (lambda (&ignore) 0) *train_candidates*)
				(map (lambda (&ignore) 0) *train_candidates*)
				(map (lambda (&ignore) (train-argb (!))) *train_candidates*)
				(list)))))

(defun train-field (live cands argbs)
	; (train-field live cands argbs)
	;the race watched told the drivers to race from its next race on
	(mail-send live (watch-text (list :field (map (lambda ((& model params id) argb)
			(list id (nn-description model) (nn-kind model) params argb)) cands argbs)))))

(defun train-main ()
	; (train-main)
	;the drivers trained, round after round, from those kept
	;watched from the first, a panel that joins now told all as it comes
	(setq *train_watch* (watch-open "Drive drivers"))
	(bind '(step round next cands learnt gains argbs history) (train-start))
	(watch-say *train_watch* (list :start "Drive drivers" (map (lambda ((hp model & id) argb n) (list hp (nn-description model) argb n id)) cands argbs learnt)
		;what its numbers are: the times of :step and :trial, the gains of
		;:measure, so many to a second, and which way is better
		'(:units "s" :scale 1000 :step :low :measure :high)))
	;the drivers race each other as they are watched, the run's watchers its too
	(defq live (open-child +train_live +kn_call_pin) reply (mail-mbox))
	(mail-send live reply)
	(watch-relay *train_watch* (mail-read reply))
	(mail-send live (elem-get *train_watch* 1))
	(train-field live cands argbs)
	(train-say "drivers " (length cands) ", from step " step ", round " round)
	;so many rounds more, or on and on
	(defq until (if *train_rounds* (+ round *train_rounds*)))
	(while (and (not *train_stop*) (or (not until) (< round until)))
		(times *train_steps*
			(train-heard)
			(unless *train_stop*
				(train-step cands step)
				(unless *train_stop*
					(setq step (inc step))
					(train-say "step " step))))
		(unless *train_stop*
			(setq gains (map (const n2i) (train-measure cands round))))
		;stopped, the round not kept, the drivers as at its start
		(unless *train_stop*
			(setq learnt (map (# (+ %0 *train_steps*)) learnt))
			(watch-say *train_watch* (list :measure step (map (lambda ((& & & id) gain) (list id gain)) cands gains)))
			(push history (list round step (map (lambda ((& & & id) gain) (list id gain)) cands gains)))
			;best first
			(defq order (sort (map (lambda (&ignore) (!)) cands)
					(lambda (a b) (if (> (elem-get gains a) (elem-get gains b)) -1 1))))
			(setq cands (map (# (elem-get cands %0)) order) learnt (map (# (elem-get learnt %0)) order)
				gains (map (# (elem-get gains %0)) order) argbs (map (# (elem-get argbs %0)) order))
			(each (lambda ((hp &ignore) gain) (train-say "driver " hp " home " (/ gain 1000) " s a race before the rule")) cands gains)
			(bind '(& best_model best_params best_id) (first cands))
			(watch-say *train_watch* (list :best best_id (nn-description best_model) best_params))
			;every driver's network, best first, for one that watches to look at
			(watch-say *train_watch* (list :nets (map (lambda ((& model params id)) (list id (nn-description model) (nn-kind model) params)) cands)))
			;the worst given up, the best copied in their place, moved a little,
			;each copy the colour of the one it takes the place of: only when
			;the best is clearly better, and the worst has had its chance
			(defq given_up (list))
			(times *train_replace*
				(defq k (- (length cands) 1 (!)) from (elem-get cands (!)))
				(when (and (> (- (elem-get gains (!)) (elem-get gains k)) +train_margin)
						(>= (elem-get learnt k) +train_young))
					(bind '(hp & params id) from)
					(watch-say *train_watch* (list :drop (elem-get (elem-get cands k) 3)))
					(defq copy (driver-make (hp-nudge hp (+ (* round 100) (!))) (cat params) next))
					(elem-set cands k copy)
					(elem-set learnt k (elem-get learnt (!)))
					(elem-set gains k 0)
					(push given_up k)
					(watch-say *train_watch* (list :join next (first copy) (nn-description (second copy)) id (elem-get argbs k)))
					(setq next (inc next))))
			;every so many rounds a driver new to the race, of one of the
			;candidates' shapes, in the worst place left that has had its
			;chance, so the search goes on looking
			(when (and (= (% round +train_fresh) (dec +train_fresh))
					(defq k (rsome (lambda (i) (and (not (find i given_up)) (>= (elem-get learnt i) +train_young) i))
						(map (lambda (&ignore) (!)) cands))))
				(defq hp (elem-get *train_candidates* (% round (length *train_candidates*)))
					fresh (driver-make hp :nil next))
				(watch-say *train_watch* (list :drop (elem-get (elem-get cands k) 3)))
				(elem-set cands k fresh)
				(elem-set learnt k 0)
				(elem-set gains k 0)
				(watch-say *train_watch* (list :join next (first fresh) (nn-description (second fresh)) -1 (elem-get argbs k)))
				(setq next (inc next)))
			(setq round (inc round))
			(train-keep (list step round next
				(map (lambda ((hp model params id) n gain argb) (list id hp (nn-description model) (nn-kind model) params n gain argb))
					cands learnt gains argbs)
				history))
			(train-field live cands argbs)))
	(watch-say *train_watch* (list :done))
	;the race watched told to go
	(mail-send live "")
	(train-say "done, the drivers kept in " *train_drivers*))

(train-main)
