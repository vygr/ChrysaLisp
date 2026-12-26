;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; reinforcement learning: a network that acts, learnt from what its acts
; earn, actor and critic in one
;
; An agent is a network, (nn-model), and what it learns with. Its outputs
; are its heads, in order, then one more, its value, what it expects to
; earn from where it is, the critic. A head (:gauss n) is n numbers, each
; drawn from a bell about its mean, the tanh of its output, its spread
; learnt with it, a log of a spread each number, not of the network; a
; head (:choice n) is one of n, the softmax of its outputs the chance of
; each. The last layer of the network is of no activation, :none, so its
; outputs are those the heads take.
;
; It acts, (rl-act), drawing each head's act as its chances have it, or
; its likeliest, (rl-best), as when it is not learning; is told what each
; act earned, (rl-keep); and that a run of acts has ended, (rl-end). It
; learns from all it has been told, (rl-learn), by PPO, Schulman et al.
; 2017: each act's advantage, how much more it earned than its value
; expected, by GAE, Schulman et al. 2016; then a few passes over the acts,
; in batches, each a step of Adam, lib/nn/adam.inc, down the clipped
; loss: acts that did better made likelier, those that did worse less,
; but none's chance moved far from what it was when acted, the value
; moved toward what was earned, and a little spread kept, its entropy, so
; it goes on trying things.
;
; Its numbers at random are of a seed, lib/math/random.inc, so an agent
; given the same seed acts the same on every node.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./model.inc")
(import "./adam.inc")
(import "././math/random.inc")

(defq
	;the discount of what is earned an act later, and GAE's lambda; how far
	;an act's chance may move in one learning; how much the value's error
	;and the entropy weigh against the acts'; passes over what was told,
	;acts a batch, and Adam's rate; a spread's log at the start, its least
	;and most
	+rl_gamma (str-to-double "0.996") +rl_lambda (str-to-double "0.95") +rl_clip (str-to-double "0.2")
	+rl_value +double_1/2 +rl_entropy (str-to-double "0.01")
	+rl_passes 4 +rl_batch 64 +rl_rate (str-to-double "0.0003")
	+rl_spread +double_-1/2 +rl_spread_least +double_-3 +rl_spread_most +double_0
	;half the log of 2 pi, of a bell's chance, and the least chance a log is
	;taken of
	+rl_half_log_2pi (* +double_1/2 (log +double_2pi)) +rl_least (str-to-double "1e-12"))

;an agent: its model, params, net and scratch, (nn-net) (nn-scratch); its
;gradients, (nn-zeros); its heads; the logs of its spreads; its Adam's
;state and that of its spreads, (adam-make); the state of its numbers at
;random; what it has been told since it last learnt, each act (obs action
;logp value earned) and each end of a run (value); each bell's noise as
;it last drew it, and how much of it is kept from act to act; and its
;rate of learning
(enums +rl 0
	(enum model params net scratch grads heads spreads adam adam_spreads seed told noise keep alpha))

(defun rl-heads-size (heads)
	; (rl-heads-size heads) -> count
	;how many outputs the heads take, the value not among them
	(reduce (lambda (n (& k)) (+ n k)) heads 0))

(defun rl-spreads-size (heads)
	; (rl-spreads-size heads) -> count
	;how many numbers its :gauss heads draw, a spread each
	(reduce (lambda (n (kind k)) (if (eql kind :gauss) (+ n k) n)) heads 0))

(defun rl-uniform (agent)
	; (rl-uniform agent) -> double
	;a number from 0 to 1 of the agent's seed, its state moved on
	(bind '(r s) (rnd-next (elem-get agent +rl_seed)))
	(elem-set agent +rl_seed s)
	r)

(defun rl-normal (agent)
	; (rl-normal agent) -> double
	;a number spread as a bell is, mean 0 and spread 1, Box and Muller's
	(* (sqrt (* +double_-2 (log (max (rl-uniform agent) +rnd_least)))) (cos (* +double_2pi (rl-uniform agent)))))

(defun rl-noise-fresh (agent)
	; (rl-noise-fresh agent) -> agent
	;each bell's noise drawn afresh, as a run starts
	(defq noise (elem-get agent +rl_noise))
	(each (lambda (&ignore) (elem-set noise (!) (rl-normal agent))) noise)
	agent)

(defun rl-agent (model params heads seed &optional spreads keep rate)
	; (rl-agent model params heads seed [spreads keep rate]) -> agent
	;an agent of a model of doubles and its params, its heads, ((:gauss n)
	;| (:choice n) ...), its numbers at random of the seed, the logs of its
	;spreads, else each +rl_spread, how much of a bell's noise is kept from
	;one act to the next, 0 to below 1, else none, so a try lasts a while,
	;its spread from act to act still its own, and its rate of learning,
	;else +rl_rate; the model's outputs the heads' and one, the value
	(if (/= (nn-outs model) (inc (rl-heads-size heads))) (throw "Outputs not the heads' and a value !" heads))
	(unless spreads (setq spreads (fill (doubles) (rl-spreads-size heads) +rl_spread)))
	(defq agent (list model params (nn-net model params) (nn-scratch model) (nn-zeros model) heads spreads
		(adam-make params) (adam-make spreads) seed (list) (fill (doubles) (length spreads) +double_0)
		(ifn keep +double_0) (ifn rate +rl_rate)))
	(rl-noise-fresh agent)
	agent)

(defun rl-chances (out at n)
	; (rl-chances out at n) -> doubles
	;the softmax of n outputs from at, the chance of each choice
	(defq ps (slice out at (+ at n)) top (reduce (const max) ps))
	(each (# (elem-set ps (!) (exp (- %0 top)))) ps)
	(nums-scale ps (recip (nums-sum ps)) ps))

(defun rl-act (agent obs)
	; (rl-act agent obs) -> (action logp value)
	;what the agent does seeing obs, doubles: each head's act drawn as its
	;chances have it, a :gauss head's numbers as doubles, a :choice head's
	;pick, the log of the chance of all of it, and its value. A bell's noise
	;is its last kept, keep of it, and fresh noise to make it up to a
	;spread of 1, so a bell is drawn as its chances have it every act, but
	;a try lasts
	(bind '(model & net scratch & heads spreads &ignore) agent)
	(defq out (nn-forward model net obs scratch) at 0 g 0 logp +double_0
		noise (elem-get agent +rl_noise) keep (elem-get agent +rl_keep)
		fresh (sqrt (- +double_1 (* keep keep))))
	(list (map (lambda ((kind n))
				(case kind
					(:gauss
						(defq xs (doubles))
						(times n
							(defq log_sd (elem-get spreads g)
								z (+ (* keep (elem-get noise g)) (* fresh (rl-normal agent))))
							(elem-set noise g z)
							(push xs (+ (tanh (elem-get out at)) (* (exp log_sd) z)))
							(setq logp (- logp (* +double_1/2 z z) log_sd +rl_half_log_2pi) at (inc at) g (inc g)))
						xs)
					(:choice
						(defq ps (rl-chances out at n) r (rl-uniform agent) pick (dec n))
						(some (# (if (< (setq r (- r %0)) +double_0) (setq pick (!)))) ps)
						(setq logp (+ logp (log (max (elem-get ps pick) +rl_least))) at (+ at n))
						pick)))
			heads)
		logp (elem-get out at)))

(defun rl-best (agent obs)
	; (rl-best agent obs) -> action
	;the agent's likeliest act seeing obs: each :gauss head's means, each
	;:choice head's likeliest
	(bind '(model & net scratch & heads &ignore) agent)
	(defq out (nn-forward model net obs scratch) at 0)
	(map (lambda ((kind n))
			(defq from at)
			(setq at (+ at n))
			(case kind
				(:gauss
					(defq means (slice out from at))
					(each (# (elem-set means (!) (tanh %0))) means)
					means)
				(:choice
					(defq pick from)
					(each! (# (if (> %0 (elem-get out pick)) (setq pick (!)))) (list out) from at)
					(- pick from))))
		heads))

(defun rl-keep (agent obs acted earned)
	; (rl-keep agent obs acted earned) -> agent
	;told what an act earned, acted as (rl-act) gave it, obs what it saw,
	;kept to learn from
	(bind '(action logp value) acted)
	(push (elem-get agent +rl_told) (list obs action logp value earned))
	agent)

(defun rl-end (agent value)
	; (rl-end agent value) -> agent
	;told a run of acts has ended, value what it would have earned on from
	;there: 0 if the run ended for good, its value there if it was cut short
	(push (elem-get agent +rl_told) (list value))
	(rl-noise-fresh agent)
	agent)

(defun rl-advantages (told)
	; (rl-advantages told) -> ((obs action logp advantage return) ...)
	;each act told and how much more it earned than its value expected,
	;GAE, and what it earned, the return, its value's target: from the last
	;back, each run from its end, a run not ended as one ended for good
	(defq out (list) next +double_0 gae +double_0)
	(each! (lambda (thing)
			(cond
				((= (length thing) 1) (setq next (first thing) gae +double_0))
				(:t (bind '(obs action logp value earned) thing)
					(setq gae (+ (- (+ earned (* +rl_gamma next)) value) (* +rl_gamma +rl_lambda gae)) next value)
					(push out (list obs action logp gae (+ gae value))))))
		(list told) (length told) 0)
	(reverse out))

(defun rl-sample-error (agent out action logp_was advantage return)
	; (rl-sample-error agent out action logp_was advantage return) -> (loss e spreads_e)
	;the loss of one act, the outputs out of what it saw, and how it grows
	;with each output, e, and with each spread's log, spreads_e: the act's
	;clipped part, less its chance's change if that is past +rl_clip the
	;way its advantage pushes; its value's error; less its entropy
	(bind '(& & & & & heads spreads &ignore) agent)
	(defq n (nn-outs (elem-get agent +rl_model)) e (fill (doubles) n +double_0)
		spreads_e (fill (doubles) (length spreads) +double_0) logp +double_0 entropy +double_0
		at 0 g 0)
	;its chance now, and each output's slope of its log, kept in e for now
	(each (lambda ((kind k) act)
			(case kind
				(:gauss
					(each (lambda (x)
							(defq mean (tanh (elem-get out at)) log_sd (elem-get spreads g)
								sd (exp log_sd) z (/ (- x mean) sd))
							(setq logp (- logp (* +double_1/2 z z) log_sd +rl_half_log_2pi)
								entropy (+ entropy log_sd +rl_half_log_2pi +double_1/2))
							(elem-set e at (* (/ z sd) (- +double_1 (* mean mean))))
							(elem-set spreads_e g (- (* z z) +double_1))
							(setq at (inc at) g (inc g)))
						act))
				(:choice
					(defq ps (rl-chances out at k) h +double_0)
					(each (# (setq h (- h (* %0 (log (max %0 +rl_least)))))) ps)
					(setq logp (+ logp (log (max (elem-get ps act) +rl_least))) entropy (+ entropy h))
					(each (lambda (p)
							(elem-set e (+ at (!)) (- (if (= (!) act) +double_1 +double_0) p)))
						ps)
					(setq at (+ at k)))))
		heads action)
	(defq ratio (exp (- logp logp_was)) gain (* ratio advantage)
		clipped (* (max (- +double_1 +rl_clip) (min (+ +double_1 +rl_clip) ratio)) advantage)
		;the slope of the loss by the log of the chance: none where clipped
		by (if (< clipped gain) +double_0 (neg gain))
		value (elem-get out at) off (- value return)
		loss (+ (neg (min gain clipped)) (* +rl_value +double_1/2 off off) (neg (* +rl_entropy entropy))))
	;the act's part, then the entropy's, by each output and spread
	(setq at 0 g 0)
	(each (lambda ((kind k))
			(case kind
				(:gauss
					(times k
						(elem-set e at (* by (elem-get e at)))
						(elem-set spreads_e g (- (* by (elem-get spreads_e g)) +rl_entropy))
						(setq at (inc at) g (inc g))))
				(:choice
					(defq ps (rl-chances out at k) h +double_0)
					(each (# (setq h (- h (* %0 (log (max %0 +rl_least)))))) ps)
					(each (lambda (p)
							(elem-set e (+ at (!)) (+ (* by (elem-get e (+ at (!))))
								(* +rl_entropy p (+ (log (max p +rl_least)) h)))))
						ps)
					(setq at (+ at k)))))
		heads)
	(elem-set e at (* +rl_value off))
	(list loss e spreads_e))

(defun rl-learn (agent)
	; (rl-learn agent) -> (loss acts)
	;what the agent was told learnt from, PPO, and forgotten: the acts'
	;advantages, (rl-advantages), each pass over them in an order of its
	;seed, a batch at a time, the batch's mean gradient a step of Adam; its
	;mean loss over all and how many acts, (0 0) if it was told of none
	(bind '(model params & scratch grads & spreads adam adam_spreads & told &ignore) agent)
	(defq samples (rl-advantages told) n (length samples) total +double_0 steps 0)
	(elem-set agent +rl_told (list))
	(cond
		((= n 0) (list +double_0 0))
		(:t ;the advantages of all of them as many spreads from their mean as they are
			(defq mean (/ (reduce (lambda (s (& & & a &ignore)) (+ s a)) samples +double_0) (n2d n))
				spread (sqrt (+ (/ (reduce (lambda (s (& & & a &ignore))
						(+ s (* (- a mean) (- a mean)))) samples +double_0) (n2d n)) +rl_least)))
			(each (# (elem-set %0 3 (/ (- (elem-get %0 3) mean) spread))) samples)
			(times +rl_passes
				(defq order (map! (const !) '() 0 n) picks (map! (# (rl-uniform agent)) '() 0 n))
				(setq order (sort order (lambda (a b) (if (< (elem-get picks a) (elem-get picks b)) -1 1))))
				(defq from 0)
				(while (< from n)
					(defq to (min n (+ from +rl_batch)) spreads_g (fill (doubles) (length spreads) +double_0)
						net (elem-get agent +rl_net))
					(nn-clear grads)
					(each! (lambda (i)
							(bind '(obs action logp advantage return) (elem-get samples i))
							(bind '(loss e spreads_e) (rl-sample-error agent (nn-forward model net obs scratch)
								action logp advantage return))
							(nn-backward-error model net grads obs scratch e)
							;an agent of choices alone has no spreads
							(if (nempty? spreads) (nums-add spreads_g spreads_e spreads_g))
							(setq total (+ total loss)))
						(list order) from to)
					(defq scale (recip (n2d (- to from))) flat (nn-flat grads))
					(adam-step params (nums-scale flat scale flat) adam (elem-get agent +rl_alpha))
					(when (nempty? spreads)
						(adam-step spreads (nums-scale spreads_g scale spreads_g) adam_spreads (elem-get agent +rl_alpha))
						(each (# (elem-set spreads (!) (max +rl_spread_least (min +rl_spread_most %0)))) spreads))
					(elem-set agent +rl_net (nn-net model params))
					(setq steps (inc steps) from to)))
			(list (/ total (n2d (* n +rl_passes))) n))))
