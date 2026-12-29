;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A network that chooses: of things, any number of them and in any order, each a row
; of numbers, which one, or none. All of them are seen before any is thought of.
;
; It is three small ones that are learnt as one. The first, the eye, is shown one row,
; and makes so many numbers of it. What it makes of all of them, added up, is the
; overview: three of a kind are three times one. The second, the judge, has what the
; eye made of one, and the overview, and says what that one is worth. The third says what
; is to be earned from there on, by the overview alone, and is only of use as it learns.
;
; It may have more than one choice to make of the same things, for each of which the
; judge has a number to say. A choice is one of them or none, each as likely as
; (exp worth) to the rest, none a worth of 0. So as it learns it tries what it thinks less
; of now and then, and when it does not learn the one worth most is it, and none if none is
; worth more than 0.
;
; It learns by PPO, as ./rl.inc does, whose numbers it goes by, or to do as another
; does. The Robots demo's robots choose whom to shoot at by one, and where to go.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./rl.inc")

;the parts of it: their models, and where the numbers of each are of all of them
(enums +chooser_part 0
	(enum eye judge value))
;what one is as it is run: the numbers of all of it, the models of its parts, and a net,
;a room to work in and the gradients for each
(enums +chooser 0
	(enum params models nets works grads))
;choices that were made at once, to be learnt from: the rows there were, a list, what
;was chosen for each, the number of a row, -1 none, or :nil if it was not to be
;chosen, the log of the chance of all of it, what was to be earned, and what was, and which
;might be chosen
(enums +choice 0
	(enum rows picks logp value earned may))

;module
(env-push)

;what of the overview each row adds to it, so that a dozen are not past what the judge
;can tell apart
(defq +chooser_view (n2d 0.2)
	;how much what is not certain is kept
	+chooser_entropy (n2d 0.01)
	;after how many choices it takes a step
	+chooser_batch 64
	;what one that may not be chosen is worth, no chance at all
	+chooser_never (n2d -100000))

(defun chooser-none (outs)
	; (chooser-none outs) -> (doubles ...)
	;no loss, of all the judge said
	(map (# (fill (cap (length %0) (doubles)) (length %0) +double_0)) outs))

(defun back-in (net work ins)
	; (back-in net work ins) -> doubles
	;how a loss grows with what a net was given, after (nn-backward-error)
	(defq out (fill (cap ins (doubles)) ins +double_0))
	(each (lambda (row e) (nums-add-scaled out row e out)) (first (first net)) (first (second work)))
	out)

(defun choice-chances (outs which may)
	; (choice-chances outs which may) -> doubles
	;the chance of none, and then of each, by what the judge said of it of one of the choices
	(defq ps (apply (const doubles) (cat (list +double_0) (if (list? may) (map (# (if %1 (elem-get %0 which) +chooser_never)) outs may) (map (# (elem-get %0 which)) outs)))) top (reduce (const max) ps))
	(each (# (elem-set ps (!) (exp (- %0 top)))) ps)
	(nums-scale ps (recip (nums-sum ps)) ps))
;module

(defun chooser-models (inputs choices &optional wide)
	; (chooser-models inputs choices [wide]) -> models
	;of rows of so many numbers, and so many choices of them, the eye making 32 numbers of
	;each, and the judge as many of that, if it is not said
	(defq wide (ifn wide 32))
	(list
		(nn-model `((:input ,inputs) (:dense ,wide :tanh) (:loss :mse)) :doubles)
		(nn-model `((:input ,(* 2 wide)) (:dense ,wide :tanh) (:dense ,choices :none) (:loss :mse)) :doubles)
		(nn-model `((:input ,wide) (:dense 1 :none) (:loss :mse)) :doubles)))

(defun chooser-params (models &optional lean)
	; (chooser-params models [lean]) -> doubles
	;the numbers of a new one, at random, the judge's last layer near 0, so any is as
	;likely, or each worth about lean: at -4 none is chosen as often as fifty others
	(defq parts (map (const nn-init) models) judge (elem-get parts +chooser_part_judge) last_layer (last (nn-layers (elem-get models +chooser_part_judge))))
	(each! (# (elem-set judge (!) (* %0 +double_1/10))) (list judge) (elem-get last_layer +nn_layer_weights) (length judge))
	(when lean
		(defq from (elem-get last_layer +nn_layer_biases))
		(times (elem-get last_layer +nn_layer_outs) (elem-set judge (+ from (!)) lean)))
	(apply (const cat) parts))

(defun chooser-net (models params)
	; (chooser-net models params) -> net
	(defq at 0 parts (map (lambda (model) (slice params at (setq at (+ at (nn-params model))))) models))
	(list params models (map (const nn-net) models parts) (map (const nn-scratch) models) (map (const nn-zeros) models)))

(defun chooser-outs (net rows)
	; (chooser-outs net rows) -> (outs value made view)
	;of each row what the judge says, a number for each choice, and what is to be
	;earned; and what the eye made of each, and the overview
	(bind '(params models nets works &ignore) net)
	(bind '(eye judge value) models)
	(defq wide (nn-ins value))
	(defq view (fill (cap wide (doubles)) wide +double_0)
		made (map (lambda (row) (cat (nn-forward eye (first nets) row (first works)))) rows))
	(each (# (nums-add-scaled view %0 +chooser_view view)) made)
	(list (map (# (cat (nn-forward judge (second nets) (cat %0 view) (second works)))) made)
		(first (nn-forward value (third nets) view (third works))) made view))

(defun chooser-choose (net rows may rnd)
	; (chooser-choose net rows may rnd) -> (choice outs)
	;choices made as it learns, by their chances, (rnd) a number from 0 to 1, and what the
	;judge says of each row. may is what may be chosen for each: :t any, a list of :t or :nil
	;for each row those, or :nil if that is no choice to make now
	(bind '(outs value &ignore) (chooser-outs net rows))
	(defq logp +double_0
		picks (map (lambda (may)
			(when may
				(defq r (rnd) ps (choice-chances outs (!) may) pick (dec (length ps)))
				(some (# (if (< (setq r (- r %0)) +double_0) (setq pick (!)))) ps)
				(setq logp (+ logp (log (max (elem-get ps pick) +rl_least))))
				(dec pick))) may))
	(list (list rows picks logp value +double_0 may) outs))

(defun chooser-back (net rows outs_e value_e made view)
	; (chooser-back net rows outs_e value_e made view)
	;a loss taken back through all of it, after (chooser-outs): how it grows with each
	;thing the judge said, and with what was to be earned, added to the gradients
	(bind '(params models nets works grads) net)
	(bind '(eye judge value) models)
	(defq wide (nn-ins value))
	(nn-forward value (third nets) view (third works))
	(nn-backward-error value (third nets) (third grads) view (third works) (doubles value_e))
	(defq view_e (back-in (third nets) (third works) wide)
		made_e (map (lambda (one e)
			(defq in (cat one view))
			(nn-forward judge (second nets) in (second works))
			(nn-backward-error judge (second nets) (second grads) in (second works) e)
			(defq in_e (back-in (second nets) (second works) (* 2 wide)))
			(nums-add view_e (slice in_e wide -1) view_e)
			(slice in_e 0 wide)) made outs_e))
	(each (lambda (row e)
			(nums-add-scaled e view_e +chooser_view e)
			(nn-forward eye (first nets) row (first works))
			(nn-backward-error eye (first nets) (first grads) row (first works) e)) rows made_e))

(defun chooser-copy-error (net rows picks &optional may)
	; (chooser-copy-error net rows picks [may]) -> loss
	;how unlikely a choice is, taken back: to learn to do as another does
	(bind '(outs value made view) (chooser-outs net rows))
	(defq loss +double_0 outs_e (chooser-none outs))
	(each (lambda (pick) (when pick
			(defq which (!) ps (choice-chances outs which (if may (elem-get may which) :t)))
			(setq loss (- loss (log (max (elem-get ps (inc pick)) +rl_least))))
			(each (# (elem-set %0 which (- (elem-get ps (inc (!))) (if (= (!) pick) +double_1 +double_0)))) outs_e))) picks)
	(chooser-back net rows outs_e +double_0 made view)
	loss)

(defun chooser-choice-error (net choice advantage return)
	; (chooser-choice-error net choice advantage return) -> loss
	;one choice taken back, (rl-sample-error) of any number of choices, by how much more it earned than
	;it was to, and what it did
	(bind '(rows picks logp_was & & may) choice)
	(bind '(outs value made view) (chooser-outs net rows))
	(defq all_ps (map (lambda (pick may) (if pick (choice-chances outs (!) may))) picks may)
		logp (reduce (const +) (map (lambda (ps pick) (if pick (log (max (elem-get ps (inc pick)) +rl_least)) +double_0)) all_ps picks) +double_0)
		ratio (exp (- logp logp_was)) gain (* ratio advantage) clipped (* (max (- +double_1 +rl_clip) (min (+ +double_1 +rl_clip) ratio)) advantage)
		by (if (< clipped gain) +double_0 (neg gain)) off (- value return) loss (+ (neg (min gain clipped)) (* +rl_value +double_1/2 off off))
		outs_e (chooser-none outs))
	(each (lambda (ps pick) (when pick
			(defq which (!) h (neg (reduce (# (+ %0 (* %1 (log (max %1 +rl_least))))) ps +double_0)))
			(setq loss (- loss (* +chooser_entropy h)))
			(each (lambda (e)
					(defq p (elem-get ps (inc (!))))
					(elem-set e which (+ (* by (- (if (= (!) pick) +double_1 +double_0) p)) (* +chooser_entropy p (+ (log (max p +rl_least)) h))))) outs_e))) all_ps picks)
	(chooser-back net rows outs_e (* +rl_value off) made view)
	loss)

(defun chooser-step (net adam rate many)
	; (chooser-step net adam rate many) -> net
	;a step of Adam down the gradients of so many choices, that are 0 again
	(bind '(params models & & grads) net)
	(defq flat (apply (const cat) (map (const nn-flat) grads)))
	(adam-step params (nums-scale flat (recip (n2d many)) flat) adam rate)
	(chooser-net models params))

(defun chooser-samples (runs later trace)
	; (chooser-samples runs later trace) -> ((choice advantage return) ...)
	;how much more each choice earned than it was to, as many spreads from their mean as
	;that is. A run is choices one after another, :nil an end, what comes after it no doing
	;of theirs; later is how much what is earned a choice later is worth now, and trace how
	;far on what was earned is laid to a choice, (rl-advantages)
	(defq out (list))
	(each (lambda (run)
			;one cut short goes on as it was to
			(defq next (if (last run) (elem-get (last run) +choice_value) +double_0) gae +double_0)
			(each! (lambda (choice)
					(cond
						((not choice) (setq next +double_0 gae +double_0))
						(:t (defq value (elem-get choice +choice_value))
							(setq gae (+ (- (+ (elem-get choice +choice_earned) (* later next)) value) (* later trace gae)) next value)
							(push out (list choice gae (+ gae value)))))) (list run) (length run) 0)) runs)
	(when (nempty? out)
		(defq many (n2d (length out)) mean (/ (reduce (# (+ %0 (second %1))) out +double_0) many)
			spread (sqrt (+ (/ (reduce (# (+ %0 (* (- (second %1) mean) (- (second %1) mean)))) out +double_0) many) +rl_least)))
		(each (# (elem-set %0 1 (/ (- (second %0) mean) spread))) out))
	out)

(defun chooser-learn (net runs rate passes &optional copy later trace)
	; (chooser-learn net runs rate passes [copy later trace]) -> (net loss many)
	;all that was chosen learnt from so many times over, in an order of chance; copy, to do
	;as was done, whatever came of it
	(defq samples (if copy (map (const list) (filter (const identity) (apply (const cat) runs))) (chooser-samples runs (ifn later +rl_gamma) (ifn trace +rl_lambda))) many (length samples) loss +double_0
		adam (adam-make (first net)))
	(times passes
		(defq by (map (lambda (sample) (list (rnd-unit) sample)) samples) order (map (const second) (sort by (# (if (< (first %0) (first %1)) -1 1)))))
		(each (lambda (batch)
				(task-slice)
				(each (lambda ((choice &optional advantage return))
						(setq loss (+ loss (if copy (chooser-copy-error net (first choice) (second choice) (elem-get choice +choice_may)) (chooser-choice-error net choice advantage return))))) batch)
				(setq net (chooser-step net adam rate (length batch))))
			(partition order +chooser_batch)))
	(list net (/ loss (n2d (max 1 (* many passes)))) many))

(defclass Choices (many) :nil
	; (Choices many) -> choices
	;what so many choose, one after another, and what each earns by it, as they are at it,
	;to be learnt from
	(def this :runs (map! (const list) '() 0 many) :earned (map! (const (lambda () +double_0)) '() 0 many))

	(defmethod :pay (which much)
		; (. choices :pay which much) -> choices
		;earned, or lost, by one of them
		(raise :earned)
		(elem-set earned which (+ much (elem-get earned which)))
		this)

	(defmethod :settle (which)
		; (. choices :settle which) -> run
		;what one has earned is laid to what it chose last, if it is not at an end
		(raise :runs :earned)
		(defq run (elem-get runs which))
		(if (nempty? run)
			(if (defq choice (last run)) (elem-set choice +choice_earned (+ (elem-get earned which) (elem-get choice +choice_earned)))))
		(elem-set earned which +double_0)
		run)

	(defmethod :add (which choice)
		; (. choices :add which choice) -> choices
		;one of them has chosen again
		(push (. this :settle which) choice)
		this)

	(defmethod :end (which)
		; (. choices :end which) -> choices
		;the end of one, that what it chooses next has no part in
		(defq run (. this :settle which))
		(if (nempty? run) (if (last run) (push run :nil)))
		this)

	(defmethod :told ()
		; (. choices :told) -> (run ...)
		;the runs of all that chose anything, for (chooser-learn)
		(filter (const nempty?) (map! (# (. this :settle (!))) '() 0 (length (get :runs this)))))
)

;module
(export-classes '(Choices))
(export-symbols '(chooser-models chooser-params chooser-net chooser-outs chooser-choose chooser-copy-error chooser-choice-error chooser-step chooser-samples chooser-learn))
(env-pop)
