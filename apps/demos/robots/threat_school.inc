;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the school of the threat controller's network, ./threat_net.inc: a battle, whole,
; and seen by no one, (bout-played), and what was chosen in it told as runs to be learnt from, (threat-runs) and (threat-learn).
;
; A robot earns by what it takes off those it is against, more for the end of one,
; more again if that one had our core, and loses by what is taken off it. All of a
; side earn by a core brought home, and lose by one lost.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./bout.inc")

;module
(env-push)

;what a unit of harm to another earns, and one taken; the end of a robot, of one that
;has our core, and of a drone; one's own end; and a core brought home, by all of a side, little, for it is no doing of
;most of them
(defq +pay_harm (n2d 0.02) +pay_hurt (n2d -0.01) +pay_ends +double_1/2 +pay_stops (n2d 1.5) +pay_drone (n2d 0.05) +pay_end (n2d -0.25) +pay_goal (n2d 0.2)
	;for how many more looks, 0.4 of a second each, it keeps to a choice
	+looks_held 2
	;how much what is earned a choice later is worth now, and how far on what was earned is
	;laid to a choice
	+pay_later (n2d 0.93) +pay_trace (n2d 0.9))
;module

(defun threat-other (other)
	; (threat-other other) -> :nil | decide
	;whom the net is against: the numbers of another, :rule, or :nearest
	(cond
		((eql other :nearest) :nil)
		((eql other :rule) (threat-ruled (threat-rule +threat_weights)))
		((threat-played (chooser-net *threat_models* other)))))

(defun threat-runs (net name grade drones_many secs side other rule)
	; (threat-runs net name grade drones_many secs side other rule) -> (marks runs)
	;a bout played to learn by, (bout-played): what each robot of the net's side chose, a list, each a
	;+choice and what it earned, or :nil where it was done for. The net is both sides if
	;other is :self. If rule, a decide, it is that which plays, and picks are what it did
	(defq choices (Choices 64) *held* (map! (const (lambda () (list 0 :nil))) '() 0 64)
		decide (if rule (list (lambda ((judges by) which senses)
				(defq worths (judges by which senses) there (filter (const identity) senses))
				(when (nempty? there)
					(defq may (threat-may there))
					(. choices :add which (list there (map (lambda (worths may)
						(when may
							(defq best -1 most +double_0 at -1)
							(each (lambda (sense worth) (when sense (++ at) (and (elem-get may at) (> worth most) (setq best at most worth)))) senses worths)
							best)) worths may) +double_0 +double_0 +double_0 may)))
				worths) rule)
			(list (lambda (net which senses)
				;what it chose it keeps to for a few looks, so its gun is round to it and what
				;comes of it is known
				(bind '(looks worths) (elem-get *held* which))
				(cond
					((> looks 0) (elem-set *held* which (list (dec looks) worths)))
					((empty? (defq there (filter (const identity) senses))) (setq worths (rows-worths senses (const (lambda (&ignore) +double_0)))))
					(:t (bind '(choice outs) (threat-choose net there (const rnd-unit)))
						(defq picks (elem-get choice +choice_picks))
						(if (some (const identity) picks) (. choices :add which choice))
						;the one it chose and no other, and none by a gun that had no choice
						(setq worths (rows-worths senses (lambda (num weapon) (if (eql (elem-get picks weapon) num) +double_1 +double_0))))
						(elem-set *held* which (list +looks_held worths))))
				worths) net)))
	(defq marks (bout-played name grade drones_many secs side decide (if (eql other :self) decide (threat-other other)) (lambda (battle hits news)
		(defq runners (get :runners battle) cores (get :cores battle))
		(each (lambda ((by of harm ends))
				(when by
					(. choices :pay by (* harm (if of +pay_harm (const (* +double_1/2 +pay_harm)))))
					(if ends (. choices :pay by (cond ((not of) +pay_drone) ((eql of (second (elem-get cores (get :side (elem-get runners by))))) +pay_stops) (+pay_ends)))))
				(when of
					(. choices :pay of (* harm +pay_hurt))
					(when ends
						(. choices :pay of +pay_end)
						(. choices :end of)
						(elem-set *held* of (list 0 :nil))))) hits)
		(each (lambda ((what whose &ignore)) (if (= what +news_scored) (each (# (. choices :pay (!) (if (= (get :side %0) whose) +pay_goal (neg +pay_goal)))) runners))) news))))
	(list marks (. choices :told)))

(defun threat-learn (net runs rate passes copy)
	; (threat-learn net runs rate passes copy) -> (net loss many)
	;as (chooser-learn), what is earned later worth what it is here
	(chooser-learn net runs rate passes copy +pay_later +pay_trace))

;module
(export-symbols '(threat-other threat-runs threat-learn))
(env-pop)
