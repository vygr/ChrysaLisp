;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the threat controller's network, ./threat.inc, a chooser, lib/nn/chooser.inc, of
; those a robot is against, a +rival each: one for its bolts, or none, and one for its
; missiles, of those they go as far as. There is no choice for a gun with no charge.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/nn/chooser.inc")
(import "./threat.inc")

;for bolts and for missiles
(defq *threat_models* (chooser-models +rival_size 2))

(defun rows-worths (senses worth_of)
	; (rows-worths senses worth_of) -> (worths worths)
	;of each of what is sensed, that may be :nil, by (worth_of num which), its number of
	;those that are there, for bolts, 0, and for missiles, 1
	(map (lambda (which) (defq at -1) (map (# (if %0 (worth_of (++ at) which) +double_0)) senses)) '(0 1)))

(defun threat-worths (net senses)
	; (threat-worths net senses) -> (worths worths)
	;as (. threats :judge) has them, of what is sensed, :nil of one that is not there
	(defq outs (first (chooser-outs net (filter (const identity) senses))))
	(rows-worths senses (# (elem-get (elem-get outs %0) %1))))

(defun threat-may (senses)
	; (threat-may senses) -> (may may)
	;which of those there are may be chosen for bolts, and which for missiles: those no
	;further off than they go, and :nil if there is none or no charge
	(map (lambda (mine near)
		(when (> (elem-get (first senses) mine) +double_0)
			(defq may (map (# (= (elem-get %0 near) +double_1)) senses))
			(if (some (const identity) may) may))) (list +rival_my_bolts +rival_my_missiles) (list +rival_bolts_on +rival_missiles_on)))

(defun threat-choose (net senses rnd)
	; (threat-choose net senses rnd) -> (choice outs)
	;as (chooser-choose), of what is there
	(chooser-choose net senses (threat-may senses) rnd))
