(report-header "GPU: the ladders of detail, lib/gpu/detail.inc")

(import "lib/gpu/detail.inc")

;the rates of a second each fitted, and the GPU's rung after each. One
;ladder of the GPU's, none of the CPU's, its band 50 to 60, the middle 55:
;a step down at 10 under, a step up at 20 over, or 40, 80 after a step up
;that was soon stepped down from
(defun dt-fits (ladder rates)
	(map (lambda (rate) (. ladder :fit rate) (. (. ladder :gpu) :rung)) rates))

(defun dt-ladder (&optional rung)
	(Details 0 4 0 (ifn rung 0)))

(defun dt-same (n rate)
	;n seconds at rate
	(map! (lambda () rate) '() 0 n))

(defq dt_ladder (dt-ladder 2))
(assert-list-eq "the first two seconds are left alone, however slow"
	'(2 2) (dt-fits dt_ladder '(10 10)))
(assert-list-eq "then a second far under is a step down at once"
	'(3) (dt-fits dt_ladder '(40)))
(assert-list-eq "after a step two seconds are left alone"
	'(3 3) (dt-fits dt_ladder '(10 10)))

(setq dt_ladder (dt-ladder 2))
(dt-fits dt_ladder '(55 55))
(assert-list-eq "the middle of the band moves nothing"
	(dt-same 30 2) (dt-fits dt_ladder (dt-same 30 55)))
(assert-list-eq "a little under, a step down in time"
	'(2 2 2 2 3) (dt-fits dt_ladder '(53 53 53 53 53)))

(setq dt_ladder (dt-ladder 2))
(dt-fits dt_ladder '(60 60))
(assert-list-eq "four seconds at 60 a step up"
	'(2 2 2 1) (dt-fits dt_ladder '(60 60 60 60)))
(assert-list-eq "a step down soon after it, back to where it was"
	'(1 1 2) (dt-fits dt_ladder '(40 40 40)))
(dt-fits dt_ladder '(60 60))
(assert-list-eq "and the step up again takes twice as long"
	'(2 2 2 2 2 2 2 1) (dt-fits dt_ladder '(60 60 60 60 60 60 60 60)))

;two ladders, the CPU's taking the longer: slow, it is the CPU's that
;steps down; fast, the GPU's, the side with the most room, steps up
(setq dt_ladder (Details 4 4 1 1))
(defun dt-both (rate cpu gpu)
	(. dt_ladder :frame cpu gpu)
	(. dt_ladder :fit rate)
	(list (. (. dt_ladder :cpu) :rung) (. (. dt_ladder :gpu) :rung)))
(dt-both 55 10 1) (dt-both 55 10 1)
(assert-list-eq "slow, the side that takes the longer steps down"
	'(2 1) (dt-both 40 10 1))
(dt-both 55 10 1) (dt-both 55 10 1)
(dt-both 60 10 1) (dt-both 60 10 1) (dt-both 60 10 1)
(assert-list-eq "fast, the side with the most room steps up"
	'(2 0) (dt-both 60 10 1))
