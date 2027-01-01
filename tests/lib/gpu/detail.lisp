(report-header "GPU: the ladders of detail, lib/gpu/detail.inc")

(import "lib/gpu/detail.inc")

;the rates of a second each fitted, and the GPU's rung after each. One
;ladder of the GPU's, none of the CPU's, its band 45 to 60, the middle 52:
;a step down at 14 under, a step up at 28 over, or 56, 112 after a step up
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
	'(3) (dt-fits dt_ladder '(35)))
(assert-list-eq "after a step two seconds are left alone"
	'(3 3) (dt-fits dt_ladder '(10 10)))

(setq dt_ladder (dt-ladder 2))
(dt-fits dt_ladder '(52 52))
(assert-list-eq "the middle of the band moves nothing"
	(dt-same 30 2) (dt-fits dt_ladder (dt-same 30 52)))
(assert-list-eq "a little under, a step down in time"
	'(2 2 2 2 3) (dt-fits dt_ladder '(49 49 49 49 49)))

(setq dt_ladder (dt-ladder 2))
(dt-fits dt_ladder '(60 60))
(assert-list-eq "four seconds at 60 a step up"
	'(2 2 2 1) (dt-fits dt_ladder '(60 60 60 60)))
(assert-list-eq "a step down soon after it, back to where it was"
	'(1 1 2) (dt-fits dt_ladder '(35 35 35)))
(dt-fits dt_ladder '(60 60))
(assert-list-eq "and the step up again takes twice as long"
	'(2 2 2 2 2 2 1) (dt-fits dt_ladder '(60 60 60 60 60 60 60)))

;two ladders, the CPU's taking the longer: slow, it is the CPU's that
;steps down; fast, the GPU's, the side with the most room, steps up
(setq dt_ladder (Details 4 4 1 1))
(defun dt-both (rate cpu gpu)
	(. dt_ladder :frame cpu gpu)
	(. dt_ladder :fit rate)
	(list (. (. dt_ladder :cpu) :rung) (. (. dt_ladder :gpu) :rung)))
(dt-both 52 10 1) (dt-both 52 10 1)
(assert-list-eq "slow, the side that takes the longer steps down"
	'(2 1) (dt-both 35 10 1))
(dt-both 52 10 1) (dt-both 52 10 1)
(dt-both 60 10 1) (dt-both 60 10 1) (dt-both 60 10 1)
(assert-list-eq "fast, the side with the most room steps up"
	'(2 0) (dt-both 60 10 1))

;a machine a little short of 60, as an M4 at full detail is, keeps it;
;one at 50 steps down, but in time

;a ladder of the GPU's and none of the CPU's, each second told what each took
(defun dt-told (ladder rate cpu gpu n)
	(map! (lambda () (. ladder :frame cpu gpu) (. ladder :fit rate) (. (. ladder :gpu) :rung)) '() 0 n))
(assert-list-eq "slow with the CPU most of it, what the GPU does is let be"
	(dt-same 20 0) (dt-told (dt-ladder) 20 10 3 20))
(assert-list-eq "slow with the GPU half as long or more, it steps down"
	'(0 0 1) (dt-told (dt-ladder) 20 10 5 3))
(assert-list-eq "slow with the GPU next to none of it, it has back what it let go of"
	'(3 3 2 2 2 1 1 1 0 0 0) (dt-told (dt-ladder 3) 20 10 1 11))
(setq dt_ladder (dt-ladder 3))
(dt-told dt_ladder 20 10 1 3)
(assert-list-eq "and if that was too much for it, down again, and not up for a while"
	(cat '(2 2) (dt-same 20 3)) (cat (dt-told dt_ladder 20 10 20 3) (dt-told dt_ladder 20 10 1 19)))
(setq dt_ladder (Details 1 4 1 2))
(assert-list-eq "a CPU's ladder that has run out has the GPU's let be, however little it does"
	(dt-same 12 2) (dt-told dt_ladder 20 10 1 12))

;at 60 a GPU whose frames are waited for has no room, and what it does is let
;be; one second with no room, and the seconds that had it are to begin again
(assert-list-eq "fast, but the GPU with no room for more, no step up"
	(dt-same 30 2) (dt-told (dt-ladder 2) 60 1000 300000 30))
(assert-list-eq "with room, up as ever"
	'(2 2 2 2 2 1) (dt-told (dt-ladder 2) 60 1000 60000 6))
(setq dt_ladder (dt-ladder 2))
(assert-list-eq "room that comes and goes is none"
	(dt-same 30 2) (apply (const cat) (map! (lambda () (cat (dt-told dt_ladder 60 1000 60000 2) (dt-told dt_ladder 60 1000 300000 1))) '() 0 10)))
(assert-list-eq "slow, it steps down as ever"
	'(2 2 3) (dt-told (dt-ladder 2) 30 1000 900000 3))

;held, all of it, however slow that is, and then as it was
(setq dt_ladder (dt-ladder 3))
(assert-list-eq "at its best no rate moves it, and after it is on the rung it was" (list :t (dt-same 12 0) :nil 3 :t 3)
	(list (. dt_ladder :best :t) (dt-told dt_ladder 20 5 10 12) (. dt_ladder :best :t) (. (. dt_ladder :gpu) :kept)
		(. dt_ladder :best :nil) (. (. dt_ladder :gpu) :rung)))

;how far down each is, as a status line says it
(assert-list-eq "a ladder's status" '("" ", detail less 2/0" ", detail less 1/3")
	(list (. (Details 4 4) :status) (. (Details 4 4 2 0) :status) (. (Details 4 4 1 3) :status)))
