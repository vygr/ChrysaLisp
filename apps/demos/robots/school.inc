;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the school of Robots: thousands of ./plain.inc's robot at once on the GPU,
; each on a course of its own of many, that learn to go over them by what
; they earn, lib/nn/rl_gpu.inc. What each senses is ./robot_sense.shader's,
; what its motors do ./robot_drive.shader's, its body lib/physics/jointed.inc's.
;
; It begins with a trot, and what it learns is what to add to that. It earns a
; metre for a metre, a treat for each piece it clears, and loses by a fall.
; Its courses are its own: as (course-plan) lays them, but
; with every kind there is on them, from next to nothing up to as hard as they
; come, for no one learns to leap from a gap too wide to. It starts on any
; piece of them, so the hardest are as often met as the first.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed_gpu.inc")
(import "lib/nn/rl_gpu.inc")
(import "./mind.inc")

;a school: its learner, its crowd, the two kernels and their programs, its
;buffers, a +school_buf each, how many are in it, how many pieces there are
;up to the end of each level, what kind each is, and the piece each starts from
(enums +school 0
	(enum learner crowd sense drive sense_by drive_by bufs many levels kinds))
(enums +school_buf 0
	(enum pieces stand minds))
;what is said of a kind of piece by an exam: how many cleared it, fell and were
;stuck, each where its +exam is, and the mean seconds it took
(enums +marks 0
	(enum kind cleared fell stuck took))

;how many acts a run is
(defq +school_run 24)

;module
(env-push)

;how many steps of its body an act is, how long each is and how many small ones;
;how many levels of courses there are, how hard the hardest is and how much
;easier the first than a course's own easiest; how much of what it is made as a
;new network's last layer is, so its first acts are next to nothing; how many
;batches a run is learnt in, and how many times over; and what an act a step
;later counts for, and how much it is to go on trying things
(defq +school_halves 2 +school_half (/ +robot_dt (n2d +school_halves)) +school_steps 16
	+school_tiers 8 +school_hard (n2d 1.25) +school_easy +double_1/4 +school_timid (n2f 0.02)
	+school_batches 6 +school_passes 4 +school_gamma (n2d 0.985) +school_entropy (n2d 0.002))

(defun school-plan (name level)
	; (school-plan name level) -> (piece ...)
	;a course whose every piece, but its gates, corners and climbs, is of any
	;kind past the flat, and as hard as its level of so many, or a little more
	(defq state (rnd-name-seed (cat name (str level))) pick (lambda () (bind '(r s) (rnd-next state)) (setq state s) r))
	(map (lambda (piece)
			(defq piece (cat piece) kind (first piece))
			(if (>= kind +kind_flat) (elem-set piece +piece_kind (+ +kind_ramp (n2i (* (pick) (const (n2d (- +kind_size +kind_ramp))))))))
			;easier than a course's own easiest, a gap of no width
			(elem-set piece +piece_hard (- (* (+ (n2d level) (pick)) (const (/ +school_hard (n2d +school_tiers)))) +school_easy))
			piece) (course-plan name 1)))

(defun floats-put (vals)
	; (floats-put vals) -> buffer
	(defq fs (nums-convert vals (floats)) b (gpu-buffer (* +int_size (length fs))))
	(gpu-write b 0 fs)
	b)
;module

(defun school-make (many names &optional params spreads)
	; (school-make many names [params spreads]) -> :nil | school
	;so many robots, on the courses of so many names, one of each level each,
	;the easier first; its network's numbers, and the logs of its spreads, new
	;ones if not said, whose acts are at first of nothing. :nil with no GPU
	(when (> (gpu-format) 0)
		(defq solids (list) rows (doubles) levels (nums) kinds (nums) model (robot-model))
		(times +school_tiers
			(defq level (!))
			(times names
				(defq plan (school-plan (cat "school " (str (!)) " ") level))
				(bind '(more own) (pieces-rows plan (length kinds) (length solids)))
				(each (# (push kinds (first %0))) plan)
				(setq rows (cat rows more) solids (cat solids own)))
			(push levels (length kinds)))
		(unless params
			(setq params (nn-init model))
			;its last layer's so small that its acts are nothing much
			(bind '(& ins outs & & at &ignore) (last (nn-layers model)))
			(for at (+ at (* ins outs)) (elem-set params (!) (* (elem-get params (!)) +school_timid))))
		(defq world (Jointed) robot (plain-make world (doubles +double_0 +double_0 +double_0) (quat-unity))
			sense (shader-load "apps/demos/robots/robot_sense.shader") drive (shader-load "apps/demos/robots/robot_drive.shader"))
		(list (rl-gpu model params many +school_run (/ (* many +school_run) +school_batches) (ifn spreads (fill (cap +act_size (doubles)) +act_size +double_-1)))
			(crowd-make world many solids +school_half +school_steps)
			(shader-gpu-kernel sense) (shader-gpu-kernel drive) sense drive
			(list (floats-put rows) (floats-put (apply (const cat) (get :places world))) (floats-put (fill (cap (* many +keep_size) (floats)) (* many +keep_size) +float_0)))
			many levels kinds)))

(defun school-sense (school how step seed from to &optional exam)
	; (school-sense school how step seed from to [exam]) -> ticket
	;what each senses at a step of a run, a +how, those put on their feet on a
	;piece from from up to to
	(enum-bind +school school learner crowd sense drive sense_by drive_by bufs many)
	(bind '(state middles near & & & solids grounds) (elem-get crowd +crowd_bufs))
	(defq was (if (= how +how_pay) (dec step) step))
	(shader-gpu-dispatch sense_by sense (shader-pack sense_by (list (list 'told_from (rl-gpu-done learner was)) (list 'told_row (rl-gpu-row learner)) (list 'obs_from (rl-gpu-seen learner step))
				(list 'paid_from (rl-gpu-paid learner was)) (list 'how how) (list 'exam (if exam 1 0)) (list 'seed seed) (list 'piece_from from) (list 'piece_to to) (list 'dt +robot_dt))) 0 many
		(list state middles near grounds solids (elem-get bufs +school_buf_pieces) (elem-get bufs +school_buf_stand) (elem-get bufs +school_buf_minds)
			(rl-gpu-buf learner +rl_buf_told) (rl-gpu-buf learner +rl_buf_obs) (rl-gpu-buf learner +rl_buf_earned))))

(defun school-act (school step seed from to &optional best exam)
	; (school-act school step seed from to [best exam])
	;an act of each, and what it earned by it and senses then
	(enum-bind +school school learner crowd sense drive sense_by drive_by bufs many)
	(defq tickets (rl-gpu-act learner step seed best) block (shader-pack drive_by (list (list 'told_from (rl-gpu-done learner step)) (list 'told_row (rl-gpu-row learner)) (list 'dt +school_half))))
	(times +school_halves
		(push tickets (shader-gpu-dispatch drive_by drive block 0 many (list (rl-gpu-buf learner +rl_buf_told) (elem-get bufs +school_buf_minds) (elem-get (elem-get crowd +crowd_bufs) +crowd_buf_aims))))
		(push tickets (crowd-step crowd)))
	(push tickets (school-sense school +how_pay (inc step) seed from to exam))
	(rl-gpu-wait tickets))

(defun school-minds (school)
	; (school-minds school) -> (doubles ...)
	;what each keeps, a +keep
	(defq n (* (elem-get school +school_many) +keep_size))
	(partition (nums-convert (gpu-read (elem-get (elem-get school +school_bufs) +school_buf_minds) 0 (fill (cap n (floats)) n +float_0)) (doubles)) +keep_size))

(defun school-turn (school turn rate to)
	; (school-turn school turn rate to) -> (loss moved earned value)
	;a run of them all on the pieces up to to, and what is learnt from it; the
	;first starts them
	(defq learner (first school) seed (* turn (inc +school_run)))
	(rl-gpu-wait (list (school-sense school (if (= turn 0) +how_start +how_look) 0 seed 0 to)))
	(times +school_run (school-act school (!) (+ seed (!) 1) 0 to))
	(rl-gpu-learn learner turn rate +school_passes +school_gamma :nil +school_entropy))

(defun school-exam (school from to seconds)
	; (school-exam school from to seconds) -> (marks ...)
	;each piece from from up to to tried by as many of them as there are to
	;each, by the likeliest acts, no chance in it, for so long: a +marks of
	;each kind
	(enum-bind +school school learner crowd sense drive sense_by drive_by bufs many levels kinds)
	(defq out (map! (# (list (!) 0 0 0 +double_0)) '() 0 +kind_size))
	(rl-gpu-wait (list (school-sense school +how_start 0 0 from to :t)))
	(times (n2i (/ (n2d seconds) +robot_dt))
		(if (= (% (!) +school_run) 0) (rl-gpu-wait (list (school-sense school +how_look 0 0 from to :t))))
		(school-act school (% (!) +school_run) (!) from to :t :t))
	(each (lambda (mind)
			(defq piece (+ from (% (!) (- to from))) row (elem-get out (elem-get kinds piece)) went (n2i (elem-get mind +keep_exam)))
			(when (/= went +exam_none)
				(elem-set row went (inc (elem-get row went)))
				(if (= went +exam_cleared) (elem-set row +marks_took (+ (elem-get row +marks_took) (elem-get mind +keep_took))))))
		(school-minds school))
	(each (# (elem-set %0 +marks_took (/ (elem-get %0 +marks_took) (n2d (max 1 (elem-get %0 +marks_cleared)))))) out)
	out)

(defun school-free (school)
	; (school-free school) -> :nil
	(rl-gpu-free (elem-get school +school_learner))
	(crowd-free (elem-get school +school_crowd))
	(gpu-kernel-free (elem-get school +school_sense))
	(gpu-kernel-free (elem-get school +school_drive))
	(each (const gpu-buffer-free) (elem-get school +school_bufs)))

;module
(export-symbols '(school-make school-sense school-act school-minds school-turn school-exam school-free))
(env-pop)
