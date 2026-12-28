;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the school of Robots: thousands of the crew, ./crew.inc, at once on the
; GPU, in squads, one of each kind in each, on courses of their own, that
; learn to go over them by what they earn, lib/nn/rl_gpu.inc, each kind a
; network of its own. What each senses is ./robot_sense.shader's, what its
; motors do ./robot_drive.shader's, who it meets ./robot_squad.shader's, its
; body lib/physics/jointed.inc's.
;
; It begins with a trot, and what it learns is what to add to that. It earns a
; metre for a metre, a treat for each piece it clears, and loses by a fall and by
; each mate it touches. Half of a squad go the other way over their course, so they
; meet as well as catch each other up. Its courses are its own: as (course-plan) lays them, but
; with every kind there is on them, from next to nothing up to as hard as they
; come, for no one learns to leap from a gap too wide to. It starts on any
; piece of them, or where a mate is, so the hardest are as often met as the
; first.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/physics/jointed_gpu.inc")
(import "lib/nn/rl_gpu.inc")
(import "./mind.inc")

;a school: the learner of each of its crew, its crowd, the three kernels and
;their programs, its buffers, a +school_buf each, which kinds its crew is of,
;the order they are in in each squad, how many squads, how many pieces there are
;up to the end of each level, and what kind each is; the same pieces are there again
;after all of those, turned round
(enums +school 0
	(enum learners crowd sense drive meet sense_by drive_by meet_by bufs crew squads levels pieces))
(enums +school_buf 0
	(enum pieces plans minds kinds designs))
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
;later counts for, how much it is to go on trying things, and
;the log of how far off its likeliest a new network's acts are, and one's on two
;feet, that is down in two seconds by as much as the others are
(defq +school_halves 2 +school_half (/ +robot_dt (n2d +school_halves)) +school_steps 16
	+school_tiers 8 +school_hard +double_1 +school_easy +double_1/4
	;those whose first size is more than a walker's own step, that begin at next to
	;nothing, and how many of the levels it takes them to be as hard as the rest
	+school_gentle `',(list +kind_stairs +kind_gap +kind_hurdles +kind_tunnel) +school_gentlest (n2d -0.85) +school_gentle_tiers +double_3
	+school_timid (n2f 0.02)
	+school_batches 6 +school_passes 4 +school_gamma (n2d 0.985) +school_entropy (n2d 0.002) +school_spread (n2d -1.7) +school_spread_two (n2d -3.2))

(defun school-plan (name level)
	; (school-plan name level) -> (piece ...)
	;a course whose every piece, but its gates, corners and climbs, is of any
	;kind past the flat, and as hard as its level of so many, or a little more
	(defq state (rnd-name-seed (cat name (str level))) pick (lambda () (bind '(r s) (rnd-next state)) (setq state s) r))
	(map (lambda (piece)
			(defq piece (cat piece) kind (first piece))
			(if (>= kind +kind_flat) (elem-set piece +piece_kind (+ +kind_ramp (n2i (* (pick) (const (n2d (- +kind_base +kind_ramp))))))))
			;easier than a course's own easiest, a gap of no width
			(defq tier (+ (n2d level) (pick)) hard (# (- (* %0 (const (/ +school_hard (n2d +school_tiers)))) +school_easy)))
			(elem-set piece +piece_hard (if (and (< tier +school_gentle_tiers) (find (first piece) +school_gentle))
				(+ +school_gentlest (* (/ tier +school_gentle_tiers) (- (hard +school_gentle_tiers) +school_gentlest))) (hard tier)))
			piece) (course-plan name 1)))

(defun floats-put (vals)
	; (floats-put vals) -> buffer
	(defq fs (nums-convert vals (floats)) b (gpu-buffer (* +int_size (length fs))))
	(gpu-write b 0 fs)
	b)

(defun ints-put (vals)
	; (ints-put vals) -> buffer
	(defq b (gpu-buffer (* +int_size (length vals))))
	(gpu-write b 0 (apply (const cat) (map (# (char %0 +int_size)) vals)))
	b)

(defun school-net (model)
	; (school-net model) -> params
	;a new one, its last layer's so small that its acts are nothing much
	(defq params (nn-init model))
	(bind '(& ins outs & & at &ignore) (last (nn-layers model)))
	(for at (+ at (* ins outs)) (elem-set params (!) (* (elem-get params (!)) +school_timid)))
	params)

(defun school-learner (squads kind net)
	; (school-learner squads kind net) -> rlg
	;of so many robots of a kind, of a (params spreads), or new
	(bind '(params spreads) (ifn net '(:nil :nil)))
	(defq model (robot-model))
	(rl-gpu model (ifn params (school-net model)) squads +school_run (/ (* squads +school_run) +school_batches)
		(ifn spreads (fill (cap +act_size (doubles)) +act_size (if (and (= (crew-legs kind) 2) (= (elem-get (crew-plan kind) +plan_roll) +double_0)) +school_spread_two +school_spread)))))
;module

(defun school-make (crew squads names &optional nets)
	; (school-make crew squads names [nets]) -> :nil | school
	;so many squads, one in each of every kind that crew, a list, has, on the
	;courses of so many names, one of each level each, the easier first; nets a
	;(params spreads) for each of the crew, the numbers of its network and the
	;logs of its spreads, or :nil for a new one, whose acts are at first of
	;nothing. :nil with no GPU, or one that can not build the solver
	(when (> (gpu-format) +gpu_code_none)
		(defq solids (list) rows (doubles) turned (doubles) levels (nums) kinds (nums) plans (list) many (* squads (length crew)))
		(if (> (length crew) +squad_most) (throw "A squad of more than there may be !" crew))
		(times +school_tiers
			(defq level (!))
			(times names
				(defq plan (school-plan (cat "school " (str (!)) " ") level))
				(bind '(more own) (pieces-rows plan (length kinds) (length solids)))
				(push plans (list plan (length kinds)))
				(each (# (push kinds (first %0))) plan)
				(setq rows (cat rows more) solids (cat solids own)))
			(push levels (length kinds)))
		;and each again as it is to one that goes over it the other way, by the same
		;solids, the first of them on the piece that was its last
		(each (lambda ((plan at))
				(bind '(more &ignore) (pieces-rows (course-turned plan) (+ (length kinds) at) 0 (const (lambda (&ignore) '()))))
				(times (length plan)
					(defq to (* (!) +tell_size) from (* (- (+ at (length plan)) (inc (!))) +tell_size))
					(each (# (elem-set more (+ to %0) (elem-get rows (+ from %0)))) (list +tell_solid_first +tell_solids)))
				(setq turned (cat turned more))) plans)
		(setq rows (cat rows turned))
		;each of the crew with each of it for a mate
		(defq worlds (list) meet (shader-load "apps/demos/robots/robot_squad.shader") sense (shader-load "apps/demos/robots/robot_sense.shader") drive (shader-load "apps/demos/robots/robot_drive.shader"))
		(each (lambda (kind)
				(each (lambda (mate)
						(defq world (Jointed))
						(robot-make world kind (doubles +double_0 +double_0 +double_0) (quat-unity))
						(robot-mate world)
						(push worlds (mate-as world mate))) crew)) crew)
		(when (defq crowd (crowd-make worlds many solids +school_half +school_steps +robot_joint_size))
			(list (map (const (lambda (kind net) (school-learner squads kind net))) crew (ifn nets (map (const (lambda (&ignore) :nil)) crew)))
				crowd (shader-gpu-kernel sense) (shader-gpu-kernel drive) (shader-gpu-kernel meet) sense drive meet
				(list (floats-put rows) (floats-put (apply (const cat) (map (const crew-plan) crew))) (floats-put (fill (cap (* many +keep_size) (floats)) (* many +keep_size) +float_0))
					(ints-put (map! (# (% (!) (length crew))) '() 0 many)) (ints-put (elem-get crowd +crowd_kinds)))
				crew squads levels kinds))))

(defun school-many (school)
	; (school-many school) -> count
	;how many robots there are in it
	(* (elem-get school +school_squads) (length (elem-get school +school_crew))))

(defun school-turned (school)
	; (school-turned school) -> num
	;how many pieces there are before those turned round
	(length (elem-get school +school_pieces)))

(defun school-meet (school seed exam)
	; (school-meet school seed exam) -> ticket
	;each given the nearest of its mates, none of them in an exam sat alone, a +sit
	(defq program (elem-get school +school_meet_by) crowd (elem-get (elem-get school +school_crowd) +crowd_bufs) crew (length (elem-get school +school_crew)))
	(enum-bind +school_buf (elem-get school +school_bufs) pieces plans minds kinds designs)
	(shader-gpu-dispatch program (elem-get school +school_meet) (shader-pack program (list (list 'squad (if (= exam +sit_alone) 1 crew)) (list 'kinds_many crew) (list 'seed seed) (list 'turned_from (school-turned school)))) 0 (school-many school)
		(list (elem-get crowd +crowd_buf_state) (elem-get crowd +crowd_buf_middles) pieces minds kinds designs (elem-get crowd +crowd_buf_grounds) plans)))

(defun school-sense (school how step seed from to exam)
	; (school-sense school how step seed from to exam) -> (ticket ...)
	;what each senses at a step of a run, a +how, those put on their feet on a
	;piece from from up to to, in an exam or none, a +sit
	(enum-bind +school school learners crowd sense drive meet sense_by drive_by meet_by bufs crew squads)
	(bind '(state middles near & & & solids grounds) (elem-get crowd +crowd_bufs))
	(enum-bind +school_buf bufs pieces plans minds)
	(defq was (if (= how +how_pay) (dec step) step))
	(map (lambda (learner)
			(shader-gpu-dispatch sense_by sense (shader-pack sense_by (list (list 'kind (!)) (list 'thing_from (!)) (list 'thing_step (length crew))
					(list 'told_from (rl-gpu-done learner was)) (list 'told_row (rl-gpu-row learner)) (list 'obs_from (rl-gpu-seen learner step))
					(list 'paid_from (rl-gpu-paid learner was)) (list 'how how) (list 'exam exam) (list 'turned_from (school-turned school)) (list 'seed seed) (list 'piece_from from) (list 'piece_to to) (list 'dt +robot_dt))) 0 squads
				(list state middles near grounds solids pieces plans minds (rl-gpu-buf learner +rl_buf_told) (rl-gpu-buf learner +rl_buf_obs) (rl-gpu-buf learner +rl_buf_earned))))
		learners))

(defun school-act (school step seed from to exam)
	; (school-act school step seed from to exam)
	;an act of each, its likeliest in an exam, a +sit, and what it earned by it and
	;senses then
	(enum-bind +school school learners crowd sense drive meet sense_by drive_by meet_by bufs crew squads)
	(enum-bind +school_buf bufs pieces plans minds)
	(defq tickets (apply (const cat) (map (# (rl-gpu-act %0 step (+ (* seed (length crew)) (!)) (/= exam +sit_none))) learners)) aims (elem-get (elem-get crowd +crowd_bufs) +crowd_buf_aims)
		blocks (map (lambda (learner)
			(shader-pack drive_by (list (list 'kind (!)) (list 'thing_from (!)) (list 'thing_step (length crew)) (list 'told_from (rl-gpu-done learner step)) (list 'told_row (rl-gpu-row learner)) (list 'dt +school_half)))) learners))
	(times +school_halves
		(each (lambda (learner block)
				(push tickets (shader-gpu-dispatch drive_by drive block 0 squads (list (rl-gpu-buf learner +rl_buf_told) minds aims plans)))) learners blocks)
		(push tickets (school-meet school seed exam))
		(push tickets (crowd-step crowd)))
	(push tickets (school-meet school seed exam))
	(rl-gpu-wait (cat tickets (school-sense school +how_pay (inc step) seed from to exam))))

(defun school-minds (school)
	; (school-minds school) -> ((doubles ...) ...)
	;what each keeps, a +keep, those of each of the crew
	(defq n (* (school-many school) +keep_size) crew (length (elem-get school +school_crew))
		all (partition (nums-convert (gpu-read (elem-get (elem-get school +school_bufs) +school_buf_minds) 0 (fill (cap n (floats)) n +float_0)) (doubles)) +keep_size) out (lists crew))
	(each (# (push (elem-get out (% (!) crew)) %0)) all)
	out)

(defun school-turn (school turn rates to)
	; (school-turn school turn rates to) -> ((loss moved earned value) ...)
	;a run of them all on the pieces up to to, and what each of the crew learns
	;from it, at a rate of its own; the first starts them
	(defq seed (* turn (inc +school_run)))
	(rl-gpu-wait (school-sense school (if (= turn 0) +how_start +how_look) 0 seed 0 to +sit_none))
	(times +school_run (school-act school (!) (+ seed (!) 1) 0 to +sit_none))
	(map (lambda (learner rate) (rl-gpu-learn learner (+ turn (!)) rate +school_passes +school_gamma :nil +school_entropy)) (elem-get school +school_learners) rates))

(defun school-exam (school from to seconds sit)
	; (school-exam school from to seconds sit) -> ((marks ...) ...)
	;the pieces from from up to to tried by as many of each of the crew as there
	;are to each, one each alone, or a course by all of a squad, half from each end
	;of it, so many pieces of it each, a +sit, by the likeliest acts, no chance in it,
	;for so long, one not done by then stuck: of each of the crew a +marks of each
	;kind of piece, that which it ended on
	(defq pieces (elem-get school +school_pieces))
	(rl-gpu-wait (school-sense school +how_start 0 0 from to sit))
	(times (n2i (/ (n2d seconds) +robot_dt))
		(if (= (% (!) +school_run) 0) (rl-gpu-wait (school-sense school +how_look 0 0 from to sit)))
		(school-act school (% (!) +school_run) (!) from to sit))
	(map (lambda (minds)
			(defq out (map! (# (list (!) 0 0 0 +double_0)) '() 0 +kind_size))
			(each (lambda (mind)
					(defq row (elem-get out (elem-get pieces (n2i (elem-get mind +keep_sat)))) went (n2i (elem-get mind +keep_exam)))
					(if (= went +exam_none) (setq went +exam_stuck))
					(elem-set row went (inc (elem-get row went)))
					(if (= went +exam_cleared) (elem-set row +marks_took (+ (elem-get row +marks_took) (elem-get mind +keep_took)))))
				minds)
			(each (# (elem-set %0 +marks_took (/ (elem-get %0 +marks_took) (n2d (max 1 (elem-get %0 +marks_cleared)))))) out)
			out) (school-minds school)))

(defun school-nets (school)
	; (school-nets school) -> ((params spreads) ...)
	;the network of each of the crew as it is
	(map (const rl-gpu-read) (elem-get school +school_learners)))

(defun school-again (school who net)
	; (school-again school who net) -> school
	;the learner of one of the crew, by its place in it, begun again from a
	;(params spreads), one that has come apart say
	(defq learners (elem-get school +school_learners))
	(rl-gpu-free (elem-get learners who))
	(elem-set learners who (school-learner (elem-get school +school_squads) (elem-get (elem-get school +school_crew) who) net))
	school)

(defun school-free (school)
	; (school-free school) -> :nil
	(each (const rl-gpu-free) (elem-get school +school_learners))
	(crowd-free (elem-get school +school_crowd))
	(each (# (gpu-kernel-free (elem-get school %0))) (list +school_sense +school_drive +school_meet))
	(each (const gpu-buffer-free) (elem-get school +school_bufs)))

;module
(export-symbols '(school-make school-many school-sense school-act school-minds school-turn school-exam school-nets school-again school-free))
(env-pop)
