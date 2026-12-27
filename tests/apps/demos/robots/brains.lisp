;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; tests: apps/demos/robots/brains.inc, the brains of the game, those offered
; and the user's bench
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(report-header "Apps/Demos/Robots: the crew's brains")
(import "apps/demos/robots/brains.inc")

(defq rb_at "tests/scratch/robot_brains/" rb_game (cat rb_at "game/") rb_new (cat rb_at "new/") rb_bench (cat rb_at "bench/")
	rb_brain (lambda (n &rest notes) (cat (list :nn '(:a_net) :doubles (doubles (n2d n) +double_1)) notes))
	rb_files (lambda () (apply (const cat) (map (lambda (folder) (map (# (cat folder %0)) (filter (# (ends-with ".tre" %0)) (map (const first) (partition (split (pii-dirlist folder) ",") 2))))) (list rb_game rb_new rb_bench))))
	rb_clean (lambda () (each (const pii-remove) (rb_files)))
	;what is there of a list, whose and worth how much
	rb_said (lambda (kepts) (map (# (if %0 (list (elem-get %0 +kept_who) (elem-get %0 +kept_worth) (elem-get %0 +kept_from)))) kepts)))
(rb_clean)
;two of the crew have one in the game, one of them with no notes, and both are offered another
(brain-write (brain-file +crew_worker rb_game) (rb_brain 1))
(brain-write (brain-file +crew_hound rb_game) (rb_brain 2 10 50000 "me"))
(brain-write (brain-file +crew_worker rb_new) (rb_brain 3 20 60000 +brains_new_from))
(brain-write (brain-file +crew_hound rb_new) (rb_brain 4 20 40000 +brains_new_from))
(defq rb_now (brains-game rb_game) rb_had (brains-offered rb_now (brains-bench rb_bench) rb_new))
(assert-list-eq "what is in the game, one of each of the crew, and what is not known" (list +crew_size '(0 :nil :nil) (list +crew_hound 50000 "me") :nil)
	(list (length rb_now) (first (rb_said rb_now)) (elem-get (rb_said rb_now) +crew_hound) (elem-get rb_now +crew_crab)))
(assert-list-eq "what is offered" (list (list +crew_worker 60000 +brains_new_from) (list +crew_hound 40000 +brains_new_from)) (rb_said rb_had))
(assert-list-eq "the better are those worth more, or where that is not known" (list +crew_worker) (map (const first) (brains-better rb_now rb_had)))
;put in the game, the one that was there goes to the bench
(brain-use (first rb_had) rb_bench rb_game)
(setq rb_now (brains-game rb_game) rb_had (brains-offered rb_now (brains-bench rb_bench) rb_new))
(assert-list-eq "one used is in the game" (list +crew_worker 60000 +brains_new_from) (first (rb_said rb_now)))
(assert-list-eq "and is offered no more, the one it took the place of is" (list (list +crew_hound 40000 +brains_new_from) (list +crew_worker :nil :nil)) (rb_said rb_had))
(assert-list-eq "to the bit" (list +double_1 +double_1) (map (const identity) (elem-get (brain-read (elem-get (second rb_had) +kept_file)) +brain_params)))
;and back again
(brain-use (second rb_had) rb_bench rb_game)
(assert-list-eq "put back, the bench has the other and not it" (list '(0 :nil :nil) (list (list +crew_worker 60000 +brains_new_from))) (list (first (rb_said (brains-game rb_game))) (rb_said (brains-bench rb_bench))))
(assert-true "a copy of one is put on the bench" (brain-bench (elem-get (brains-game rb_game) +crew_hound) rb_bench))
(assert-eq "but the once" :nil (brain-bench (elem-get (brains-game rb_game) +crew_hound) rb_bench))
(assert-list-eq "the bench is by whose they are" (list +crew_worker +crew_hound) (map (const first) (brains-bench rb_bench)))
(times 10 (brain-write (cat rb_bench "hound " (str (+ 2 (!))) ".tre") (rb_brain (+ 20 (!)) 1 (!) "x")))
(assert-list-eq "and then as they came, the tenth after the ninth" '(50000 0 1 2 3 4 5 6 7 8 9) (rest (map (# (elem-get %0 +kept_worth)) (brains-bench rb_bench))))
;who is in the squad
(defq rb_all (map! (const !) '() 0 +crew_size))
(assert-list-eq "all of the crew are in the squad at first" rb_all (brains-fielded rb_bench))
(assert-true "one is taken out of it" (brain-field +crew_crab :nil rb_bench))
(assert-list-eq "and is not in it, and the others are" (filter (# (/= %0 +crew_crab)) rb_all) (brains-fielded rb_bench))
(assert-true "so the squad has no brain of its, though the game has" (progn
	(brain-field +crew_worker :nil rb_bench)
	(and (first (brains-game rb_game)) (not (first (brains-squad rb_bench rb_game))) (elem-get (brains-squad rb_bench rb_game) +crew_hound))))
(assert-true "and it is offered, to be put back" (progn
	(brain-bench (first (brains-game rb_game)) rb_bench)
	(some (# (= (first %0) +crew_worker)) (brains-offered (brains-squad rb_bench rb_game) (brains-bench rb_bench) rb_new))))
(brain-use (some (# (and (= (first %0) +crew_worker) %0)) (brains-bench rb_bench)) rb_bench rb_game)
(assert-true "one put in the game is in the squad" (find +crew_worker (brains-fielded rb_bench)))
(each (# (if (/= %0 +crew_hound) (brain-field %0 :nil rb_bench))) rb_all)
(assert-list-eq "the squad may be one" (list +crew_hound) (brains-fielded rb_bench))
(assert-eq "but not none" :nil (brain-field +crew_hound :nil rb_bench))
(assert-list-eq "so that one stays" (list +crew_hound) (brains-fielded rb_bench))
(save "not a brain" (cat rb_bench "crab 1.tre"))
(assert-eq "what is no brain is passed over" 12 (length (brains-bench rb_bench)))
(rb_clean)
(assert-true "none is left" (empty? (rb_files)))
