;assures lib/wreck/budget
(report-header "How much of a scene is broken up, one sweep of all its wrecks")

(import "lib/wreck/budget.inc")

;a wreck as the sweep has it, and no more: so many things loose, each a
;storey of ten parts, and masses of so many parts that stand
(defclass Tbu-wreck (n stand) :nil
	(def this :moving (map! (const !) '() 0 n) :stand stand :levels (wreck-levels) :could_be 0 :asked :nil)
	(defmethod :clear_far (near far over)
		(def this :asked (list near far over))
		(times over (pop (get :moving this)))
		(defq levels (wreck-levels) n (length (get :moving this)))
		(elem-set levels +rung_storey n)
		(def this :levels levels :could_be (* n 10))
		over)
	(defmethod :stood (&optional ds)
		(reduce (# (+ %0 (elem-get (get :stand this) %1))) (ifn ds (map (const !) (get :stand this))) 0)))

(defq +tbu_near (n2d 100) +tbu_far (n2d 400) tbu_a (Tbu-wreck 5 '(30 40)) tbu_b (Tbu-wreck 12 '(100 200 300)) tbu_seen (list)
	tbu (Budget 20 1000 4))
(assert-eq "nothing in it yet" 0 (. tbu :busy))
(assert-true "room for as much as it holds" (. tbu :room? 1000))
(assert-true "and no more" (not (. tbu :room? 1001)))

(. tbu :sweep (list (list tbu_a :nil) (list tbu_b '(0 2))) +tbu_near +tbu_far (# (push tbu_seen %0)))
(assert-list-eq "each told of before it is swept" '(0 1) tbu_seen)
(assert-list-eq "swept as asked, none over" (list +tbu_near +tbu_far 0) (get :asked tbu_b))
(assert-eq "what is loose counted" 17 (get :loose tbu))
(assert-eq "by level" 17 (elem-get (get :levels tbu) +rung_storey))
(assert-eq "what that may yet come to" 170 (get :could_be tbu))
(assert-eq "what stands of the masses that are open, all or some" 470 (get :standing tbu))
(assert-eq "all of that" 640 (. tbu :busy))
(assert-true "room for what is left of it" (. tbu :room? 360))
(assert-true "and no more than that" (not (. tbu :room? 361)))
(assert-list-eq "how many must go first" '(0 0 1 640) (map (# (. tbu :over %0)) '(0 360 361 1000)))

;more loose than may be: so many a sweep, of the one with the most
(setq tbu (Budget 10 1000 4))
(. tbu :sweep (list (list tbu_a :nil) (list tbu_b :nil)) +tbu_near +tbu_far)
(assert-eq "none of the one with fewer" 5 (length (get :moving tbu_a)))
(assert-eq "so many of the one with most" 8 (length (get :moving tbu_b)))
(. tbu :sweep (list (list tbu_a :nil) (list tbu_b :nil)) +tbu_near +tbu_far)
(assert-eq "the rest the next, no more than are over" 10 (get :loose tbu))
(. tbu :sweep '() +tbu_near +tbu_far)
(assert-eq "none given, none counted" 0 (. tbu :busy))
