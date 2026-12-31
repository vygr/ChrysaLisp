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
(assert-list-eq "room for as much as it holds, and no more" '(:t :t) (list
	(if (. tbu :room? 1000) :t)
	(not (. tbu :room? 1001))))

(. tbu :sweep (list (list tbu_a :nil) (list tbu_b '(0 2))) +tbu_near +tbu_far (# (push tbu_seen %0)))
(assert-list-eq "each told of before it is swept" '(0 1) tbu_seen)
(assert-list-eq "swept as asked, none over" (list +tbu_near +tbu_far 0) (get :asked tbu_b))
(assert-list-eq "what is loose counted, by level, what that may yet come to, what stands of the masses that are open, all or some" '(17 17 170 470) (list
	(get :loose tbu)
	(elem-get (get :levels tbu) +rung_storey)
	(get :could_be tbu)
	(get :standing tbu)))
(assert-list-eq "how many must go first" '(0 0 1 640) (map (# (. tbu :over %0)) '(0 360 361 1000)))

;more loose than may be: so many a sweep, of the one with the most
(setq tbu (Budget 10 1000 4))
(. tbu :sweep (list (list tbu_a :nil) (list tbu_b :nil)) +tbu_near +tbu_far)
(assert-list-eq "none of the one with fewer, so many of the one with most" '(5 8) (list
	(length (get :moving tbu_a))
	(length (get :moving tbu_b))))
(. tbu :sweep (list (list tbu_a :nil) (list tbu_b :nil)) +tbu_near +tbu_far)
(assert-eq "the rest the next, no more than are over" 10 (get :loose tbu))
(. tbu :sweep '() +tbu_near +tbu_far)
(assert-eq "none given, none counted" 0 (. tbu :busy))
