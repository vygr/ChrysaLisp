(report-header "Pcb: a board's file read, its points made fixeds")
(import "apps/science/pcb/reader.inc")

;a net with a wire, two pads, one of a shape, and paths, and one with none
(defq pr_pcb (pcb-read (cat "((20 10 2)\n"
	"(7 0.127 0.3 0.1 ((0.5 0.1 (2.0 3.0 0.0) ())(0.0 0.1 (4.5 -1.25 1.0) ((-1.0 1.0)(1.0 1.0)(1.0 -1.0)))) (((2.0 3.0 0.0)(4.0 3.0 0.0)(4.5 -1.25 0.0))) (((2.0 3.0 0.0)(2.0 3.0 1.0))))\n"
	"(8 0.127 0.3 0.1 () ()))")))
(bind '(pr_size pr_net pr_bare) pr_pcb)
(bind '(pr_id pr_radius pr_via pr_gap pr_pads pr_wires pr_paths) pr_net)
(assert-list-eq "its size, and each net after it" '((20 10 2) 7 8) (list pr_size pr_id (first pr_bare)))
(assert-list-eq "what is a number is as it is written" '(0.127 0.3 0.1) (list pr_radius pr_via pr_gap))
(assert-list-eq "a pad's place is fixeds" (list (fixeds 2.0 3.0 0.0) (fixeds 4.5 -1.25 1.0)) (map (const third) pr_pads))
(assert-list-eq "its shape is points of fixeds, and one round has none"
	(list '() (list (fixeds -1.0 1.0) (fixeds 1.0 1.0) (fixeds 1.0 -1.0))) (map (# (elem-get %0 3)) pr_pads))
(assert-list-eq "so is each point of a wire" (list (list (fixeds 2.0 3.0 0.0) (fixeds 4.0 3.0 0.0) (fixeds 4.5 -1.25 0.0))) pr_wires)
(assert-list-eq "and of a path" (list (list (fixeds 2.0 3.0 0.0) (fixeds 2.0 3.0 1.0))) pr_paths)
(assert-true "and they are fixeds, not a list of them" (every (const fixeds?) (cat (map (const third) pr_pads) (first pr_wires) (first pr_paths))))
(assert-eq "a net with none is not given any" 6 (length pr_bare))
