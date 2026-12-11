;the links between the nodes of a session: a mail's round trip to another
;node, a megabyte there and back, and how long a system wide name, as a
;service declares, takes to be heard by every other node. On one node there
;is nothing to time. A baseline to hold the links to, after a change to them
;or to the host they run on
(defq bl_me (task-nodeid) bl_others (filter (# (nql %0 bl_me)) (lisp-nodes)) bl_mine (mail-mbox))
(cond
	((empty? bl_others) (print "bench_links: one node, nothing to time"))
	(:t (defq bl_echo (open-remote "tests/bench/link_echo.lisp" (first bl_others) +kn_call_pin)
			bl_small (cat bl_mine "x") bl_rounds 1000 bl_big (cat bl_mine (pad "" 1048576 "x")) bl_bigs 20)
		(mail-send bl_echo bl_small)
		(mail-read bl_mine)
		(bench "a mail's round trip to another node" bl_rounds
			(times bl_rounds (mail-send bl_echo bl_small) (mail-read bl_mine)))
		(bench "1 MB there and back, a byte" (* 2 bl_bigs 1048576)
			(times bl_bigs (mail-send bl_echo bl_big) (mail-read bl_mine)))
		;a name, the time till the last other node has heard of it, its
		;probes started and waiting before it is declared; the best of the
		;runs, as (bench) keeps
		(defq bl_best +max_int)
		(times *bench_runs*
			(defq bl_name (cat "@BenchLinks" (str (pii-time)))
				bl_probes (map (# (open-remote "tests/bench/link_probe.lisp" %0 +kn_call_pin)) bl_others))
			(each (# (mail-send %0 (cat bl_mine bl_name))) bl_probes)
			(times (length bl_probes) (mail-read bl_mine))
			(defq bl_t0 (pii-time) bl_entry (mail-declare (mail-mbox) bl_name "bench")
				bl_last (reduce (lambda (most &ignore) (max most (- (str-to-num (mail-read bl_mine)) bl_t0))) bl_probes 0))
			(setq bl_entry :nil bl_best (min bl_best bl_last)))
		(push *bench_results* (list "a name heard by every other node" (* bl_best 10000)))))
