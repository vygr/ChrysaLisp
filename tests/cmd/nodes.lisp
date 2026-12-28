(report-header "nodes: what it says of the nodes, and what it will not start or stop")
(import "lib/task/pipe.inc")

(defun nd-lines (cmdline)
	;what a command line says, its lines
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(filter (const nempty?) (split (join out "") "\n")))

;no node is started here: tests/solo/ has those that change the network
(defq nd_ids (filter (# (not (starts-with "network " %0))) (nd-lines "nodes")))
(assert-true "a line a node, each its id" (and (nempty? nd_ids)
	(every (# (and (= (length %0) (length (hex-encode (task-nodeid)))) (eql (hex-encode (hex-decode %0)) %0))) nd_ids)))
(assert-eq "and no node twice" (length nd_ids) (length (unique (sort (cat nd_ids) (const cmp)))))

(defq nd_info (map (# (split %0 " ")) (nd-lines "nodes -i")))
(assert-list-eq "-i: of what it says" '("pid:" "cpus:" "memory:" "nodes:") (map (const first) nd_info))
(assert-true "and each is some number of them" (every (# (> (str-to-num (second %0)) 0)) nd_info))

(test-cases
	(nd-lines "nodes -s blob") '("A shape is full, ring, star, tree, mesh or cube, not blob")
	;a name is of four, so this is of none
	(nd-lines "nodes -x no_such_network") '("no network is named no_such_network"))
