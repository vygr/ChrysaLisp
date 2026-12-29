(report-header "Node ids: one is another of the same 16 bytes")

(defq nd_a (system-id) nd_b (system-id))
(assert-list-eq "it is a str by its class" '(:seq :str :nodeid) (type-of nd_a))
(assert-true "one made again is the same" (eql nd_a nd_b))
(assert-eq "and has the same hash, so it is found by it" (hash nd_a) (hash nd_b))
(assert-eq "it is found in a list" 1 (find nd_b (list 1 nd_a)))
(assert-eq "its bytes are what (hex-encode) has of it" (cat nd_a) (hex-decode (hex-encode nd_b)))
;a str of the same bytes is no node id, whichever is asked, as any other str
;by its class; nor is what is too short to have one
(defq nd_str (cat nd_a))
(assert-list-eq "nor is a str of its bytes it, either way" '(:nil :nil) (list (eql nd_a nd_str) (eql nd_str nd_a)))
(assert-list-eq "nor found as it" '(:nil :nil) (list (find nd_a (list nd_str)) (find nd_str (list nd_a))))
(assert-true "nor is a num, a short str, a list or a symbol" (notany (# (eql nd_a %0)) (list 0 "" "abc" (list) :nil (mail-mbox))))
(assert-list-eq "the nodes of its machine are asked for by either"
	(map (const hex-encode) (lisp-nodes nd_str)) (map (const hex-encode) (lisp-nodes nd_a)))
(assert-true "this one among them" (find (cat "" (task-nodeid)) (map (# (cat "" %0)) (lisp-nodes nd_a))))
