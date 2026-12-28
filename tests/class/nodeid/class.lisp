(report-header "Node ids: one is another of the same 16 bytes")

(defq nd_a (system-id) nd_b (system-id))
(assert-list-eq "it is a str by its class" '(:seq :str :nodeid) (type-of nd_a))
(assert-true "one made again is the same" (eql nd_a nd_b))
(assert-eq "and has the same hash, so it is found by it" (hash nd_a) (hash nd_b))
(assert-eq "it is found in a list" 1 (find nd_b (list 1 nd_a)))
(assert-eq "its bytes are what (hex-encode) has of it" nd_a (hex-decode (hex-encode nd_b)))
