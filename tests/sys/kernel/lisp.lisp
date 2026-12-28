(report-header "System-id and kernel-stats: what they give and refuse")
(import "sys/kernel/struct.inc")

(assert-eq "the id of a system is as long as a node's" +node_id_size (length (system-id)))
(assert-eq "the same each time" (hex-encode (system-id)) (hex-encode (system-id)))
(assert-error "of something" (system-id 1) {(system-id) wrong_num_of_args})
(assert-true "each is a whole number, none below 0" (every (# (and (num? %0) (>= %0 0))) (kernel-stats)))
