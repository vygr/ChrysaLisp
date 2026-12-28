(report-header "The GPU's table: its calls by number are the methods in their order")
(import "sys/gpu/struct.inc")

;no GPU is asked: the host's table is by the place of each, so one method
;put in the middle and not in the enum is another's call
(defq gt_names (map (# (second (split %0 "\t :")))
		(filter (# (and (starts-with "\t(dec-method" %0) (found? %0 ":virtual"))) (split (load "sys/gpu/class.inc") "\n"))))
(assert-eq "as many as there are methods" +gpu_size (length gt_names))
(assert-list-eq "each in its place" (map! (const !) '() 0 +gpu_size) (map (# (get (sym (cat "+gpu_" %0)))) gt_names))
;how a pair draws is above its cull, in the one byte
(assert-true "the ways of a pair are clear of the two bits of its cull, and of each other"
	(and (= 0 (logand 3 (logior +gpu_way_flat +gpu_way_seen +gpu_way_reversed)))
		(= 3 (bitcnt (logior +gpu_way_flat +gpu_way_seen +gpu_way_reversed)))
		(< (logior +gpu_way_flat +gpu_way_seen +gpu_way_reversed) 256)))
