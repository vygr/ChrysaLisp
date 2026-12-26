;assures lib/physics/jointed_gpu
(report-header "Jointed: a crowd of things, stepped on the GPU")

(import "lib/physics/jointed_gpu.inc")

;two boxes, a hinge between them, let fall on a floor, in a world of their own
(defq jg_floor (list (doubles +double_0 +double_-1 +double_0) (doubles +double_5 +double_1 +double_5) :nil) jg_dt (const (/ +double_1 (n2d 60))) jg_many 8
	jg_world (. (Jointed) :solids (list jg_floor)) jg_half (doubles +double_1/4 +double_1/4 +double_1/4)
	jg_a (. jg_world :part (doubles +double_0 +double_1 +double_0) jg_half +double_2) jg_b (. jg_world :part (doubles +double_1/2 +double_1 +double_0) jg_half +double_1))
(. jg_world :hinge jg_a jg_b (doubles +double_1/4 +double_1 +double_0) (doubles +double_0 +double_0 +double_1))

;and one that is another kind, a box alone
(defq jg_other (. (Jointed) :solids (list jg_floor)) jg_c (. jg_other :part (doubles +double_1 +double_1/2 +double_0) jg_half +double_3))

(assert-error "a crowd has so many solids at most" (crowd-make (list jg_world) 1 (fill (cap (inc +crowd_solids_most) (list)) (inc +crowd_solids_most) jg_floor) jg_dt 16) {A crowd, too many solids !})
(cond
	((not (defq jg_crowd (crowd-make (list jg_world jg_other) jg_many (list jg_floor jg_floor) jg_dt 16)))
		(test-skip "a crowd on the GPU" "this node has no GPU that builds it"))
	(:t (defq jg_bufs (elem-get jg_crowd +crowd_bufs) jg_row (* 2 +state_row_size)
			jg_zeros (# (fill (cap %0 (floats)) %0 +float_0)) jg_states (map (# (first (. %0 :state))) (list jg_world jg_other)) jg_middles (map (# (second (. %0 :state))) (list jg_world jg_other))
			jg_ints (lambda (&rest vals) (apply (const cat) (map (# (char %0 +int_size)) vals))))
		;two of the one kind, then two of the other; the odd ones have no solid
		;under them, and fall on
		(defq jg_all (lambda (vals) (apply (const cat) (map! (# (elem-get vals (% (/ (!) 2) 2))) '() 0 jg_many))))
		(gpu-write (elem-get jg_bufs +crowd_buf_state) 0 (jg_all (list (first jg_states) (cat (second jg_states) (jg_zeros +state_row_size)))))
		(gpu-write (elem-get jg_bufs +crowd_buf_middles) 0 (jg_all jg_middles))
		(gpu-write (elem-get jg_bufs +crowd_buf_near) 0 (jg_zeros (* jg_many (+ +near_row_size (* 2 +beside_row_size)))))
		(gpu-write (elem-get jg_bufs +crowd_buf_aims) 0 (jg_zeros (* jg_many +aim_row_size)))
		(gpu-write (elem-get jg_bufs +crowd_buf_grounds) 0 (apply (const cat)
			(map! (# (jg_ints (% (!) 2) (if (even? (!)) 1 0) (elem-get (elem-get jg_crowd +crowd_kinds) (% (/ (!) 2) 2)))) '() 0 jg_many)))
		(times 40 (. jg_world :step jg_dt) (. jg_other :step jg_dt) (gpu-take (gpu-wait (crowd-step jg_crowd))))
		(defq jg_got (partition (nums-convert (gpu-read (first jg_bufs) 0 (jg_zeros (* jg_many jg_row))) (doubles)) jg_row)
			jg_high (map (# (+ (second %0) (elem-get %0 (inc +state_row_on)) (n2d (second (elem-get jg_middles (% (/ (!) 2) 2)))))) jg_got)
			jg_were (list (second (. jg_world :place jg_a)) (second (. jg_other :place jg_c))))
		(assert-true "each does what the one of its kind on the CPU does" (every (# (or (odd? (!)) (< (abs (- %0 (elem-get jg_were (% (/ (!) 2) 2)))) (const (n2d 0.005))))) jg_high))
		(assert-true "and one with nothing under it falls on" (every (# (or (even? (!)) (< %0 +double_0))) jg_high))
		(crowd-free jg_crowd)))
