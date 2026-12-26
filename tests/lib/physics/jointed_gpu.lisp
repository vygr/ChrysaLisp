;assures lib/physics/jointed_gpu
(report-header "Jointed: a crowd of things made alike, stepped on the GPU")

(import "lib/physics/jointed_gpu.inc")

;two boxes, a hinge between them, let fall on a floor, in a world of their own
(defq jg_floor (list (doubles +double_0 +double_-1 +double_0) (doubles +double_5 +double_1 +double_5) :nil) jg_dt (const (/ +double_1 (n2d 60))) jg_many 8
	jg_world (. (Jointed) :solids (list jg_floor)) jg_half (doubles +double_1/4 +double_1/4 +double_1/4)
	jg_a (. jg_world :part (doubles +double_0 +double_1 +double_0) jg_half +double_2) jg_b (. jg_world :part (doubles +double_1/2 +double_1 +double_0) jg_half +double_1))
(. jg_world :hinge jg_a jg_b (doubles +double_1/4 +double_1 +double_0) (doubles +double_0 +double_0 +double_1))

(assert-error "a crowd has so many solids at most" (crowd-make jg_world 1 (fill (cap (inc +crowd_solids_most) (list)) (inc +crowd_solids_most) jg_floor) jg_dt 16) {A crowd, too many solids !})
(cond
	((= (gpu-format) 0) (test-skip "a crowd on the GPU" "this node has no GPU"))
	(:t (defq jg_crowd (crowd-make jg_world jg_many (list jg_floor jg_floor) jg_dt 16) jg_bufs (elem-get jg_crowd +crowd_bufs) jg_row (* 2 +state_row_size)
			jg_zeros (# (fill (cap %0 (floats)) %0 +float_0)))
		(bind '(jg_state jg_middle) (. jg_world :state))
		(gpu-write (elem-get jg_bufs +crowd_buf_state) 0 (apply (const cat) (map! (# jg_state) '() 0 jg_many)))
		(gpu-write (elem-get jg_bufs +crowd_buf_middles) 0 (apply (const cat) (map! (# jg_middle) '() 0 jg_many)))
		(gpu-write (elem-get jg_bufs +crowd_buf_near) 0 (jg_zeros (* jg_many (+ +near_row_size (* 2 +beside_row_size)))))
		(gpu-write (elem-get jg_bufs +crowd_buf_aims) 0 (jg_zeros (* jg_many +aim_row_size)))
		;the odd ones have no solid under them, and fall on
		(gpu-write (elem-get jg_bufs +crowd_buf_grounds) 0 (apply (const cat) (map! (# (cat (char (% (!) 2) +int_size) (char (if (= (% (!) 2) 0) 1 0) +int_size))) '() 0 jg_many)))
		(times 40 (. jg_world :step jg_dt) (gpu-take (gpu-wait (crowd-step jg_crowd))))
		(defq jg_got (partition (nums-convert (gpu-read (first jg_bufs) 0 (jg_zeros (* jg_many jg_row))) (doubles)) jg_row)
			jg_high (map (# (+ (second %0) (elem-get %0 (inc +state_row_on)) (n2d (second jg_middle)))) jg_got))
		(assert-true "each does what the one on the CPU does" (every (# (or (odd? (!)) (< (abs (- %0 (second (. jg_world :place jg_a)))) (const (n2d 0.005))))) jg_high))
		(assert-true "and one with nothing under it falls on" (every (# (or (even? (!)) (< %0 +double_0))) jg_high))
		(crowd-free jg_crowd)))
