;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a crowd of things, each ./jointed.inc's, stepped at once on the GPU,
; thousands of robots. One of each kind is made in a Jointed, and the crowd is
; so many of those, each on a range of the solids of its own. Where they start,
; what they stand on and what their motors are to do is written into its
; buffers, by the app's own kernels as a rule, laid out as
; ./jointed_rows.inc has them, and how they go is read there.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././gpu/kernel.inc")
(import "./jointed.inc")

;a crowd: its program, its kernel, the block of its inputs, its buffers, a
;+crowd_buf each, how many there are, and where in its design each kind is
(enums +crowd 0
	(enum program kernel block bufs many kinds))
(enums +crowd_buf 0
	(enum state middles near meets design aims solids grounds))

(defun crowd-make (worlds many solids dt steps &optional joints_least)
	; (crowd-make worlds many solids dt steps [joints_least]) -> :nil | crowd
	;so many of the things that are in some Jointeds, a kind in each, among
	;solids, a list as (. jointed :solids) has it, a step of dt seconds cut into
	;so many small ones. Which kind each is, is its +ground_row's design, a
	;number of +crowd_kinds, the first's if not said. There may be more solids
	;than in a Jointed, but no more of them in the range of one. The +aim_rows of
	;each thing are as many as the most joints of a kind, or as joints_least, for
	;a kernel that writes them so far apart whatever kinds there are. :nil with no
	;GPU, or one that does not build the solver in a while, a Pi 4's would be
	;most of an hour at it: the first time a machine is asked it is tried
	(if (> (length solids) +crowd_solids_most) (throw "A crowd, too many solids !" (length solids)))
	(defq most_of (lambda (field) (reduce (# (max %0 (length (get field %1)))) worlds 0)) kinds (nums) parts (most_of :places) joints (max (most_of :joints) (ifn joints_least 0))
		design (reduce (lambda (out world) (push kinds (length out)) (cat out (. world :design))) worlds (floats)) flat (stands-floats (map (const solid-stand) solids))
		program (shader-load "lib/physics/jointed.shader") kernel (shader-gpu-kernel-tried program))
	(when kernel
		(defq bufs (map (# (gpu-buffer (* +int_size %0))) (list (* many parts +state_row_size) (* many +middle_row_size) (* many (+ +near_row_size (* parts +beside_row_size)))
				(* many +meets_row_size) (length design) (* many joints +aim_row_size) (length flat) (* many +ground_row_size))))
		(gpu-write (elem-get bufs +crowd_buf_design) 0 design)
		(gpu-write (elem-get bufs +crowd_buf_solids) 0 flat)
		(list program kernel (shader-pack program (list (list 'parts parts) (list 'joints joints) (list 'steps steps)
				(list 'h (/ dt (n2d steps))) (list 'pull (get :pull (first worlds))))) bufs many kinds)))

(defun crowd-step (crowd)
	; (crowd-step crowd) -> ticket
	;all of them on by a step, given to the GPU and not waited for
	(enum-bind +crowd crowd program kernel block bufs many)
	(shader-gpu-dispatch program kernel block 0 many bufs))

(defun crowd-free (crowd)
	; (crowd-free crowd) -> :nil
	(gpu-kernel-free (elem-get crowd +crowd_kernel))
	(each (const gpu-buffer-free) (elem-get crowd +crowd_bufs)))
