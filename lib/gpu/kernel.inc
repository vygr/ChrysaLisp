;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, kernels on the GPU.
; A kernel made for the GPU the node has, MSL or SPIR-V as
; (gpu-format) says, and run over a range of indices. The CPU runs the
; same kernel with (shader-vp-kernel), lib/gpu/vp.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././text/searching.inc")
(import "./vp.inc")
(import "./msl.inc")
(import "./spirv.inc")
(import "./compute.inc")
(import "service/lock/app.inc")
(import "././files/cache.inc")

(defun sh-lanes? ()
	;has each thread of this node's GPU the two numbers of a matrix that (shader-msl-product) goes by, tried the once
	(unless (get '*sh_lanes* *root_env*)
		(defq size 64 kernel (gpu-kernel (msl-lanes-kernel) (list 0 1 0 +msl_product_threads 1 1)) out (gpu-buffer (* size +int_size))
			held (and kernel out (gpu-run kernel (list out) "" '(1 1 1))
				(every (# (= %0 (n2f (!)))) (gpu-read out 0 (fill (floats) size -1f)))))
		(if kernel (gpu-kernel-free kernel))
		(if out (gpu-buffer-free out))
		(def *root_env* '*sh_lanes* (if held :yes :no)))
	(eql (get '*sh_lanes* *root_env*) :yes))

(defun sh-matrices? (program)
	;is this a product, or runs of numbers, that this node's GPU has matrices and sums over 32 threads for: Apple's own have, those of other makers in a Mac have not
	(and (= (gpu-format) +gpu_code_msl) (eql (str (cpu)) "arm64") (shader-product program) (sh-lanes?)))

(defun sh-group-size (program)
	;how many threads of a kernel are a group, on this node's GPU
	(cond ((sh-matrices? program) (msl-product-threads program)) ((= (gpu-format) +gpu_code_msl) +sh_metal_threads) (+sh_kernel_threads)))

(defun shader-gpu-code (program)
	; (shader-gpu-code program) -> :nil | (code layout)
	;the kernel's code for this node's GPU, MSL or SPIR-V, and its layout
	;as (gpu-kernel) takes it, :nil if it has none
	(defq bufs (shader-buffers program) reads (length (filter (# (eql (third %0) :read)) bufs)) matrices (sh-matrices? program)
		layout (list reads (- (length bufs) reads) 1 (sh-group-size program) 1 1))
	(case (gpu-format)
		(+gpu_code_msl (list (cond ((not matrices) (shader-msl-kernel program)) ((sh-turns? (shader-product program)) (shader-msl-turns program)) ((shader-msl-product program))) layout))
		(+gpu_code_spirv (list (shader-spirv-kernel program) layout))))

(defun shader-gpu-kernel (program)
	; (shader-gpu-kernel program) -> :nil | kernel
	;the kernel for this node's GPU, :nil if it has none. It is built on
	;a thread of the host, (shader-gpu-run) waits for that
	(if (defq code (shader-gpu-code program)) (apply (const gpu-kernel) code)))

;where what each kernel tried is found out to be kept, of the machine, the
;bytes kept there, a kernel's four files 4 KB, and how long a trial of one
;is given, and another's trial of it is waited for, in us
(defq +sh_ways "cache/gpu_ways/" +sh_ways_kept (* 64 1024 1024) +sh_trial_budget (* 60 +second)
	+sh_trial_wait (+ +sh_trial_budget (* 10 +second)))

(defun shader-gpu-try (program)
	; (shader-gpu-try program) -> :nil | (text layout)
	;what this node's GPU builds the kernel of, (shader-gpu-code), if this
	;machine's GPU builds it in a while, else :nil. A GPU's
	;driver may take minutes and all the memory there is to build a big
	;kernel, the Pi 4's the reef's field, and the build of it in a node can
	;not be stopped. So the first time a machine meets a kernel it is built
	;in a process of its own, lib/gpu/kernel_trial.lisp, one node of the
	;machine at a time, under a lock, and that process is killed if it is
	;not done in +sh_trial_budget: what was found is kept, of the kernel's
	;code and the kind of GPU, cache/gpu_ways/, and every node of the
	;machine goes by it, so a kernel is run the one way on a machine. One
	;that was built is in the driver's own cache, and quick to build again
	(when (defq code (shader-gpu-code program))
		(bind '(text layout) code)
		(defq at (cat +sh_ways (str (gpu-format)) "_" (str (hash text))) way_file (cat at ".way"))
		(unless (pii-fstat way_file)
			(with-lock (at +lock_mode_write +sh_trial_wait)
				(unless (pii-fstat way_file)
					;the oldest let go of before a new one is tried, one in use
					;by another node then tried again by it
					(cache-trim +sh_ways +sh_ways_kept)
					(save text (cat at ".code"))
					(save (str layout) (cat at ".layout"))
					(defq built (cat at ".built") until (+ (pii-time) +sh_trial_budget))
					(pii-remove built)
					;the words of the form split by vertical tabs, as the args of a
					;process are split at its spaces, and on Windows at tabs as well,
					;(rack-fresh)
					(defq tab "\v"
						pid (pii-spawn (cat "-run (progn" tab "(def" tab "*root_env*" tab "'*env_node_solo*" tab ":t)"
							tab "(def" tab "*root_env*" tab "'*sh_trial*" tab "{" at "})"
							tab "(import" tab "{lib/gpu/kernel_trial.lisp}))")))
					(while (and (> pid 0) (pii-alive pid) (< (pii-time) until)) (task-sleep 100000))
					(and (> pid 0) (pii-alive pid) (pii-kill pid))
					(save (if (pii-fstat built) "gpu" "cpu") way_file))))
		(if (eql (load way_file) "gpu") code)))

(defun shader-gpu-kernel-tried (program)
	; (shader-gpu-kernel-tried program) -> :nil | kernel
	;the kernel for this node's GPU, if this machine's GPU builds it in a
	;while, (shader-gpu-try), else :nil, and it is run on the CPU,
	;(shader-run). An app with many of them may have them tried side by side
	;first, a (shader-gpu-try) each in tasks of their own
	(if (defq code (shader-gpu-try program)) (apply (const gpu-kernel) code)))

(defun shader-gpu-buffers (program bufs)
	; (shader-gpu-buffers program (buffer ...)) -> (buffer ...)
	;those a program is given, in the order its kernel has them, what it reads and then what it writes
	(defq names (map (const first) (shader-buffers program)))
	(map (lambda ((name &ignore)) (elem-get bufs (find name names))) (sh-buffer-order program)))

(defun shader-gpu-groups (program from to)
	; (shader-gpu-groups program from to) -> (x y z)
	;the groups of threads that are all of a range
	(defq size (if (sh-matrices? program) (* (third (shader-product program)) (elem-get (shader-product program) 3)) (sh-group-size program)))
	(list (/ (+ (- to from) (dec size)) size) 1 1))

(defun shader-gpu-batched (program kernel block from to bufs)
	; (shader-gpu-batched program kernel block from to (buffer ...)) -> str
	;the kernel over a range as one of a list for (gpu-batch), all as (shader-gpu-run) has it
	(gpu-batched kernel (shader-gpu-buffers program bufs) (shader-range program block from to) (shader-gpu-groups program from to)))

(defun shader-gpu-dispatch (program kernel block from to bufs)
	; (shader-gpu-dispatch program kernel block from to (buffer ...)) -> :nil | ticket
	;the kernel given to the GPU for each index from to to, not waited for:
	;what is given after it goes after it on the GPU's one queue, so a chain
	;of kernels needs a wait only at its end, (gpu-wait), or a read of what
	;they wrote. Each ticket is let go of by (gpu-take) once it is done. :nil
	;for no indices, or a kernel that did not build. block, bufs as
	;(shader-gpu-run) has them
	(unless (>= from to)
		(gpu-dispatch kernel (shader-gpu-buffers program bufs) (shader-range program block from to) (shader-gpu-groups program from to))))

(defun shader-gpu-run (program kernel block from to bufs)
	; (shader-gpu-run program kernel block from to (buffer ...)) -> :t | :nil
	;the kernel run for each index from to to, and waited for, the other
	;tasks of the node have their turns meanwhile. block is the inputs, as
	;(shader-pack) makes them, and bufs a GPU buffer for each buffer, in
	;the order the program has them. Nothing is bounds checked, so each
	;must be long enough, 4 bytes to an element
	(cond
		((>= from to))
		((defq ticket (shader-gpu-dispatch program kernel block from to bufs))
			(gpu-take (gpu-wait ticket))
			:t)))

;how long a GPU is to take over what it is given at once, in us, and the
;least it is given, a few groups of its threads. A GPU can not be stopped
;part way through what it has been given, and the GUI is drawn by the same
;one: a kernel that takes a slow GPU half a second holds the mouse as long
(defq +sh_piece_time 12000 +sh_piece_least 1024
	;and the most, as many groups as every GPU has to take in one go
	+sh_piece_most (* 65535 +sh_kernel_threads))

(defun shader-gpu-run-paced (program kernel block from to bufs pace)
	; (shader-gpu-run-paced program kernel block from to (buffer ...) pace) -> :t | :nil
	;as (shader-gpu-run), the indices given to the GPU a piece at a time,
	;each waited for, so the GUI has its turn between. pace is a list of
	;the one number, how many indices a piece is, which the caller keeps
	;from run to run: each piece is timed, and the next sized to what the
	;GPU does in about a tick of the GUI. A fast GPU is soon given all of
	;them as the one piece
	(defq ok :t)
	(while (and ok (< from to))
		(defq n (first pace) next (min to (+ from n)) began (pii-time))
		(cond
			((shader-gpu-run program kernel block from next bufs)
				(defq took (max 500 (- (pii-time) began)))
				;whole groups of threads
				(elem-set pace 0 (max +sh_piece_least (min +sh_piece_most
					(logand (+ (min (* n 4) (/ (* (- next from) +sh_piece_time) took)) 255) -256))))
				(setq from next))
			((setq ok :nil))))
	ok)

;the pace of each kernel run by (shader-run), how many indices a piece
(defq sh_paces (Fmap 11))

(defun shader-run (program native kernel vals from to bufs &optional slice)
	; (shader-run program native kernel ((name val) ...) from to (vector ...) [slice]) -> :t
	;the kernel run for each index from to to, on the GPU of the node if
	;kernel, (shader-gpu-kernel), a piece at a time, each sized to about a
	;tick of the GUI, which shares the GPU, (shader-gpu-run-paced), the pace
	;of each kernel kept from run to run; else native on the CPU,
	;(shader-vp-kernel), slice indices at a time, the node's other tasks
	;given a turn between.
	;bufs a Lisp vector each, a floats or the like, in the order the program
	;has its buffers: those it reads given it, those it writes written by it.
	;A machine runs its kernels on its GPU, or on its CPU if it has none,
	;never some of each: the two are not the same in the last places of a
	;float, but each gives the one numbers every time
	(defq gbufs (list) pace :nil)
	(and kernel (not (setq pace (. sh_paces :find kernel)))
		(. sh_paces :insert kernel (setq pace (list +sh_piece_least))))
	(cond
		((and kernel (progn
				(setq gbufs (map (lambda (b) (defq g (gpu-buffer (max 4 (gpu-bytes b)))) (if g (gpu-write g 0 b)) g) bufs))
				(every (const identity) gbufs))
				(shader-gpu-run-paced program kernel (shader-pack program vals) from to gbufs
					pace))
			(each (lambda (g b (& & access)) (if (eql access :write) (gpu-read g 0 b)))
				gbufs bufs (shader-buffers program))
			(each (const gpu-buffer-free) gbufs))
		(:t (each (# (if %0 (gpu-buffer-free %0))) gbufs)
			(shader-vp-run-slices program native (shader-vp-frame program native vals) from to bufs
				(ifn slice (- to from)))))
	:t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a pixel shader as a kernel
;;;;;;;;;;;;;;;;;;;;;;;;;;;

;A pixel shader gives the colour of a pixel, a kernel is run for each of a
;range of indices and writes buffers. So a pixel shader is made a kernel
;in the language itself, and the back ends take it as any other: its main
;is kept as a function, and the main of the kernel takes the index of a
;pixel of a tile, row by row from its top, works out the frag coord of it,
;the centre of the bottom left pixel of the frame 0.5 0.5 and y going up,
;has the function give its colour, and writes that to a buffer as a 32 bit
;argb, clamped, its alpha full on, as (shader-vp-argb) gives one. The tile
;is four inputs after the shader's own, so a block of the pixel shader's
;inputs is the start of the kernel's
(defq +sh_pixel_main "(defun main " +sh_pixel_func "(defun tile_pixel "
	+sh_pixel_kernel (cat "\n"
		"(definput :int tile_x 0)\n(definput :int tile_y 0)\n"
		"(definput :int tile_w 1)\n(definput :int tile_top 1)\n"
		"(defbuffer tile_out :int :write)\n"
		"(defun main :void (:int i)\n"
		"	(defq row (/ i tile_w)\n"
		"		c (tile_pixel (vec2 (+ (float (+ tile_x (- i (* row tile_w)))) 0.5)\n"
		"			(- (float (- tile_top (+ tile_y row))) 0.5))))\n"
		"	(elem-set tile_out i (logior 0xff000000\n"
		"		(<< (int (+ (* (clamp (:x c) 0.0 1.0) 255.0) 0.5)) 16)\n"
		"		(<< (int (+ (* (clamp (:y c) 0.0 1.0) 255.0) 0.5)) 8)\n"
		"		(int (+ (* (clamp (:z c) 0.0 1.0) 255.0) 0.5)))))\n"))

(defun shader-pixel-kernel (file)
	; (shader-pixel-kernel file) -> :nil | program
	;the kernel of a pixel shader's file, :nil if it has no main of a pixel
	;shader to make one of. Its inputs are the shader's own, then tile_x
	;and tile_y, the top left of the tile in the frame, y down as a canvas
	;has it, tile_w its width, and tile_top the height of the frame. Its
	;one buffer is the tile's pixels, an int each. It is run over as many
	;indices as the tile has pixels
	(when (found? (defq text (shader-text file)) +sh_pixel_main)
		(shader-from-text (cat (replace-str text +sh_pixel_main +sh_pixel_func) +sh_pixel_kernel))))
