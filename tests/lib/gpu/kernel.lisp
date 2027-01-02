(report-header "GPU: shader language, kernels on the CPU, the VP and the GPU")


(import "lib/gpu/vp.inc")
(import "lib/gpu/kernel.inc")

;the step of a ramp
(defq +ramp_step 1.5d)

(defun kt-src (&rest lines)
	(shader-compile (shader-read (string-stream (join lines "\n")))))

;a kernel is a file with buffers, its main takes an index and gives nothing
(assert-error "a kernel writes no buffer it reads"
	(kt-src "(defbuffer b :float :read) (defun main :void (:int i) (elem-set b i 1.0))") {Shader, a buffer the kernel only reads !})
(assert-error "its main gives nothing"
	(kt-src "(defbuffer b :float :write) (defun main :float (:int i) 1.0)") {Shader, no (defun main :void (:int i) ...) of a kernel !})
(assert-error "a main that gives nothing has buffers"
	(kt-src "(defun main :void (:int i) (defq x 1))") {Shader, only a kernel's main is :void, it has buffers !})
(assert-error "an element is of the buffer's type"
	(kt-src "(defbuffer b :float :write) (defun main :void (:int i) (elem-set b i 1))") {Shader, wrong types !})
(assert-error "a buffer is not a value"
	(kt-src "(defbuffer b :float :read) (defbuffer c :float :write) (defun main :void (:int i) (defq x b))") {Shader, a buffer is only for (elem-get buf i) !})
(assert-error "a shift takes two"
	(kt-src "(defbuffer b :int :write) (defun main :void (:int i) (elem-set b i (<< i 1 2)))") {Shader, wrong types !})

;(neg x) is (- x), as Lisp has it, of a float, an int and a vector: the
;one program, so the one code on every back end
(defun kt-neg (way)
	(kt-src "(defbuffer b :float :write) (defbuffer c :int :write)"
		"(defun main :void (:int i)"
		(cat "	(defq v (" way " (vec3 (float i) 1.0 2.0)))")
		(cat "	(elem-set b i (+ (:x v) (" way " (float i))))")
		(cat "	(elem-set c i (" way " i)))")))
(assert-eq "(neg x) the same code as (- x)" (shader-msl-kernel (kt-neg "-")) (shader-msl-kernel (kt-neg "neg")))

;the buffers are given in an order that is not reads then writes, a GPU
;binds them that way round, and it is sorted out
(defq kt_prog (kt-src
		"(defbuffer dst :float :write) (defbuffer src :float :read)"
		"(defbuffer packed :int :write) (defbuffer cols :int :read)"
		"(definput :float scale 2.0) (definput :int n 8)"
		"(defun sq :float (:float x) (* x x))"
		"(defun main :void (:int i)"
		"	(when (>= i n) (return))"
		"	(defq part (bits-float (logior (<< (logand i 7) 20) 0x3f800000)))"
		"	(elem-set dst i (+ (* (elem-get src i) scale) (* (sq (float (logxor i 3))) part)))"
		"	(defq c (elem-get cols i))"
		"	(elem-set packed i (logior (<< (logand (>> c 8) 255) 16) (logand c 255) (- c))))"))
(assert-eq "it is a kernel" :kernel (shader-stage kt_prog))

;the float buffers a floats, the int buffers a str of 4 bytes each
(defq kt_n 300 kt_from 5 kt_to 290 kt_vals '((scale 1.5) (n 280))
	kt_src (apply (const floats) (map! (# (n2f (- (!) 3))) '() 0 kt_n)) kt_cols (str-alloc (* kt_n 4)))
(each! (# (set-int kt_cols (* (!) 4) (- (* (!) 0x010307) 0x5000))) '() 0 kt_n)
(defun kt-zeros ()
	(defq s (str-alloc (* kt_n 4)))
	(for 0 (>> (inc kt_n) 1) (set-long s (<< (!) 3) 0))
	s)
(defun kt-fzeros () (fill (floats) kt_n 0f))

;what it writes, worked out: in the range and less than n, the src by the
;scale and the square of the index xor 3 by 1 and an eighth for each of its low three
;bits, a float put together of its bits, every one a whole number of eighths, so the 32 bit float is exact, and the bits of the int
(defq kt_cdst (kt-fzeros) kt_cpk (kt-zeros))
(each! (lambda ()
		(elem-set kt_cdst (!) (n2f (+ (* (n2d (- (!) 3)) +ramp_step) (* (n2d (* (logxor (!) 3) (logxor (!) 3))) (+ 1d (/ (n2d (logand (!) 7)) 8d))))))
		(defq c (- (* (!) 0x010307) 0x5000))
		(set-int kt_cpk (* (!) 4) (logior (<< (logand (>> c 8) 255) 16) (logand c 255) (neg c))))
	'() kt_from (min kt_to 280))

;the VP back end
(defq kt_native (shader-vp-kernel kt_prog) kt_vdst (kt-fzeros) kt_vpk (kt-zeros))
(shader-vp-run kt_prog kt_native (shader-vp-frame kt_prog kt_native kt_vals)
	kt_from kt_to (list kt_vdst kt_src kt_vpk kt_cols))
(assert-list-eq "the VP writes the floats, and the ints" (list kt_cdst kt_cpk) (list
	kt_vdst
	kt_vpk))

;where an element is, is kept in a register while what says which it is stays the
;same, (sv-place): a variable set again, on one way of two, in a loop, and
;after a read of it that went into a sum, is another place
(defq kt_moves (kt-src "(defbuffer dst :float :write) (defbuffer src :float :read) (defbuffer left :int :write) (defbuffer cols :int :read)"
		"(defun main :void (:int i)"
		"	(defq to (* i 4) at i)"
		"	(elem-set dst to (elem-get src at))"
		"	(defq next (+ at 1) twice (+ (elem-get cols at) (elem-get cols at)))"
		"	(setq at next)"
		"	(elem-set dst (+ to 1) (elem-get src at))"
		"	(if (= (logand i 1) 1) (setq at (+ at 2)))"
		"	(elem-set dst (+ to 2) (elem-get src at))"
		"	(defq sum 0.0)"
		"	(for (j 0 3) (setq at (+ at j)) (setq sum (+ sum (elem-get src at))))"
		"	(elem-set dst (+ to 3) sum)"
		"	(elem-set left i (+ twice (- next i) (elem-get cols i))))")
	kt_native (shader-vp-kernel kt_moves) kt_mdst (fill (floats) 128 0f) kt_mleft (str-alloc 128)
	kt_msrc (apply (const floats) (map! (# (n2f (!))) '() 0 40)) kt_mcols (str-alloc 160))
(each! (# (set-int kt_mcols (* (!) 4) (* (!) 10))) '() 0 40)
(shader-vp-run kt_moves kt_native (shader-vp-frame kt_moves kt_native '()) 0 32 (list kt_mdst kt_msrc kt_mleft kt_mcols))
(assert-list-eq "a place that moves is worked out again, and an int read twice in a sum is itself after" (list '() (map! (# (inc (* (!) 30))) '() 0 32)) (list
	(filter (lambda (i)
			(defq at (+ i 1 (* (logand i 1) 2)))
			(notevery (const =) (map (const n2f) (list i (inc i) at (+ (* at 3) 4))) (slice kt_mdst (* i 4) (* (inc i) 4))))
		(map! (const !) '() 0 32))
	(map! (# (get-int kt_mleft (* (!) 4))) '() 0 32)))

;the GPU, MSL or SPIR-V, the same bytes as the VP
(cond
	((= (gpu-format) +gpu_code_none)
		(test-skip "a kernel on the GPU" "this node has no GPU"))
	(:t
		(defq kt_kernel (shader-gpu-kernel kt_prog)
			kt_bufs (map! (lambda () (gpu-buffer (* kt_n 4))) '() 0 4))
		(each (# (gpu-write %0 0 %1)) kt_bufs (list (kt-fzeros) kt_src (kt-zeros) kt_cols))
		(shader-gpu-run kt_prog kt_kernel (shader-pack kt_prog kt_vals) kt_from kt_to kt_bufs)
		;not the same: what shows why, the buffer read again, then the kernel run again
		(defq kt_got (gpu-read (first kt_bufs) 0 (kt-fzeros)) kt_why "")
		(unless (eql kt_got kt_cdst)
			(defq kt_again (gpu-read (first kt_bufs) 0 (kt-fzeros)))
			(shader-gpu-run kt_prog kt_kernel (shader-pack kt_prog kt_vals) kt_from kt_to kt_bufs)
			(setq kt_why (cat ", read again " (if (eql kt_again kt_cdst) "right" "wrong")
				", run again " (if (eql (gpu-read (first kt_bufs) 0 (kt-fzeros)) kt_cdst) "right" "wrong"))))
		(assert-eq (cat "the GPU writes the same floats" kt_why) kt_cdst kt_got)
		(assert-eq "and the same ints" kt_cpk (gpu-read (third kt_bufs) 0 (* kt_n 4)))
		(each (const gpu-buffer-free) kt_bufs)
		(gpu-kernel-free kt_kernel)
		;a list of them given as one: each has what those before it wrote, however small they are, and its own block
		(ifn (host-new? +host_can_gpu_batch)
			(test-skip "a list of kernels at once" "the host is older than it")
			(defq kt_add (kt-src "(defbuffer b :int :write) (definput :int by 1)" "(defun main :void (:int i) (elem-set b i (+ (* (elem-get b i) 3) by)))")
				kt_kernel (shader-gpu-kernel kt_add) kt_buf (gpu-buffer 1024))
			(gpu-write kt_buf 0 (apply (const cat) (map! (# (char (!) 4)) '() 0 256)))
			(gpu-take (gpu-wait (gpu-batch (apply (const cat) (map (# (shader-gpu-batched kt_add kt_kernel (shader-pack kt_add (list (list 'by %0))) 0 256 (list kt_buf))) '(1 2 3 4))))))
			(defq kt_got (gpu-read kt_buf 0 1024))
			(assert-list-eq "a list of kernels is run in its order" '() (filter (# (/= (get-int kt_got (* %0 4)) (+ (* %0 81) 58))) (map! (const !) '() 0 256)))
			(gpu-buffer-free kt_buf)
			(gpu-kernel-free kt_kernel))
		;a trial that runs: a kernel so small that any GPU builds it, one not
		;met before, as the time is in it, so what is kept is of this trial. The
		;CPU's way kept for it is of a trial that never began
		(defq kt_new (kt-src "(defbuffer b :int :write)"
				(cat "(defun main :void (:int i) (elem-set b i (+ i " (str (% (pii-time) 1000000000)) ")))"))
			kt_at (cat "cache/gpu_ways/" (str (gpu-format)) "_" (str (hash (first (shader-gpu-code kt_new)))))
			kt_kernel (shader-gpu-kernel-tried kt_new))
		(assert-list-eq "a small kernel's trial finds the GPU's way, and it is had" '("gpu" :t) (list
			(load (cat kt_at ".way"))
			(if (num? kt_kernel) :t)))
		(if kt_kernel (gpu-kernel-free kt_kernel))
		(each (# (pii-remove (cat kt_at %0))) '(".way" ".code" ".layout" ".built"))))

;sin cos exp log tanh: the VP back end calls the f_ functions of sys/math,
;which those of a float in Lisp are too, so the two are the same to the bit;
;the GPU's own are near them, a bit or two of a single, or a little more of
;a number near 0
(defun kt-math (gpu op from step)
	; (kt-math gpu op from step) -> :t | :nil
	;is the op of 64 floats, a step apart, Lisp's, by the VP or the GPU
	(defq prog (kt-src "(defbuffer dst :float :write) (defbuffer src :float :read)"
			(cat "(defun main :void (:int i) (elem-set dst i (" op " (elem-get src i))))"))
		n 64 src (apply (const floats) (map! (# (n2f (+ (n2d from) (* (n2d (!)) (n2d step))))) '() 0 n))
		want (apply (const floats) (map (eval (sym op)) src)) got (fill (floats) n 0f))
	(cond
		(gpu (defq kernel (shader-gpu-kernel prog) bufs (map! (lambda () (gpu-buffer (* n 4))) '() 0 2))
			(gpu-write (second bufs) 0 src)
			(shader-gpu-run prog kernel (shader-pack prog '()) 0 n bufs)
			(gpu-read (first bufs) 0 got)
			(each (const gpu-buffer-free) bufs)
			(gpu-kernel-free kernel)
			(every (# (< (abs (- (n2d %0) (n2d %1))) (+ (* (abs (n2d %1)) 2e-6) 2e-6))) got want))
		(:t (defq native (shader-vp-kernel prog))
			(shader-vp-run prog native (shader-vp-frame prog native '()) 0 n (list got src))
			(eql want got))))
(defq kt_ops '(("sin" -12.0 0.375) ("cos" -12.0 0.375) ("exp" -12.0 0.375) ("log" 0.01 0.75) ("tanh" -12.0 0.375)))
(assert-list-eq "on the VP each is as Lisp's of a float: those that are not" '() (filter (lambda ((op from step)) (not (kt-math :nil op from step))) kt_ops))
(if (= (gpu-format) +gpu_code_none)
	(test-skip "sin, cos, exp, log and tanh on the GPU" "this node has no GPU")
	(assert-list-eq "and on the GPU near it: those that are not" '() (filter (lambda ((op from step)) (not (kt-math :t op from step))) kt_ops)))

;a pixel shader as a kernel, (shader-pixel-kernel): the pixels of a tile
;it writes are those the pixel shader gives of that tile, each in its place
;and of its colour, to the bit, as the tile children have them. On the VP,
;and on the GPU if there is one. The alpha main gives is not the pixel's
(defq kt_pfile "tests/scratch/tmp_pixel_kernel.shader")
(save (join (list
		"(definput :float k 0.25)"
		"(defun main :vec4 (:vec2 frag)"
		"	(vec4 (/ (:x frag) 16.0) (/ (:y frag) 8.0) k 0.5))") "\n") kt_pfile)
(defq kt_pixel (shader-load kt_pfile) kt_pk (shader-pixel-kernel kt_pfile)
	kt_h 8 kt_x 3 kt_y 2 kt_x1 11 kt_y1 7 kt_pn (* (- kt_x1 kt_x) (- kt_y1 kt_y))
	kt_pvals '((k 0.75)) kt_pnative (shader-vp kt_pixel)
	kt_want (shader-vp-argb kt_pnative (shader-vp-frame kt_pixel kt_pnative kt_pvals) kt_x kt_y kt_x1 kt_y1 kt_h)
	kt_tile (cat kt_pvals (list (list 'tile_x kt_x) (list 'tile_y kt_y)
		(list 'tile_w (- kt_x1 kt_x)) (list 'tile_top kt_h)))
	kt_knative (shader-vp-kernel kt_pk) kt_out (str-alloc (* kt_pn 4)))
(pii-remove kt_pfile)
(assert-list-eq "a pixel shader made a kernel is one, a file with no main of a pixel shader makes none" (list :kernel :nil) (list
	(shader-stage kt_pk)
	(shader-pixel-kernel "lib/gpu/shaders/sdf.shader")))
(shader-vp-run kt_pk kt_knative (shader-vp-frame kt_pk kt_knative kt_tile) 0 kt_pn (list kt_out))
(assert-eq "it gives the tile's pixels, on the VP" kt_want kt_out)
(cond
	((= (gpu-format) +gpu_code_none)
		(test-skip "a pixel shader as a kernel on the GPU" "this node has no GPU"))
	(:t (defq kt_pkernel (shader-gpu-kernel kt_pk) kt_pbuf (gpu-buffer (* kt_pn 4)))
		(shader-gpu-run kt_pk kt_pkernel (shader-pack kt_pk kt_tile) 0 kt_pn (list kt_pbuf))
		(assert-eq "and on the GPU" kt_want (gpu-read kt_pbuf 0 (* kt_pn 4)))
		(gpu-buffer-free kt_pbuf)
		(gpu-kernel-free kt_pkernel)))

;min, max and mod of ints, each way about, on the CPU and on the GPU, which have them each its own way
(defq kt_ints (kt-src "(defbuffer b :int :write)" "(defun main :void (:int i)"
		"	(defq x (- (/ i 3) 7) y (if (< (- i (* (/ i 3) 3)) 2) 5 -5))"
		"	(elem-set b i (+ (* (mod x y) 10000) (* (min x y) 100) (max x y))))")
	kt_want (map! (lambda () (defq x (- (/ (!) 3) 7) y (if (< (% (!) 3) 2) 5 -5)) (+ (* (% (+ (% x y) y) y) 10000) (* (min x y) 100) (max x y))) '() 0 45)
	kt_way (lambda (kernel)
		(defq out (str-alloc (* 45 4)))
		(shader-run kt_ints (shader-vp-kernel kt_ints) kernel '() 0 45 (list out))
		(map! (# (get-int out (* (!) 4))) '() 0 45)))
(assert-list-eq "min, max and mod of ints on the CPU" kt_want (kt_way :nil))
(if (defq kt_kernel (shader-gpu-kernel kt_ints))
	(assert-list-eq "and on the GPU" kt_want (kt_way kt_kernel))
	(test-skip "min, max and mod of ints on the GPU" "this node has no GPU"))
(if kt_kernel (gpu-kernel-free kt_kernel))

;the bytes of an int as four numbers, the lowest first, the top one of an int less than 0 too
(defq kt_unpack (kt-src "(defbuffer ins :int :read) (defbuffer out :float :write)"
		"(defun main :void (:int i) (when (>= i 2) (return)) (defq four (* (unpack-unorm (elem-get ins i)) 255.0) at (* i 4))"
		"	(elem-set out at (:x four)) (elem-set out (+ at 1) (:y four)) (elem-set out (+ at 2) (:z four)) (elem-set out (+ at 3) (:w four)))")
	kt_way (lambda (kernel)
		(defq out (fill (floats) 8 0f))
		(shader-run kt_unpack (shader-vp-kernel kt_unpack) kernel '() 0 2 (list (cat (char 0x807f0100 4) (char 0xff1020fe 4)) out))
		(map (# (n2i (+ %0 0.5f))) out)))
(assert-list-eq "the bytes of an int on the CPU" '(0 1 127 128 254 32 16 255) (kt_way :nil))
(if (defq kt_kernel (shader-gpu-kernel kt_unpack))
	(assert-list-eq "the bytes of an int on the GPU" '(0 1 127 128 254 32 16 255) (kt_way kt_kernel))
	(test-skip "the bytes of an int on the GPU" "this node has no GPU"))
(if kt_kernel (gpu-kernel-free kt_kernel))

;a kernel that is a product of two matrices, of 12 lines, so the second block is part empty, by 32 rows, and the third is
;nowhere. Of the 128 numbers there are 100, and a sum begins with a
;quarter of its row. Each is that of Lisp, on the CPU and on the GPU, which has a way of its own
(defq kt_product (kt-src "(defbuffer xs :float :read) (defbuffer ys :float :read) (defbuffer out :float :write)"
		"(definput :int lines 1)"
		"(defproduct out 128)"
		"(defun four :vec4 (:int at) (vec4 (elem-get xs at) (elem-get xs (+ at 1)) (elem-get xs (+ at 2)) (elem-get xs (+ at 3))))"
		"(defun left :vec4 (:int block line k) (defq one (+ (* block +product_lines) line)) (if (and (< one lines) (< k 100)) (four (+ (* one 128) k)) (vec4 0.0)))"
		"(defun upto :int (:int block) 100)"
		"(defun start :float (:int block line row) (* 0.25 (float row)))"
		"(defun right :vec4 (:int block row k) (defq at (+ (* row 128) k)) (vec4 (elem-get ys at) (elem-get ys (+ at 1)) (elem-get ys (+ at 2)) (elem-get ys (+ at 3))))"
		"(defun place :int (:int block line row) (defq one (+ (* block +product_lines) line)) (if (< one lines) (+ (* one +product_rows) row) -1))")
	kt_some (lambda (n by) (apply (const floats) (map! (# (/ (n2f (- (% (* (!) by) 2001) 1000)) 1000f)) '() 0 n)))
	kt_lines 12 kt_xs (kt_some (* kt_lines 128) 7919) kt_ys (kt_some (* +product_rows 128) 6151)
	kt_want (reduce (lambda (out line) (each! (lambda (i) (push out (+ (* 0.25f (n2f (!))) (nums-dot (slice kt_xs (* line 128) (+ (* line 128) 100)) (slice kt_ys (* (!) 128) (+ (* (!) 128) 100))))))
			(list (map! (const !) '() 0 +product_rows))) out) (map! (const !) '() 0 kt_lines) (floats))
	kt_way (lambda (kernel)
		(defq out (fill (floats) (* 3 +product_few +product_rows) -7f))
		(shader-run kt_product (shader-vp-kernel kt_product) kernel (list (list 'lines kt_lines)) 0 (* 3 +product_few +product_rows) (list kt_xs kt_ys out))
		;how far off any is, and that nothing was put past the last line
		(list (every (# (< (abs (- %0 %1)) 0.001f)) kt_want out) (some! (# (= %0 -7f)) (list out) :t (length kt_want) -1))))
(assert-list-eq "a product on the CPU" '(:t :t) (kt_way :nil))
(if (defq kt_kernel (shader-gpu-kernel kt_product))
	(assert-list-eq "a product on the GPU" '(:t :t) (kt_way kt_kernel))
	(test-skip "a product on the GPU" "this node has no GPU"))
(if kt_kernel (gpu-kernel-free kt_kernel))
;lines by a matrix of bytes, 11 rows, each run of 64 with a scale and a bias of its own: in blocks of a few lines, the last of
;one or two where the matrix is wide enough for its own way of those, and in the one block of many, where the last of its
;threads have none
(each (lambda ((name form wide all across sums))
		(defq kt_apart (+ wide 2) kt_groups (/ wide 64) kt_xs (kt_some (+ 3 (* +product_many kt_apart)) 7919)
			kt_picks (map! (# (% (* (inc (!)) 7) 6)) '() 0 (* 11 kt_groups 2)) kt_much (map (# (* (elem-get '(1f -0.5f 2f 0.25f -1f 0.75f) %0) (if (< (!) (* 11 kt_groups)) (const (/ 1f 256f)) 1f))) kt_picks)
			;after the bytes, the scales, that bring a byte to about 1 as those of a model do, and then the biases, two to an int, as
			;the top half of a float each
			kt_ys (cat (apply (const cat) (map! (# (char (% (* (!) 37) 256))) '() 0 (* 11 wide))) (apply (const cat) (map (# (char (- (elem-get '(0x3f80 0xbf00 0x4000 0x3e80 0xbf80 0x3f40) %0) (if (< (!) (* 11 kt_groups)) 0x400 0)) 2)) kt_picks)))
			kt_rows (map! (lambda () (defq row (!)) (apply (const floats) (map! (lambda () (defq at (+ (* row kt_groups) (/ (!) 64)))
					(+ (* (elem-get kt_much at) (n2f (code kt_ys 1 (+ (* row wide) (!))))) (elem-get kt_much (+ at (* 11 kt_groups))))) '() 0 wide))) '() 0 11)
			kt_want (apply (const cat) (map! (lambda () (defq x (slice kt_xs (+ 3 (* (!) kt_apart)) (+ 3 wide (* (!) kt_apart)))) (apply (const floats) (map (# (nums-dot %0 x)) kt_rows))) '() 0 all))
			kt_bytes (kt-src "(defbuffer xs :float :read) (defbuffer ys :int :read) (defbuffer out :float :write)"
				"(definput :int across 1) (definput :int all 1)" form
				"(defun first-of :int (:int block) (* (/ block across) +product_lines))"
				"(defun row-of :int (:int block row) (+ (* (mod block across) +product_rows) row))"
				"(defun there :int (:int block row) (min (row-of block row) 10))"
				(cat "(defun left :int (:int block line) (+ 3 (* (+ (first-of block) line) " (str kt_apart) ")))")
				(cat "(defun right :int (:int block row) (* (there block row) " (str (/ wide 4)) "))")
				(cat "(defun scale :int (:int block row) (+ " (str (/ (* 11 wide) 2)) " (* (there block row) " (str kt_groups) ")))")
				(cat "(defun bias :int (:int block row) (+ " (str (+ (/ (* 11 wide) 2) (* 11 kt_groups))) " (* (there block row) " (str kt_groups) ")))")
				"(defun lines :int (:int block) (- all (first-of block)))"
				"(defun place :int (:int block line row) (if (or (>= line (lines block)) (> (row-of block row) 10)) -1 (+ (* (+ (first-of block) line) 11) (row-of block row))))")
			kt_bytes_way (lambda (kernel)
				(defq out (fill (floats) 300 -7f))
				(shader-run kt_bytes (shader-vp-kernel kt_bytes) kernel (list (list 'across across) (list 'all all)) 0 sums (list kt_xs kt_ys out))
				(list (every (# (< (abs (- %0 %1)) (* (n2f wide) 0.0005f))) kt_want out) (some! (# (= %0 -7f)) (list out) :t (* all 11) -1))))
		(assert-list-eq (cat name ", on the CPU") '(:t :t) (kt_bytes_way :nil))
		(if (defq kt_kernel (shader-gpu-kernel kt_bytes))
			(assert-list-eq (cat name ", on the GPU") '(:t :t) (kt_bytes_way kt_kernel))
			(test-skip (cat name ", on the GPU") "this node has no GPU"))
		(if kt_kernel (gpu-kernel-free kt_kernel)))
	(list (list "a few lines by bytes" "(defproduct out 128 :bytes xs ys)" 128 20 2 (* 6 +product_few +product_few))
		(list "a few and then one" "(defproduct out 512 :bytes xs ys)" 512 9 2 (* 4 +product_few +product_few))
		(list "a few and then two" "(defproduct out 1024 :bytes xs ys)" 1024 10 2 (* 4 +product_few +product_few))
		(list "many lines by bytes" "(defproduct out 128 :bytes xs ys :many)" 128 20 1 (* +product_many +product_rows))))
;blocks beside each other, whose lines are 5, 20 and 40 by the same 128 rows: a GPU does four of the first as one, and two of
;the next, and each answer is to be there, where it goes, and nothing else
(defq kt_beside (kt-src "(defbuffer xs :float :read) (defbuffer ys :int :read) (defbuffer out :float :write) (defproduct out 128 :bytes xs ys :many)"
		"(defun row-of :int (:int block row) (+ (* (logand block 3) +product_rows) row))"
		"(defun left :int (:int block line) (* (+ (* (/ block 4) 7) line) 128))"
		"(defun right :int (:int block row) (* (row-of block row) 32))"
		"(defun scale :int (:int block row) (+ 8192 (* (row-of block row) 2)))"
		"(defun bias :int (:int block row) (+ 8448 (* (row-of block row) 2)))"
		"(defun lines :int (:int block) (if (< block 4) 5 (if (< block 8) 20 40)))"
		"(defun beside :int (:int block) (logand block 3))"
		"(defun place :int (:int block line row) (if (>= line (lines block)) -1 (+ (* (+ (* (/ block 4) +product_lines) line) 128) (row-of block row))))")
	kt_xs (kt_some (* 128 80) 7919) kt_ys (cat (apply (const cat) (map! (# (char (% (+ (* (!) 37) (/ (!) 128)) 256))) '() 0 (* 128 128)))
		(apply (const cat) (map! (# (char (if (< (!) 256) (if (= (% (!) 3) 0) 0xbb80 0x3b80) 0xbf00) 2)) '() 0 512)))
	kt_beside_way (lambda (kernel)
		(defq out (fill (floats) (* 3 +product_many 128) -7f))
		(shader-run kt_beside (shader-vp-kernel kt_beside) kernel '() 0 (* 12 +product_many +product_rows) (list kt_xs kt_ys out))
		out)
	kt_want (kt_beside_way :nil))
(assert-list-eq "blocks beside each other put as many answers as they have lines" '(5 20 40)
	(map! (# (/ (length (filter! (# (/= %0 -7f)) kt_want (* (!) +product_many 128) (* (inc (!)) +product_many 128))) 128)) '() 0 3))
(if (defq kt_kernel (shader-gpu-kernel kt_beside))
	(assert-true "and the same on the GPU" (every (# (if (= %0 -7f) (= %1 -7f) (< (abs (- %0 %1)) 0.064f))) kt_want (kt_beside_way kt_kernel)))
	(test-skip "and the same on the GPU" "this node has no GPU"))
(if kt_kernel (gpu-kernel-free kt_kernel))
(assert-error "a product says how its matrices are had" (kt-src "(defbuffer b :float :write) (defproduct b 64) (defun left :vec4 (:int block line k) (vec4 1.0))") {Shader, })

;runs of numbers changed by turns: six of 128, so the last few that go together are not all there, each told by turns what it
;comes to against some numbers, and then moved toward those by as much. What it was at first is kept beside it, and it
;begins with one more than is there. And one of 512 that is only brought to a size, where it is, with nothing else asked
(defq kt_many 6 kt_long 128 kt_turns 3 kt_runs (kt_some (* kt_many kt_long) 7919) kt_by (kt_some (* kt_turns kt_long) 6151)
	kt_told (fill (floats) (* kt_many (inc kt_turns)) 0f)
	kt_want (apply (const cat) (map! (lambda () (defq run (!) x (nums-add (slice kt_runs (* run kt_long) (* (inc run) kt_long)) (fill (floats) kt_long 1f)))
		(times (inc kt_turns) (defq turn (!) by (if (< turn kt_turns) (slice kt_by (* turn kt_long) (* (inc turn) kt_long)) (fill (floats) kt_long 0f))
			much (+ (nums-dot x x) (* (nums-dot x by) (n2f run)) (* 4f (n2f turn))))
			(elem-set kt_told (+ (* run (inc kt_turns)) turn) much)
			(if (< turn kt_turns) (setq x (nums-add (nums-scale x 0.5f) (nums-scale by (+ (/ much 1000f) (n2f turn) (* 0.25f (n2f run)))))))) x) '() 0 kt_many))
	kt_turned (kt-src "(defbuffer bys :float :read) (defbuffer runs :float :write) (defbuffer told :float :write) (definput :int all 1)"
		"(defturns runs 128 told)"
		"(defun place :int (:int i) (* i 128))"
		"(defun kept :int (:int i) (* (+ i 6) 128))"
		"(defun turns :int (:int i) all)"
		"(defun four :vec4 (:int at) (vec4 (elem-get runs at) (elem-get runs (+ at 1)) (elem-get runs (+ at 2)) (elem-get runs (+ at 3))))"
		"(defun had :vec4 (:int i k) (+ (four (+ (* i 128) k)) (vec4 1.0)))"
		"(defun by :vec4 (:int i t k) (defq at (+ (* t 128) k) out (vec4 0.0)) (if (< t all) (setq out (vec4 (elem-get bys at) (elem-get bys (+ at 1)) (elem-get bys (+ at 2)) (elem-get bys (+ at 3))))) out)"
		"(defun term :vec2 (:int i t :vec4 x :int k :vec4 b) (vec2 (+ (dot x x) (* (dot x b) (float i)) (* 0.125 (float t))) 1.0))"
		"(defun change :vec2 (:int i t :vec2 sum) (vec2 (* 16.0 (/ 1.0 (:y sum)) (:x sum) 0.002) (+ (float t) (* 0.25 (float i)))))"
		"(defun next :vec4 (:int i t :vec4 x :int k :vec4 b :vec2 much) (+ (* x 0.5) (* b (+ (:x much) (:y much)))))"
		"(defun tell :int (:int i t) (+ (* i 4) t))")
	kt_sized (kt-src "(defbuffer runs :float :write) (defturns runs 512) (defun place :int (:int i) (* i 512)) (defun kept :int (:int i) (* (+ i 2) 512))"
		"(defun term :vec2 (:int i t :vec4 x :int k :vec4 b) (vec2 (dot x x) (:x b)))"
		"(defun change :vec2 (:int i t :vec2 sum) (vec2 (/ 1.0 (sqrt (:x sum))) (:y sum)))"
		"(defun next :vec4 (:int i t :vec4 x :int k :vec4 b :vec2 much) (+ (* x (:x much)) (vec4 (:y much))))")
	kt_by_turns (lambda (gpu?)
		(defq runs (cat kt_runs (fill (floats) (length kt_runs) 0f)) told (fill (floats) (length kt_told) 0f) sized (cat (kt_some 1024 7919) (fill (floats) 1024 0f))
			near (# (every (lambda (a b) (< (abs (- a b)) 0.002f)) %0 %1)))
		(each (lambda ((prog vals count bufs)) (defq kernel (if gpu? (shader-gpu-kernel prog)))
				(shader-run prog (shader-vp-kernel prog) kernel vals 0 count bufs) (if kernel (gpu-kernel-free kernel)))
			(list (list kt_turned (list (list 'all kt_turns)) kt_many (list kt_by runs told)) (list kt_sized '() 2 (list sized))))
		(defq was (kt_some 1024 7919))
		(list (near kt_want runs) (near (nums-add kt_runs (fill (floats) (length kt_runs) 1f)) (slice runs (length kt_runs) -1)) (near kt_told told) (near was (slice sized 1024 -1))
			(every (# (near (slice sized %0 %1) (nums-scale (defq x (slice was %0 %1)) (/ 1f (sqrt (nums-dot x x)))))) '(0 512) '(512 1024)))))
(assert-list-eq "runs changed by turns, what they were, what was told and one brought to a size, on the CPU" '(:t :t :t :t :t) (kt_by_turns :nil))
(if (/= (gpu-format) +gpu_code_none)
	(assert-list-eq "the same on the GPU" '(:t :t :t :t :t) (kt_by_turns :t))
	(test-skip "the same on the GPU" "this node has no GPU"))
(assert-error "runs of turns say what is added up" (kt-src "(defbuffer b :float :write) (defturns b 128) (defun place :int (:int i) i)") {Shader, a run of turns})

(undef (env) 'kt-src 'kt-refused 'kt-zeros 'kt-fzeros 'kt_prog 'kt_n 'kt_from 'kt_to 'kt_vals 'kt_src 'kt_cols
	'kt_cdst 'kt_cpk 'kt_native 'kt_vdst 'kt_vpk 'kt_kernel 'kt_bufs 'kt_new 'kt_at
	'kt-math)
