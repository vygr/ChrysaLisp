(report-header "GPU: a pixel shader that reads buffers, (defbuffer name :int :read), by the CPU and by the GPU")

(import "gui/lisp.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/kernel.inc")
(import "lib/gpu/render_farm.inc")

(defun sb-src (&rest lines)
	;a program from the lines of its source
	(shader-compile (shader-read (string-stream (join lines "\n")))))

;the language
(defq sb_main "(defun main :vec4 (:vec2 frag) (vec4 (float (elem-get b 1))))"
	sb_prog (sb-src "(deftexture pic)" "(defbuffer b :int :read)" "(defbuffer c :float :read)"
		"(defglobal first_of (elem-get c 0))"
		"(defun main :vec4 (:vec2 frag)"
		"	(+ (texture pic frag) (vec4 (* first_of (float (logand (>> (elem-get b (int (:x frag))) 3) 0xff))))))"))
(assert-eq "a file whose buffers are all read, its main of a pixel, is a pixel shader" :pixel (shader-stage sb_prog))
(assert-list-eq "and says what buffers it has, in order" '((b :int :read) (c :float :read)) (shader-buffers sb_prog))
(assert-eq "it is known from the head of a file alone" :pixel
	(shader-stage (shader-compile (shader-read (string-stream (cat "(defbuffer b :int :read)" sb_main))) :t)))
(assert-eq "one that writes a buffer is a kernel" :kernel
	(shader-stage (sb-src "(defbuffer b :int :write)" "(defun main :void (:int i) (elem-set b i i))")))
(assert-error "a pixel shader writes none" (sb-src "(defbuffer b :int :write)" sb_main) {Shader, no (defun main :void (:int i) ...) of a kernel !})
(assert-error "a vertex shader has none" (sb-src "(defbuffer b :int :read)" "(defun main :vec4 () (vec4 1.0))")
	{Shader, only a kernel or a pixel shader has buffers !})
(assert-error "nor do functions for Lisp" (sb-src "(defbuffer b :int :read)" "(defun f :float (:float a) a)")
	{Shader, only a kernel or a pixel shader has buffers !})
(defun sb-many (n access)
	;the lines of that many buffers
	(apply (const cat) (map! (# (cat "(defbuffer " access "_" (str (!)) " :int :" access ")")) '() 0 n)))
(assert-eq "as many as a GPU binds may be read" +shader_buffers_most
	(length (shader-buffers (sb-src "(defbuffer b :int :read)" (sb-many (dec +shader_buffers_most) "read") sb_main))))
(assert-error "and no more" (sb-src (sb-many (inc +shader_buffers_most) "read") sb_main) {Shader, too many buffers !})
(assert-eq "those read and those written are counted apart" (* 2 +shader_buffers_most)
	(length (shader-buffers (sb-src (sb-many +shader_buffers_most "read") (sb-many +shader_buffers_most "write")
				"(defun main :void (:int i) (elem-set write_0 i i))"))))

;what the back ends make of it: the text of MSL and GLSL
(defq sb_vert (shader-load "lib/gpu/shaders/frame_vertex.shader") sb_file "tests/gpu/test_buffer.shader" sb_pix (shader-load sb_file)
	sb_msl (shader-msl sb_prog) sb_pair (shader-msl-pair sb_vert sb_prog) sb_glsl (shader-glsl sb_prog))
(assert-true "MSL: alone, they are after its inputs" (found? sb_msl "device const int *buf_0 [[buffer(1)]], device const float *buf_1 [[buffer(2)]]"))
(assert-true "MSL: in a pair, after the target's block too"
	(found? (second sb_pair) "device const int *buf_0 [[buffer(2)]], device const float *buf_1 [[buffer(3)]]"))
(assert-true "MSL: and are set before a global is worked out from one"
	(found? sb_msl (cat "s.c_ = buf_1;" "\n" "\ts.shader_init();")))
(assert-true "MSL: the vertex function has none" (not (found? (first sb_pair) "buf_0")))
(assert-true "GLSL: a block of each, of the version that has them"
	(and (starts-with "#version 430" sb_glsl) (found? sb_glsl "readonly buffer b_block { int b[]; };")))
(assert-true "GLSL: a shift and a mask are the language's own" (found? sb_glsl ">> 3) & 255)"))

;SPIR-V, the words of the module
(defun sb-insts (module)
	;the instructions, each (opcode operand ...)
	(defq words (map! (# (logand (code module 4 (* (!) 4)) 0xffffffff)) '() 0 (/ (length module) 4))
		insts (list) i 5)
	(while (< i (length words))
		(defq len (max 1 (>> (elem-get words i) 16)))
		(push insts (cat (list (logand (elem-get words i) 0xffff)) (slice words (inc i) (min (length words) (+ i len)))))
		(setq i (+ i len)))
	insts)

(defq +sb_op_decorate 71 +sb_decor_binding 33 +sb_decor_set 34 +sb_set_pictures 2)

(defun sb-bound (insts)
	;the bindings of the set of a pixel shader's pictures and buffers, in order
	(defq sets (list) binds (list))
	(each (lambda ((op &optional id kind n &rest _))
			(when (= op +sb_op_decorate)
				(and (= kind +sb_decor_set) (= n +sb_set_pictures) (push sets id))
				(and (= kind +sb_decor_binding) (push binds (list id n))))) insts)
	(sort (map (const second) (filter (# (find (first %0) sets)) binds)) (const -)))

(assert-list-eq "SPIR-V: the buffers are bound after the pictures, in their set" '(0 1 2)
	(sb-bound (sb-insts (second (shader-spirv-pair sb_vert sb_prog)))))

;a frame of squares, +sb_across by as many. The pool's colours, then where
;in it each square's is, some nowhere, then how each row is dimmed
(defq +sb_across 6 +sb_square 16 sb_size (* +sb_across +sb_square) sb_count (* +sb_across +sb_across) +sb_pool 50
	sb_grid (buf (* sb_count +int_size)) sb_pool (buf (* +sb_pool +int_size)) sb_dims (buf (* +sb_across +int_size))
	sb_quad (apply (const floats) (map (const n2f) '(-1.0 -1.0 1.0 -1.0 1.0 1.0 -1.0 -1.0 1.0 1.0 -1.0 1.0)))
	sb_pic (canvas-shared 2 2 1))

(defun sb-at (i)
	;where in the pool square i's colour is, -1 none
	(if (= (% i 5) 4) -1 (% (* i 7) +sb_pool)))

(defun sb-colour (i turn)
	;the colour of a place of the pool, the top bit of some set
	(logand (* (+ i turn 1) 0x51234567) 0xffffffff))

(defun sb-fill (turn)
	;the pool's colours, of the turn
	(times +sb_pool (buf-set sb_pool (* (!) +int_size) +type_int (sb-colour (!) turn))))

(defun sb-pixels (canvas)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* sb_size sb_size 4)))

(defun sb-right? (pixels turn)
	;is the middle of each square the colour the pool has for it, dimmed,
	;to 1 of 255, its blue the picture's, row 0 at the bottom
	(every (lambda (i)
			(defq row (/ i +sb_across) at (sb-at i) half (/ +sb_square 2)
				y (- sb_size 1 (* row +sb_square) half) x (+ (* (% i +sb_across) +sb_square) half)
				got (get-uint pixels (* 4 (+ (* y sb_size) x)))
				want (if (< at 0) 0 (logior (logand (sb-colour at turn) 0xffff00) 0xff)))
			(every (# (<= (abs (- (logand (>> got %0) 0xff) (/ (* (logand (>> want %0) 0xff) (inc row)) +sb_across))) 1)) '(0 8 16)))
		(map! (const !) '() 0 sb_count)))

(defun sb-render (canvas)
	(defq render (Render-tris canvas "lib/gpu/shaders/frame_vertex.shader" sb_file :none))
	(def render :clear +argb_black)
	(. render :mesh 0 sb_quad)
	render)

(defun sb-draws (gen)
	;all of the frame, its pool of that generation
	(list (list 0 '() (list (list 'square +sb_square) (list 'across +sb_across))
			(list sb_pic (list sb_grid 0) (list sb_pool gen) (list sb_dims 0)))))

(defun sb-until (render draws hows)
	;a frame of the draws, as an app gives them, till one is drawn one of
	;those ways: the GPU has its shaders made first
	(def render :how :nil)
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (find (get :how render) hows) (> (- (pii-time) t0) (const (* 20 +second))))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. render :read select 0))
		(when idx
			(unless (. render :busy) (. render :frame draws))
			(. render :tick)))
	(find (get :how render) hows))

(cond
	((nand sb_pic sb_grid) (test-skip "a frame from buffers" "this host has no shared memory"))
	(:t (.-> sb_pic (:set_color +argb_blue) (:plot 0 0) (:plot 1 0) (:plot 0 1) (:plot 1 1))
		(times sb_count (buf-set sb_grid (* (!) +int_size) +type_int (sb-at (!))))
		(sb-fill 0)
		(buf-set sb_dims 0 (buf-size sb_dims)
			(apply (const floats) (map! (# (n2f (/ (n2d (inc (!))) (n2d +sb_across)))) '() 0 +sb_across)))
		;by the CPU, in this task
		(defq sb_here_canvas (canvas-shared sb_size sb_size 1) sb_here (sb-render sb_here_canvas))
		(def sb_here :no_farm :t)
		(. sb_here :mode :cpu)
		(assert-eq "a frame in this task is drawn at once" :t (. sb_here :frame (sb-draws 0)))
		(assert-true "the CPU has each square's colour from the pool, by the grid" (sb-right? (sb-pixels sb_here_canvas) 0))
		(assert-error "a buffer not given is an error, there is nothing to read" (shader-vp-frame sb_pix (elem-get (shader-vp-pipeline sb_vert sb_pix) +pipeline_fill) '())
			"A buffer of a pixel shader is a :buf, a floats or a str !")
		(defq sb_short (sb-draws 0))
		(elem-set (first sb_short) 3 (slice (elem-get (first sb_short) 3) 0 -2))
		(. sb_here :frame sb_short)
		(assert-eq "a draw that names a buffer too few is not drawn here" 0 (logand (get-uint (sb-pixels sb_here_canvas) 0) 0xffffff))
		(. sb_here :frame (sb-draws 0))
		(assert-error "a shade over the frame has only its inputs" (Render-shade sb_here_canvas sb_file)
			"Render-shade, a shader that reads buffers is drawn by (Render-tris) !")
		;by a farm of the other nodes, each opening the same memory
		(defq sb_farm_canvas (canvas-shared sb_size sb_size 1) sb_farm (sb-render sb_farm_canvas))
		(. sb_farm :mode :cpu)
		(cond
			((< (length (lisp-nodes :t)) 2) (test-skip "the farm's frame" "there is no other node"))
			(:t (assert-true "a farm of the CPU's draws it" (sb-until sb_farm (sb-draws 0) '(:farm)))
				(assert-eq "the same to the byte" (hash (sb-pixels sb_here_canvas)) (hash (sb-pixels sb_farm_canvas)))))
		(. sb_farm :close)
		;by the GPU
		(defq sb_gpu_canvas (canvas-shared sb_size sb_size 1) sb_gpu (sb-render sb_gpu_canvas))
		(cond
			((= (gpu-format) +gpu_code_none) (test-skip "the GPU's frame" "this host has no GPU"))
			((not (host-new? +host_can_pixel_buffers)) (test-skip "the GPU's frame" "this host is from before buffers, the CPU has it"))
			((not (sb-until sb_gpu (sb-draws 0) '(:gpu :gpu_copy)))
				(assert-eq "the GPU draws a frame" :gpu (get :how sb_gpu)))
			((eql (get :how sb_gpu) :gpu)
				(test-skip "the GPU's frame" "drawn straight into the texture, on the GUI's node"))
			(:t (assert-true "the GPU has them too" (sb-right? (sb-pixels sb_gpu_canvas) 0))
				;the pool filled again, told of by its generation
				(sb-fill 3)
				(sb-until sb_gpu (sb-draws 1) '(:gpu_copy))
				(assert-true "and what is new in a buffer, once its generation is after" (sb-right? (sb-pixels sb_gpu_canvas) 3))
				;a draw that does not name all that is read is not drawn
				(sb-until sb_gpu sb_short '(:gpu_copy))
				(sb-until sb_gpu sb_short '(:gpu_copy))
				(assert-eq "a draw that names a buffer too few is left out" 0 (logand (get-uint (sb-pixels sb_gpu_canvas) 0) 0xffffff))))
		(. sb_gpu :close)
		(. sb_here :frame (sb-draws 1))
		(. sb_here :close)))
