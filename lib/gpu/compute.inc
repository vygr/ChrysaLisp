;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; compute on the GPU, the host's GPU table, src/host/gpu_sdl3.cpp
;
; Buffers on the GPU, kernels that read and write them, and what they
; hold read back. Work goes in order on the one queue of the GPU: a write,
; a dispatch and a read of what it wrote need no wait between them. A
; dispatch and a read give a ticket, waited for by (gpu-wait), which looks
; each half a millisecond and gives way to the node's other tasks between.
; A node with no GPU, its host on no SDL3, has a (gpu-format) of
; +gpu_code_none.
;
; And triangles: a pair of shaders draws meshes into a target, a frame of
; them, with pictures to read from, (gpu-draw). The target is one of this
; node's GPU, and the frame is read back from it; or it is a texture of
; the GUI, on the node that has the GUI, drawn into where it is shown.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "class/buf/lisp.inc")
(import "sys/gpu/struct.inc")

;module
(env-push)

(ffi "sys/gpu/lisp_call" gpu-call)

;does the host say when the GPU is done, by mail, src/host/events.h. The
;once, it is the host the node runs on
(defq +gpu_notifies (host-new? +host_can_post))

(defun gpu-format ()
	; (gpu-format) -> +gpu_code_none | +gpu_code_msl | +gpu_code_spirv
	;the language a kernel is given in, +gpu_code_none if no GPU
	(max +gpu_code_none (gpu-call +gpu_format 0 0 0 0 0 0 0)))

(defun gpu-buffer (size &optional draws)
	; (gpu-buffer size [draws]) -> :nil | buffer
	;a buffer of size bytes on the GPU, for kernels, and with draws for a
	;pixel shader to read too, (gpu-draw), :nil of a host too old for that
	(and (or (not draws) (host-new? +host_can_pixel_buffers))
		(> (defq b (gpu-call +gpu_buffer_create size (if draws 1 0) 0 0 0 0 0)) 0) b))

(defun gpu-buffer-free (b)
	; (gpu-buffer-free buffer) -> :nil
	(gpu-call +gpu_buffer_destroy b 0 0 0 0 0 0) :nil)

(defun gpu-bytes (data)
	; (gpu-bytes str | nums | buf) -> bytes
	;how many bytes data has, a str's, a buf's block, or a vector's
	;elements, a floats 4 each and the other kinds 8
	(cond
		((str? data) (length data))
		((buf? data) (buf-size data))
		((floats? data) (* (length data) +int_size))
		((* (length data) +long_size))))

(defun gpu-write (b offset data)
	; (gpu-write buffer offset str | nums | buf) -> :t | :nil
	;the bytes of data into the buffer at offset, a str's, a buf's or a
	;vector's elements, in order after what was given before, not waited for
	(= (gpu-call +gpu_buffer_write b offset data (gpu-bytes data) 0 0 0) 1))

(defun gpu-notify (handle kind mbox)
	; (gpu-notify handle kind mbox) -> :t | :nil
	;mbox, a mailbox of this node, told when what handle is of is over:
	;kind +gpu_tell_ticket a ticket, its work, +gpu_tell_kernel a kernel,
	;built or failed, +gpu_tell_pair the pair that kept the last (gpu-draw)
	;of this task from drawing, handle 0, asked straight after it. Each is
	;told by a thread of the host, src/host/events.h, and mailed by the
	;kernel, a long, so the task
	;waits on its mail and does not ask again and again. :nil if it can not
	;be: a host older than 6, or a draw kept by the GUI's texture and not by
	;a pair, which is asked
	(and +gpu_notifies (= (gpu-call +gpu_notify handle kind mbox 1 0 0 0) 1)))

(defun gpu-wait (ticket)
	; (gpu-wait ticket) -> ticket
	;once the work of the ticket is over, giving way to other tasks till
	;then: told by the host, (gpu-notify), or else asked
	(if (gpu-notify ticket +gpu_tell_ticket (defq mbox (mail-mbox)))
		(mail-read mbox)
		(until (= (gpu-call +gpu_done ticket 0 0 0 0 0 0) 1) (task-sleep 500)))
	ticket)

(defun gpu-take (ticket)
	; (gpu-take ticket) -> ticket
	;a ticket let go of, once its work is over, (gpu-wait)
	(gpu-call +gpu_take ticket 0 0 0 0 0 0)
	ticket)

(defun gpu-read-ask (b offset len)
	; (gpu-read-ask buffer offset len) -> :nil | ticket
	;len bytes of the buffer at offset asked for, as they are once what was given before is done, and not waited for: the
	;GPU goes straight on from the work to this, where a (gpu-read) after a (gpu-wait) is a second trip there and back
	(if (> (defq ticket (gpu-call +gpu_buffer_read b offset len 0 0 0 0)) 0) ticket))

(defun gpu-read-had (ticket into &optional block at)
	; (gpu-read-had ticket len | nums [buf at]) -> str | nums | buf
	;what was asked for, waited for and put where (gpu-read) puts it
	(defq len (if (num? into) into (gpu-bytes into)) at (ifn at 0))
	(gpu-wait ticket)
	(defq data (cond (block) ((num? into) (str-alloc len)) (into)))
	(gpu-call +gpu_take ticket data len at 0 0 0)
	data)

(defun gpu-read (b offset into &optional block at)
	; (gpu-read buffer offset len | nums [buf at]) -> :nil | str | nums | buf
	;the buffer at offset, once what was given before is done: len bytes as
	;a new str, or into all of a vector of numbers given, as many bytes as
	;its elements have. Given a buf, len bytes go into its block from at
	;on, with no copy between: the pixels of a frame straight onto a
	;pixmap that is shared. They must fit, or it throws
	(defq len (if (num? into) into (gpu-bytes into)))
	(and block (not (<= 0 (ifn at 0) (+ (ifn at 0) len) (buf-size block)))
		(throw "A read past the end of a buf !" (list at len)))
	(if (defq ticket (gpu-read-ask b offset len)) (gpu-read-had ticket into block at)))

(defun gpu-kernel (code layout)
	; (gpu-kernel code (reads writes uniforms tx ty tz)) -> :nil | kernel
	;a kernel of code, MSL text or a SPIR-V module, of the language
	;(gpu-format) says, its function kernel_main. It reads buffers, reads
	;and writes buffers, has a block of uniforms if uniforms is 1, and runs
	;in groups of tx ty tz threads. It is built on a thread of the host,
	;(gpu-dispatch) waits for that
	(defq l (str-alloc 24))
	(each (# (set-int l (* (!) 4) %0)) layout)
	(if (> (defq k (gpu-call +gpu_kernel_create code (length code) l 0 0 0 0)) 0) k))

(defun gpu-kernel-free (k)
	; (gpu-kernel-free kernel) -> :nil
	(gpu-call +gpu_kernel_destroy k 0 0 0 0 0 0) :nil)

(defun gpu-dispatch (k buffers uniforms groups)
	; (gpu-dispatch kernel (buffer ...) uniforms (x y z)) -> :nil | ticket
	;the kernel run over groups of its threads, the buffers it reads then
	;those it writes, uniforms a str of its block, a vector, or :nil. Waits for the
	;kernel to be built, :nil if it did not build
	(defq bs (str-alloc (* 8 (max 1 (length buffers)))) gs (str-alloc 12))
	(each (# (set-long bs (* (!) 8) %0)) buffers)
	(each (# (set-int gs (* (!) 4) %0)) groups)
	;a kernel still being built gives 0: told when it is, (gpu-notify), or
	;else asked
	(while (= 0 (defq ticket (gpu-call +gpu_dispatch k bs (ifn uniforms 0) (if uniforms (gpu-bytes uniforms) 0) gs 0 0)))
		(if (gpu-notify k +gpu_tell_kernel (defq mbox (mail-mbox))) (mail-read mbox) (task-sleep 500)))
	(if (> ticket 0) ticket))

(defun gpu-batched (k buffers uniforms groups)
	; (gpu-batched kernel (buffer ...) uniforms (x y z)) -> str
	;a kernel to be run, as (gpu-dispatch) has it, as one of a list for (gpu-batch), which is such strs one after
	;another, (cat ...). Its block is the last of it, so what changes from run to run is written there
	(bind '(x y z) groups)
	(defq len (if uniforms (gpu-bytes uniforms) 0) size (align (+ +gpu_batched_size (* +long_size (length buffers)) len) +long_size))
	(cat (setf-> (str-alloc +gpu_batched_size)
			(+gpu_batched_kernel k) (+gpu_batched_size_of size) (+gpu_batched_uniforms len)
			(+gpu_batched_x x) (+gpu_batched_y y) (+gpu_batched_z z) (+gpu_batched_buffers (length buffers)))
		(apply (const cat) (map (# (char %0 +long_size)) buffers)) (ifn uniforms "")
		(slice "\0\0\0\0\0\0\0\0" 0 (- size +gpu_batched_size (* +long_size (length buffers)) len))))

(defun gpu-batch (batch)
	; (gpu-batch str) -> :nil | ticket
	;a list of kernels, a (gpu-batched) each, run one after another, each once what was before it is over, and
	;given to the GPU as one: a chain of a thousand small ones took 18 us each given by themselves, which is
	;mostly of the giving. Waits for them to be built, :nil if one did not, or the host is too old
	(when (host-new? +host_can_gpu_batch)
		(while (= 0 (defq ticket (gpu-call +gpu_batch batch (length batch) 0 0 0 0 0))) (task-sleep 500))
		(if (> ticket 0) ticket)))

(defun gpu-run (k buffers uniforms groups)
	; (gpu-run kernel (buffer ...) uniforms (x y z)) -> :t | :nil
	;(gpu-dispatch) and wait for it to be over
	(when (defq ticket (gpu-dispatch k buffers uniforms groups))
		(gpu-take (gpu-wait ticket))
		:t))

;;;;;;;;;;;
; triangles
;;;;;;;;;;;

(defun gpu-pair (vertex fragment layout)
	; (gpu-pair vertex fragment layout) -> :nil | pair
	;a vertex shader and a pixel shader that draw triangles, MSL text or
	;SPIR-V modules, of the language (gpu-format) says, their functions
	;vertex_main and fragment_main. layout is a str, a byte each: how many
	;attrs a vertex has, the cull, one of +cull, and the bits of +gpu_way
	;over it, how many floats each attr is, how many pictures
	;the pixel shader reads from, how many of the attrs are an instance's,
	;and a bit for each picture it reads filtered, from its copies each
	;half the size, (gpu-picture), 2 bytes, and how many buffers it reads. It is built on a thread of the
	;host, a (gpu-draw) with it gives 0 till it is
	(if (> (defq p (gpu-call +gpu_pair_create vertex (length vertex) fragment (length fragment) layout 0 0)) 0) p))

(defun gpu-pair-free (p)
	; (gpu-pair-free pair) -> :nil
	(gpu-call +gpu_pair_destroy p 0 0 0 0 0 0) :nil)

(defun gpu-mesh (verts)
	; (gpu-mesh verts) -> :nil | mesh
	;the vertices of a mesh, kept on the GPU as floats. verts is a floats
	;or its bytes, the attrs of a vertex one after another
	(if (> (defq m (gpu-call +gpu_mesh_create verts (gpu-bytes verts) 0 0 0 0 0)) 0) m))

(defun gpu-mesh-free (m)
	; (gpu-mesh-free mesh) -> :nil
	(gpu-call +gpu_mesh_destroy m 0 0 0 0 0 0) :nil)

(defun gpu-picture (pixels width height &optional mips)
	; (gpu-picture pixels width height [mips]) -> :nil | picture
	;a picture a pixel shader reads from, a copy on the GPU of width by
	;height pixels of 32 bits, as a pixmap has them, the top row first.
	;pixels is a str of them, or a buf they are the block of. With mips
	;the GPU makes copies of it each half the size, down to a pixel, for a
	;pair that reads it filtered, (gpu-pair)
	(if (> (defq p (gpu-call +gpu_picture_create pixels width height (if mips 1 0) 0 0 0)) 0) p))

(defun gpu-picture-free (p)
	; (gpu-picture-free picture) -> :nil
	(gpu-call +gpu_picture_destroy p 0 0 0 0 0 0) :nil)

(defun gpu-target (width height)
	; (gpu-target width height) -> :nil | target
	;a target of this node's GPU to draw triangles into, with its depth
	;buffer, and what is drawn is read back from it
	(if (> (defq target (gpu-call +gpu_target_create width height 0 0 0 0 0)) 0) target))

(defun gpu-target-free (target)
	; (gpu-target-free target) -> :nil
	(gpu-call +gpu_target_destroy target 0 0 0 0 0 0) :nil)

(defun gpu-pad8 (block)
	;a block made up to a whole 8 bytes
	(cat block (slice (const (char 0 8)) 0 (- (logand (+ (length block) 7) -8) (length block)))))

(defun gpu-draw-frame (draws)
	; (gpu-draw-frame draws) -> str
	;a frame of triangles as (gpu-draw) takes it. draws is a list of (pair
	;mesh vblock pblock [pictures inst]): a pair, a mesh, the blocks of the
	;inputs of the pair's two shaders, a list of the pictures its pixel
	;shader reads from, in the order it has them, as many as it has, then
	;the buffers it reads, each a (gpu-buffer) that draws, and
	;for a pair with instance attrs, (definstance), the mesh of the
	;instances, each drawn as all of the mesh. A list of meshes, and one
	;as long of their instances, 0 for none, is a draw of each, all else
	;of them the same. It is not moved, (gpu-frame-jitter)
	(defq count 0 body (map (lambda ((pair mesh vblock pblock &optional pictures inst))
			;a shader with no inputs still has a block, of nothing
			(if (empty? vblock) (setq vblock (const (char 0 8))))
			(if (empty? pblock) (setq pblock (const (char 0 8))))
			(defq head (char pair 8) sizes (cat (char (length vblock) 8) (char (length pblock) 8))
				blocks (apply (const cat) (cat (list (gpu-pad8 vblock) (gpu-pad8 pblock)) (map (# (char %0 8)) (ifn pictures '())))))
			(cond
				((list? mesh)
					(setq count (+ count (length mesh)))
					(apply (const cat) (map (# (cat head (char %0 8) sizes (char %1 8) blocks)) mesh inst)))
				(:t (++ count)
					(cat head (char mesh 8) sizes (char (ifn inst 0) 8) blocks)))) draws))
	(apply (const cat) (cat (list (char count 8) (const (char 0 8))) body)))

(defun gpu-frame-jitter (frame jx jy)
	; (gpu-frame-jitter frame jx jy) -> str
	;the frame moved jx and jy of a pixel, x right and y up, ints of 16.16:
	;the viewport moved so, and a pixel shader told it, (jitter). The same
	;frame given again, a sub-frame of it, without making it again: it is that
	;very frame, written on, as (gpu-draw) keeps nothing of one
	(set-int (set-int frame 8 jx) 12 jy))

(defun gpu-draw (target frame &optional gui y y1)
	; (gpu-draw target frame [gui y y1]) -> 0 | :nil | ticket
	;a frame of triangles, of (gpu-draw-frame), drawn into a target, cleared
	;first, what is nearest is what is seen. The target is one of
	;(gpu-target), and a ticket is given: (gpu-take-pixels) has what was
	;drawn. With gui the target is the handle of a texture of the GUI, on
	;the node that has it, the frame is drawn into it where it is, and its
	;ticket has no pixels: (gpu-wait) says when the GPU is done with it,
	;(gpu-take) lets it go. With gui :keep the target is one of
	;(gpu-target) and what is drawn is kept in it, on the GPU, for the draws
	;after to name as a picture, the target itself: nothing is read back,
	;(gpu-wait) says when it is over, (gpu-take) lets it go. 0 is nothing drawn, a pair is still
	;being built, or the GUI's texture is not to be drawn into yet: try
	;again. :nil is a frame that can not be drawn, a pair that did not
	;build, a target that is not one, a node with no GPU. A frame of flat
	;pairs, (shader-gpu-pair), can be drawn the rows y to y1 of it only,
	;the rest of the target left as it was: a slow GPU is given a long
	;frame some rows at a time, and the GUI, drawn by the same GPU, has its
	;turn between
	(defq out (gpu-call +gpu_draw target frame (length frame) (cond ((eql gui :keep) +gpu_into_keep) (gui +gpu_into_gui) (+gpu_into_target)) (ifn y 0) (ifn y1 0) 0))
	(cond
		((= out 0) 0)
		((< out 0) :nil)
		(out)))

(defun gpu-take-pixels (ticket len &optional block at)
	; (gpu-take-pixels ticket len [buf at]) -> str | buf
	;what a (gpu-draw) into a target of this node drew, once it is over:
	;len bytes of it, the pixels of 32 bits, the top row first, as a new
	;str, or into the block of a buf from at on, with no copy between.
	;The ticket is let go of. They must fit, or it throws
	(defq at (ifn at 0))
	(and block (not (<= 0 at (+ at len) (buf-size block)))
		(throw "A read past the end of a buf !" (list at len)))
	(gpu-wait ticket)
	(defq data (ifn block (str-alloc len)))
	(gpu-call +gpu_take ticket data len at 0 0 0)
	data)

;module
(export-symbols '(gpu-call gpu-format gpu-buffer gpu-buffer-free gpu-bytes gpu-write gpu-read gpu-read-ask gpu-read-had gpu-notify gpu-wait gpu-take
		gpu-kernel gpu-kernel-free gpu-dispatch gpu-batched gpu-batch gpu-run
		gpu-pair gpu-pair-free gpu-mesh gpu-mesh-free gpu-picture gpu-picture-free
		gpu-target gpu-target-free gpu-draw-frame gpu-frame-jitter gpu-draw gpu-take-pixels))
(env-pop)
