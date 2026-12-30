;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Triangles drawn with no GPU, a strip of the frame at a time, by
; the nodes.
;
; The app has a Jobs object, lib/task/jobs.inc, of the child here, and
; gives it a strip of the frame as a job, (shader-strip). The child has
; the two shaders as native code, the VP back end, and draws the strip
; straight onto the app's pixels, which are in shared memory that it
; can reach, (canvas-shared), with a depth buffer of its own for just
; those rows.
;
; A job says what is drawn, a list of meshes, each by a number, with
; the inputs of the two shaders for it. It does not carry the meshes.
; A child that has not got one asks the app for it, the once, at a
; mailbox the app gives, and the app answers with (shader-mesh-send).
; So a frame is a few small messages, however big the meshes are.
;
; Nor does it carry the pictures a pixel shader reads from, its
; textures. Each is in shared memory, as the pixels of the frame are,
; and is named by its key and its size, (shader-strip-texture). A child
; finds it by them, the once. So there is the one copy of a picture on
; the machine, however many nodes draw with it, and so with the buffers
; it reads, each a :buf, (shader-strip-buffer), Chris: "If we have
; shared memory pixmaps, why do we need the texture on all children ?"
;
; The GPU's side is the same job to a farm of one, the child
; +shader_tris_gpu_child, given the whole frame as its strip. It has the
; two shaders as a pair on the GPU of its node, lib/gpu/render.inc, and
; finds for itself how the frame gets to the app. On the node that has
; the GUI its GPU is the GUI's, and it draws straight into the texture
; of the app's canvas, which the job names, (canvas-target), nothing is
; copied. Anywhere else it draws to a target of its own, and reads that
; back onto the app's pixels in shared memory. Its answer says which.
;
; A frame for the GPU's child may have passes before it: draws into a
; target of the child's own that it keeps, on the GPU, by a name, read by
; the frame's draws as a picture named "p " and that name. The sun's map
; is drawn so, nothing read back, lib/gpu/sun.inc. The CPU's children
; have no passes, a frame with them is the GPU's only.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/jobs.inc")
(import "./shader.inc")
(import "./drawn.inc")
;shader-strip-texture takes a canvas, its field is needed as it is defined:
;a child that had only gui/pixmap/lisp.inc had none, an error that was
;passed over
(import "gui/canvas/lisp.inc")
(import "class/buf/lisp.inc")

(defq +shader_tris_child "lib/gpu/tris_child.lisp"
	+shader_tris_gpu_child "lib/gpu/tris_gpu_child.lisp")

;a strip for a child to draw. Where it asks for a mesh, the key of the
;shared pixels, the texture of the app's canvas as the GUI of the app's
;node has it, 0 if there is none, the size of the frame, the rows, the
;cull, one of +cull, the color its rows are filled with before it is drawn,
;-1 for none, then the paths of the vertex and pixel shader files, then
;the draws. A strip filled first is drawn the same however often it is
;drawn: one given again to another child, its own slow to answer, is
(structure +strip +job_size
	(netid ask)
	(long shared target fill)
	(uint width height y y1 cull vfile_length pfile_length draws passes carried)
	(offset files))

;a pass, after the draws: the name of the target it is drawn into, its
;size, the cull, how many draws, how far all of it is moved, a part of a
;pixel, x right and y up, 16.16, its jitter, and 1 if it is the draws of
;the pass before, given again, moved, with none of its own; then the name,
;then its draws, as a strip's, each with the files of its own pair
(structure +strip_pass 0
	(uint name_length width height cull draws)
	(int jitter_x jitter_y)
	(uint same)
	(offset name))

;a draw, the number of the mesh, and of the mesh of its instances, -1 for
;none, (definstance), the rows of the frame it may be on, its own cull,
;one of +cull, or +cull_strips for the strip's or the pass's, then
;the inputs blocks of the two shaders, then the textures of the pixel
;shader, in the order it has them, a line each, its key, its width and
;its height, then the files of a vertex and a pixel shader of its own, a
;line each, if it is not drawn with the strip's. The instances it carries
;itself, if it does, are ilength bytes at iat of the carried bytes of the
;strip, which are after its files, before its draws. same is 1 if all of it
;is the draw before's of its list but the mesh and the instances: it has
;nothing after it but its run, and every length 0. A run is more draws that
;are this one but for the mesh and the instances, more of them, each the
;two numbers, longs, after all else of it: given to the GPU's child alone.
;A child whose strip is
;none of those rows does nothing for it, it does not even place its
;vertices
(structure +strip_draw 0
	(long mesh inst)
	(uint vblock_length pblock_length y y1 tfiles_length sfiles_length ilength iat cull same more)
	(offset blocks))

;a draw's cull that says it has none of its own, the strip's or the pass's
;is, and each of +cull, in its order, as (shader-gpu-pair) and
;(shader-vp-draw-tris) take it, what (strip-cull) made it of
(defq +cull_strips 255 +cull_words ''(:nil :t :front :flat))

;a draw that is the one before but for its mesh and its instances, copied
;for each and those put in
(defq +strip_alike (setf-> (str-alloc +strip_draw_size) (+strip_draw_vblock_length 0) (+strip_draw_pblock_length 0)
	(+strip_draw_y 0) (+strip_draw_y1 0) (+strip_draw_tfiles_length 0) (+strip_draw_sfiles_length 0)
	(+strip_draw_cull +cull_strips) (+strip_draw_same 1) (+strip_draw_more 0)))

;its answer, the first row, and how it was drawn, one of +drawn
(structure +strip_reply +job_reply_size
	(uint y drawn))

;a pass's jitter, of a pixel, as an int of 16.16
(defq +strip_jitter_one (n2d 65536))

;a child asks for a mesh, where to send it, and its number
(structure +strip_ask 0
	(netid reply)
	(long mesh))

(defun strip-cull (cull)
	;:nil or :none none, :front those that face us, :flat none and with no
	;depth, any other those that face away
	(cond ((or (not cull) (eql cull :none)) +cull_none) ((eql cull :front) +cull_front) ((eql cull :flat) +cull_flat) (+cull_back)))

(defun strip-carry (inst)
	;where the instances a draw carries are in those of its job, (offset
	;length): a floats of them or its bytes, put there the once however
	;many draws of the job have them, a thing drawn in the frame and in
	;each map of its light. Of (shader-strip), whose lists these are
	(unless (defq i (find inst carried_of))
		(defq bytes (if (str? inst) inst (shader-verts-str inst)) i (length carried_of))
		(push carried_of inst) (push carried bytes)
		(push carried_at (list carried_len (length bytes)))
		(setq carried_len (+ carried_len (length bytes))))
	(elem-get carried_at i))

(defun strip-draws (draws height)
	;the draws of a strip, or of a pass, each as +strip_draw and its blocks
	;and names, and its own cull if it says one, :none to draw every
	;triangle of an open mesh in a frame that culls. One that is the draw
	;before but for its mesh and its instances says so, and no more; and
	;the run of one, (mesh inst run), a nums of the meshes and instances of
	;those after that are the same, is put after it
	(defq last_of :nil)
	(map (lambda ((mesh &rest of))
			(defq inst -1 iat 0 ilen 0 run :nil more 0 pairs "")
			(if (list? mesh) (bind '(mesh inst &optional run) mesh))
			(when (and run (> (length run) 0))
				(setq more (/ (length run) 2) pairs (str-alloc (* (length run) +long_size)))
				(obj-set pairs +str_data (length pairs) run))
			;instances the draw carries itself, not a mesh of them by its
			;number
			(unless (num? inst)
				(bind '(iat ilen) (strip-carry inst))
				(setq inst -1))
			(cond
				((and last_of (= (length of) (length last_of)) (every (const eql) of last_of))
					(defq head (setf-> (cat +strip_alike) (+strip_draw_mesh mesh) (+strip_draw_inst inst)
						(+strip_draw_ilength ilen) (+strip_draw_iat iat) (+strip_draw_more more)))
					(if (> more 0) (cat head pairs) head))
				(:t (setq last_of of)
					(bind '(vblock pblock &optional dy dy1 tlist slist dcull) of)
					(defq tfiles (join (ifn tlist '()) "\n") sfiles (join (ifn slist '()) "\n"))
					(cat (setf-> (str-alloc +strip_draw_size)
							(+strip_draw_mesh mesh) (+strip_draw_inst inst)
							(+strip_draw_vblock_length (length vblock))
							(+strip_draw_pblock_length (length pblock))
							(+strip_draw_y (max 0 (ifn dy 0)))
							(+strip_draw_y1 (max 0 (ifn dy1 height)))
							(+strip_draw_tfiles_length (length tfiles))
							(+strip_draw_sfiles_length (length sfiles))
							(+strip_draw_ilength ilen) (+strip_draw_iat iat)
							(+strip_draw_cull (if dcull (strip-cull dcull) +cull_strips))
							(+strip_draw_same 0) (+strip_draw_more more))
						vblock pblock tfiles sfiles pairs)))) draws))

(defun shader-strip (vfile pfile ask shared width height y y1 cull draws &optional target fill_argb passes)
	; (shader-strip vfile pfile ask shared width height y y1 cull draws [target fill_argb passes]) -> job
	;the job for rows y to y1 of a frame of that width and height. ask
	;is the mailbox a child asks for a mesh at, shared the key of the
	;pixels, (canvas-key). draws is a list of (mesh vblock pblock [y y1
	;tfiles sfiles]), the number of a mesh, or (mesh inst), that and the
	;number of the mesh of its instances, (definstance), the blocks of (shader-pack) for
	;the two shaders, the rows of the frame the mesh may be on, if the app
	;knows, all of them if not, a list of the textures of the pixel
	;shader, if it has any, in the order it has them, each of
	;(shader-strip-texture), then its buffers, each of
	;(shader-strip-buffer), and the files of a vertex and a pixel shader
	;of its own, a list of the two, for a thing that is not drawn with
	;vfile and pfile: they have the inputs those have. A draw's instances
	;may be carried by the draw itself, (mesh floats), each frame, a thing
	;that moves, in place of the number of a mesh of them. target is of (canvas-target), for the GPU's
	;child: it draws there if it is on the node the ask mailbox is of.
	;fill_argb is the color a child of the CPU fills the rows with first, the
	;color the frame is cleared to: a translucent thing drawn twice over a
	;strip not filled first is laid over itself. passes, for the GPU's
	;child, is a list of (name width height cull draws [jitter]), each
	;drawn before the frame into a target the child keeps by name, its
	;draws as draws are, each with files of its own; a draw of the frame
	;names it as a picture "p " and the name. draws :same is those of the
	;pass before, not sent again, and jitter, (dx dy) doubles, moves all
	;of the pass a part of a pixel, (jitter), a sub-frame
	(defq carried (list) carried_of (list) carried_at (list) carried_len 0
		body (apply (const cat) (cat (list (strip-draws draws height))
			(map (lambda ((name pw ph pcull pdraws &optional jitter))
					(defq same (eql pdraws :same) pdraws (if same '() pdraws))
					(cat (list (setf-> (str-alloc +strip_pass_size)
							(+strip_pass_name_length (length name)) (+strip_pass_width pw) (+strip_pass_height ph)
							(+strip_pass_cull (strip-cull pcull)) (+strip_pass_draws (length pdraws))
							(+strip_pass_jitter_x (if jitter (n2i (* (first jitter) +strip_jitter_one)) 0))
							(+strip_pass_jitter_y (if jitter (n2i (* (second jitter) +strip_jitter_one)) 0))
							(+strip_pass_same (if same 1 0))) name)
						(strip-draws pdraws ph)))
				(ifn passes '())))))
	(apply (const cat) (cat (list (setf-> (str-alloc +strip_size)
					(+strip_ask ask) (+strip_shared shared) (+strip_target (ifn target 0)) (+strip_fill (ifn fill_argb -1))
					(+strip_width width) (+strip_height height) (+strip_y y) (+strip_y1 y1)
					(+strip_cull (strip-cull cull))
					(+strip_vfile_length (length vfile)) (+strip_pfile_length (length pfile))
					(+strip_draws (length draws)) (+strip_passes (length (ifn passes '())))
					(+strip_carried carried_len)) vfile pfile) carried body)))

(defun shader-strip-texture (canvas)
	; (shader-strip-texture canvas) -> :nil | str
	;a picture as a strip names it, for a canvas whose pixels are in
	;shared memory, (canvas-shared). :nil if they are not, the children
	;of a farm can not reach them. A picture drawn again, the sun's map,
	;lib/gpu/sun.inc, has the generation of it, its :picture_gen, after,
	;one more each time, and the GPU's child copies it to the GPU afresh
	(and (defq pixmap (getf canvas +canvas_pixmap 0)) (/= (defq key (pixmap-key pixmap)) 0)
		(str key " " (getf pixmap +pixmap_width 0) " " (getf pixmap +pixmap_height 0)
			(if (defq gen (get :picture_gen canvas)) (cat " " (str gen)) ""))))

(defq +strip_buffer "b ")

(defun shader-strip-buffer (data gen)
	; (shader-strip-buffer buf gen) -> str
	;a buffer of a pixel shader as a strip names it, for a :buf, a block of
	;shared memory. gen is one more each time what is in it changes, and
	;the GPU's child copies it to the GPU afresh. It is not to be changed
	;while a frame that names it is still to be drawn
	(join (list "b" (str (buf-key data)) (str (buf-size data)) (str gen)) " "))

(defun strip-buffer? (named)
	; (strip-buffer? named) -> :t | :nil
	(starts-with +strip_buffer named))

(defun shader-strip-picture (canvas)
	; (shader-strip-picture canvas) -> canvas
	;a picture the children of a farm can read, a canvas of the same
	;pixels in shared memory, in place of one whose pixels are its own,
	;before its (:swap). The canvas given if they are shared already, or
	;the host has no shared memory
	(defq pixmap (getf canvas +canvas_pixmap 0))
	(cond
		((/= (pixmap-key pixmap) 0) canvas)
		((defq shared (canvas-shared (getf pixmap +pixmap_width 0) (getf pixmap +pixmap_height 0) 1))
			(defq stream (memory-stream))
			(pixmap-write pixmap stream 32)
			(stream-seek stream 0 +from_start)
			(pixmap-read (getf shared +canvas_pixmap 0) stream 32)
			shared)
		(canvas)))

(defun shader-picture (file &optional side)
	; (shader-picture file [side]) -> canvas
	;a picture file for a shader to read, its pixels in shared memory if the
	;host has it, so the nodes that draw a strip each all read the one copy,
	;(shader-strip-picture); rescaled to a square of side pixels if that is
	;given, as a GPU likes a picture best
	(defq canvas (canvas-load file (+ +load_flag_noswap +load_flag_nodes)))
	(when side
		(defq square (Canvas side side))
		(. square :resize canvas)
		(setq canvas square))
	(. (shader-strip-picture canvas) :swap +swap_write))

;how many floats a vertex of a vertex shader is, of its vertex attrs, and
;an instance, of its instance attrs, (definstance)
(defun shader-vertex-floats (vertex)
	(reduce (# (+ %0 (shader-size (second %1)))) (shader-vertex-attrs vertex) 0))

(defun shader-instance-floats (vertex)
	(reduce (# (+ %0 (shader-size (second %1)))) (shader-instances vertex) 0))

(defun shader-instance-expand (vertex verts inst)
	; (shader-instance-expand vertex verts inst) -> floats
	;a mesh of a vertex shader with instance attrs, (definstance), and the
	;mesh of its instances, as one mesh, every vertex of it for each
	;instance in turn with that instance's after it: what the nodes draw,
	;the native code reading a vertex's attrs and an instance's as one,
	;where a GPU draws the mesh once for each instance
	(defq vs (shader-vertex-floats vertex) is (shader-instance-floats vertex)
		nv (if (> vs 0) (/ (length verts) vs) 0) ni (if (> is 0) (/ (length inst) is) 0) parts (list))
	(times ni
		(defq one (slice inst (* (!) is) (* (inc (!)) is)))
		(times nv (push parts (slice verts (* (!) vs) (* (inc (!)) vs)) one)))
	(if (empty? parts) (floats) (apply (const cat) parts)))

(defun shader-mesh-send (msg verts)
	; (shader-mesh-send msg verts)
	;answer a child that asked for a mesh, msg is what came to the ask
	;mailbox, verts the vertices of the mesh as a str, (shader-verts-str)
	(mail-send (getf msg +strip_ask_reply) verts))
