;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Frames for an app, by the GPU or by the nodes.
;
; An app has a (Render-shade) of its canvas and a pixel shader file, and
; gives it a frame, the inputs of the shader. Or a (Render-tris) of its
; canvas and a pair of shader files, tells it its meshes, and gives it a
; frame, a list of what is drawn. Or a (Render-work) of its canvas and
; children of its own, and says what the jobs of a frame are.
; How the frame is made is this object's: by the GPU, a farm of one on
; the app's own node, which draws straight into the canvas's texture
; where the node has the GUI and reads the frame back where it has not;
; or by the CPU, a strip of the frame by each node of the machine; or
; here, in the app's own task, when neither can be. docs/ai_digest/
; render_farm.md is the model, lib/gpu/tris.inc the job and the children.
;
; The app reads its mail with (. render :read select before), which reads
; the render's own mailboxes with the app's and deals with what comes to
; them, and calls (. render :tick) from its timer.
;
; An app whose scene is another library's has it tell the render what it
; knows, as properties of the render: :mesh_fn, (lambda (id)) the vertices
; of a mesh, a str, asked the first time it is wanted; :here_fn, (lambda
; (canvas draws)) a frame drawn in this task, for when no farm can; and
; :clear, what a frame of the nodes is filled with first. Its draws are
; then as (shader-strip) takes them, the blocks already made.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./vp.inc")
(import "./compute.inc")
(import "./tris.inc")
(import "./shade.inc")

;module
(env-push)

(enums +rt_mbox 0
	(enum task reply ask parked_task parked_reply))

;the patience of a farm: a strip may wait seconds for its node on a busy
;machine, the GPU's first frame waits for its pair to be built. And how
;long with no frame given before a farm is let go of, its work has
;stopped: less than the time a child waits for work before it goes
(defq +cpu_timeout (* 60 +second) +gpu_timeout (* 30 +second) +tick_rate 30
	+stale (* 3 +second)
	;how long the GPU's first frame is waited for before the frames are the
	;CPU's while it gets ready: a driver can take seconds to build a shader
	;the first time, 20 on the Pi, and the M4 takes a few ms
	+gpu_warm +second
	;how long after the GPU gave no frame, for a kind whose frames are only the GPU's, one is given it again
	+gpu_again (/ +second 10)
	;pairs got ready before they are drawn, (:ready): how many at once for
	;each node of the machine, each built on a thread of the host's, the target they are drawn into, that
	;nothing reads, how big that is, a picture there is none of, and the
	;first of the numbers of their meshes, past any an app has
	+ready_most 4 +ready_pass "ready" +ready_size 8 +ready_picture "p ready none" +ready_buffer "b 0 16 0" +ready_mesh 0x7f000000)

(defun mesh-of (id)
	; (mesh-of id) -> :nil | (verts tris packed)
	;a mesh by its number: its vertices, a floats,
	;the triangles of them taken three at a time, how many vertices there
	;are till they are wanted, (mesh-tris), and its bytes if they have
	;been made. One the app has not told of is asked of its :mesh_fn
	(defq meshes (get :meshes this))
	(unless (defq m (. meshes :find id))
		(and (defq fn (get :mesh_fn this)) (defq verts (fn id))
			(defq singles (shader-verts verts))
			(. meshes :insert id (setq m (list singles (sv-verts-count singles (get :stride this))
				(if (str? verts) verts))))))
	m)

(defun mesh-tris (m)
	; (mesh-tris m) -> nums
	;the triangles of a mesh, its vertices three at a time, made when first
	;wanted: only a frame drawn in this task wants them, a child has its own
	(if (num? (defq tris (second m)))
		(elem-set m 1 (setq tris (shader-vp-order tris))))
	tris)

(defun farm-end ()
	;the farm let go of, its work has stopped, and the GPU's if it was set
	;aside while it got ready
	(defq mboxes (get :mboxes this))
	(def this :jobs (jobs-end (get :jobs this) mboxes +rt_mbox_task +rt_mbox_reply)
		:parked (jobs-end (get :parked this) mboxes +rt_mbox_parked_task +rt_mbox_parked_reply)
		:kind :nil :ready :nil :out :nil :standby :nil :standby_out :nil))

(defun gpu-park ()
	;the GPU's first frame is still out after a while: its child is getting
	;its shader ready. It is set aside, on mailboxes of its own, and goes on
	;with that; the frames are the CPU's meanwhile, from the next
	(defq mboxes (get :mboxes this))
	(elem-set mboxes +rt_mbox_parked_task (elem-get mboxes +rt_mbox_task))
	(elem-set mboxes +rt_mbox_parked_reply (elem-get mboxes +rt_mbox_reply))
	(elem-set mboxes +rt_mbox_task (mail-mbox))
	(elem-set mboxes +rt_mbox_reply (mail-mbox))
	(def this :parked (get :jobs this) :jobs :nil :kind :nil :ready :nil :out :nil))

(defun gpu-standby ()
	;the frames are to be the CPU's, but its farm is not yet made, nor its
	;children ready, which can take seconds: the GPU's farm, that draws, is
	;set aside as (gpu-park) has it, and goes on drawing them till they are,
	;(standby-end). A frame it has out is still its own
	(defq out (get :out this))
	(gpu-park)
	(def this :standby :t :standby_out out))

(defun unpark ()
	;the GPU's farm that was set aside is the farm again, on its mailboxes,
	;the CPU's let go of, not it, (farm-end) would end both
	(defq mboxes (get :mboxes this))
	(jobs-end (get :jobs this) mboxes +rt_mbox_task +rt_mbox_reply)
	(elem-set mboxes +rt_mbox_task (elem-get mboxes +rt_mbox_parked_task))
	(elem-set mboxes +rt_mbox_reply (elem-get mboxes +rt_mbox_parked_reply))
	(elem-set mboxes +rt_mbox_parked_task (mail-mbox))
	(elem-set mboxes +rt_mbox_parked_reply (mail-mbox))
	(def this :jobs (get :parked this) :kind :gpu :ready :t :parked :nil :standby :nil :gpu_ready :t
		:out (get :standby_out this) :standby_out :nil))

(defun standby-end ()
	;the CPU's children are ready: the GPU that stood in for them is let go
	;of, and a frame it had out is not waited for
	(when (get :standby this)
		(defq mboxes (get :mboxes this))
		(jobs-end (get :parked this) mboxes +rt_mbox_parked_task +rt_mbox_parked_reply)
		(def this :parked :nil :standby :nil :standby_out :nil)))

(defun frame-forget ()
	;a frame that is out is not waited for, and the farm is kept: what its
	;children still answer goes to the mailbox it was asked for with, let
	;go of. But a farm of the CPU that has not yet said it is ready is let
	;go of, that word would be lost too
	(defq jobs (get :jobs this) mboxes (get :mboxes this))
	(cond
		((not jobs))
		((and (eql (get :kind this) :cpu) (not (get :ready this))) (farm-end))
		(:t (elem-set mboxes +rt_mbox_reply (mail-mbox))
			(. jobs :reply_to (elem-get mboxes +rt_mbox_reply))))
	(def this :out :nil :standby_out :nil :lost_at :nil))

(defun same-size? (a b)
	; (same-size? a b) -> :nil | :t
	;two sizes, (width height), the same: lists of them, as a canvas's
	;:constraint is, are not (eql) one another
	(and a b (= (first a) (first b)) (= (second a) (second b))))

(defun back ()
	; (back) -> canvas
	;the canvas the GPU draws a frame into, off the screen, the size the
	;app's is shown at: a frame is put on show when it is whole, the two
	;exchange their textures, (whole), so what is shown is never a frame
	;part drawn, nor a texture nothing has been drawn into yet. Only ever
	;shown, +canvas_flag_free, it has no pixmap, the GPU never wants one.
	;Kept, and made again only when the size changes: two textures, the
	;one on show and this, change places each frame, none made or let go
	;of per frame
	(defq size (. (get :canvas this) :constraint))
	(unless (and (get :back this) (same-size? size (get :back_size this)))
		(def this :back (Canvas (first size) (second size) 1 +canvas_flag_free) :back_size size))
	(get :back this))

(defun own-pixels? ()
	; (own-pixels?) -> :nil | :t
	;the render's own pixels, not the app's canvas's: a canvas made with
	;+canvas_flag_free, only ever shown, has no pixmap. Any other canvas
	;has its own, and the app may read them or draw on them
	(not (getf (get :canvas this) +canvas_pixmap 0)))

(defun frame-size ()
	; (frame-size) -> (width height)
	;a frame in pixels, the app's canvas at its scale
	(defq canvas (get :canvas this) scale (getf canvas +canvas_scale 0))
	(map (# (* %0 scale)) (. canvas :constraint)))

(defun pixels ()
	; (pixels) -> canvas
	;the canvas a frame not drawn straight into a texture by the GPU is
	;drawn on: the app's own, or for a canvas that is only shown,
	;(own-pixels?), the render's, made when such a frame is drawn and let
	;go of when the GPU has the frames, its pixels shared for the nodes to
	;draw on, so the app's canvas keeps no pixmap of its own, (whole)
	(cond
		((not (own-pixels?)) (get :canvas this))
		(:t (defq canvas (get :canvas this) scale (getf canvas +canvas_scale 0) size (. canvas :constraint))
			(unless (and (get :pixels this) (same-size? size (get :pixels_size this)))
				(def this :pixels (ifn (canvas-shared (first size) (second size) scale)
						(Canvas (first size) (second size) scale))
					:pixels_size size))
			(get :pixels this))))

(defun show-pixels ()
	;the pixels drawn shown: on the app's own canvas, or the render's given
	;to it, the two exchanging their textures as a frame of the GPU's is
	(defq p (. (pixels) :swap +swap_write))
	(unless (eql p (get :canvas this)) (. (get :canvas this) :exchange p)))

(defun whole (how)
	;a frame is whole, and is shown as it was made: one the GPU drew is on
	;the back canvas, which gives the app's what it has
	(defq canvas (get :canvas this))
	(cond
		((not canvas))
		;the texture put off show is the back's now, the next frame drawn
		;into it, (back)
		((= how +drawn_texture) (. canvas :exchange (get :back this))
			;the GPU has the frames: the render's pixels let go of, unless
			;the GPU only stands in for the nodes
			(unless (or (get :standby this) (get :parked this)) (def this :pixels :nil)))
		((show-pixels)))
	(def this :out :nil :lost 0 :lost_at :nil :took (- (pii-time) (get :began this))
		:how (cond ((= how +drawn_texture) :gpu) ((eql (get :kind this) :gpu) :gpu_copy) (:t :farm)))
	(if (eql (get :kind this) :gpu) (def this :gpu_ready :t))
	:t)

(defun parked-mail (idx msg drawn)
	; (parked-mail idx msg drawn) -> :nil | :t
	;mail of the GPU's farm that was set aside, drawn the offset of the uint
	;of its answer that says how, a +drawn. When its
	;frame is answered the GPU is ready: the CPU's farm is let go of, the
	;GPU's is the farm again, and the next frame is its. :t then, the app
	;may give it. A GPU that has none after all leaves the frames the CPU's
	(defq parked (get :parked this) mboxes (get :mboxes this))
	(cond
		((not parked) :nil)
		((= idx +rt_mbox_parked_task) (. parked :launched msg) :nil)
		((not (. parked :answered msg)) :nil)
		((= (get-uint msg drawn) +drawn_none)
			(jobs-end parked mboxes +rt_mbox_parked_task +rt_mbox_parked_reply)
			(def this :parked :nil :standby :nil :standby_out :nil :no_gpu :t :mode :cpu)
			:nil)
		;a frame of the GPU that stands in for the CPU's farm: shown as a
		;frame of the GPU is, and the CPU's still to come. Its frame is
		;:standby_out, not :out, which is the CPU's farm's
		((get :standby this)
			(whole (get-uint msg drawn))
			(def this :standby_out :nil :how :gpu)
			:t)
		(:t (unpark) (def this :out :nil) :t)))

(defun runs-out (draws)
	; (runs-out draws) -> draws
	;each of a run a draw of its own, for the nodes
	(reduce (lambda (out draw)
			(bind '(id &rest of) draw)
			(cond
				((and (list? id) (> (length id) 2))
					(bind '(mesh inst run) id)
					(each (# (push out (cat (list (list (first %0) (second %0))) of))) (partition (cat (nums mesh inst) run) 2)))
				((push out draw)))
			out) draws (list)))

(defun strips (draws rows)
	;a job for each child of the CPU's farm, a strip of the frame, or with
	;no rows a job of nothing, which has a child fetch every mesh and
	;picture and say it is ready
	(defq jobs (get :jobs this) count (. jobs :size) pixmap (getf (pixels) +canvas_pixmap 0)
		w (getf pixmap +pixmap_width 0) h (getf pixmap +pixmap_height 0))
	(. jobs :add (map! (lambda () (shader-strip (get :vfile this) (get :pfile this)
					(elem-get (get :mboxes this) +rt_mbox_ask) (canvas-key (pixels)) w h
					(if rows (/ (* (!) h) count) 0) (if rows (/ (* (inc (!)) h) count) 0)
					(get :cull this) draws :nil (get :clear this))) '() 0 count)))

(defclass Render (canvas) :nil
	; (Render canvas) -> render
	;what every kind of render has: the canvas, the mode, the farm there is
	;and its life, and the mail of it. A kind adds what a frame is, (:frame),
	;and what an answer of its children says, (:mail). It starts on the GPU
	;if this node has one
	(defq has_gpu (> (gpu-format) +gpu_code_none))
	(def this :canvas canvas
		:mboxes (list (mail-mbox) (mail-mbox) (mail-mbox) (mail-mbox) (mail-mbox))
		:mode (if has_gpu :gpu :cpu) :no_gpu (not has_gpu) :no_farm :nil
		;the farm there is, of which kind, :gpu or :cpu, its children have
		;said they are ready, a frame is out with it
		:jobs :nil :kind :nil :ready :nil :out :nil :back :nil :back_size :nil
		;the render's own pixels, (pixels), for a canvas that is only shown
		:pixels :nil :pixels_size :nil
		;what a frame of the nodes is filled with first, how long they are
		;waited for, what a part of a frame is called, and is a frame shown
		;as it fills
		:clear +argb_black :patience +cpu_timeout :part "strip" :partial :nil
		;how long the GPU's child is waited for, and how long with no frame
		;given before a farm is let go of, :nil never, the app does it
		:gpu_patience +gpu_timeout :idle +stale
		;a kind whose GPU is set aside while it gets ready, (gpu-park), how
		;long its first frame is waited for first, the GPU's farm so set
		;aside, and has the GPU drawn a frame yet
		:parks :nil :gpu_warm +gpu_warm :parked :nil :gpu_ready :nil
		;a kind whose GPU stands in for the CPU's farm till its children are
		;ready, (gpu-standby), and does it now
		:standbys :nil :standby :nil :standby_out :nil
		;are the frames the GPU's or none, a 3D app's, (hold-ready): one it does not
		;give is asked of it again, where the CPU has them for good of any other. How many
		;it has not given, one after another, and when the last was
		:gpu_only :nil :lost 0 :lost_at :nil
		:began 0 :took 0 :last 0 :how :here :ticks 0)

	(defmethod :read (select before)
		; (. render :read select before) -> (idx msg)
		;the next mail of the app's mailboxes, select, or of the render's
		;own, which are read as if they were in select before the one of
		;that index: an app has its timers last, and puts them after these
		;too, so a timer that is always due does not leave them unread.
		;idx is the app's mailbox the mail came to, and msg the mail. :nil
		;for idx is mail of the render's, dealt with: if a frame was out,
		;(:busy) says whether it still is
		(defq mboxes (get :mboxes this)
			all (cat (slice select 0 before) mboxes (slice select before -1))
			idx (mail-select all) msg (mail-read (elem-get all idx)))
		(cond
			((< idx before) (list idx msg))
			((< idx (+ before (length mboxes)))
				(. this :mail (- idx before) msg)
				(list :nil msg))
			((list (- idx (length mboxes)) msg))))

	(defmethod :mode (&optional mode)
		; (. render :mode [mode]) -> :gpu | :cpu
		;how frames are drawn, and with a mode, :gpu or :cpu, how they are
		;to be from the next. The GPU is not to be had on a node with none,
		;or once its child has said it can not
		(when (and mode (nql mode (get :mode this)) (or (nql mode :gpu) (not (get :no_gpu this))))
			(cond
				;to the CPU from a GPU that draws, for a kind that may: the GPU
				;goes on drawing till the CPU's farm is ready, no frames drawn
				;here meanwhile, slow, (gpu-standby)
				((and (eql mode :cpu) (get :standbys this) (eql (get :kind this) :gpu) (get :gpu_ready this))
					(gpu-standby))
				;back to the GPU while it stands in: it is the farm again
				((and (eql mode :gpu) (get :standby this)) (unpark))
				((farm-end)))
			(def this :mode mode))
		(get :mode this))

	(defmethod :canvas (canvas)
		; (. render :canvas canvas) -> render
		;another canvas to draw on from the next frame, the app's was made
		;again, of another size say. A frame that is out for the old one
		;is not waited for. The farm is kept, its children find the pixels
		;and the texture a frame is for from the frame itself
		(frame-forget)
		(def this :canvas canvas :no_farm :nil :back :nil :pixels :nil)
		this)

	(defmethod :busy ()
		; (. render :busy) -> :nil | :t
		;a frame is out with a farm, or with the GPU that stands in for the
		;CPU's, the next is not to be given yet, nor just after the GPU gave none
		(or (get :out this) (get :standby_out this) (and (defq lost_at (get :lost_at this)) (< (- (pii-time) lost_at) +gpu_again))))

	(defmethod :drop ()
		; (. render :drop) -> render
		;a frame that is out is not waited for, the view it was of has
		;gone, and the next may be given at once. The farm is kept
		(frame-forget)
		this)

	(defmethod :tick ()
		; (. render :tick) -> render
		;called from the app's timer: now and then a child that has gone,
		;or been too long, is started again. And a farm that has had no
		;frame for a while is let go of, its work has stopped, the next
		;frame makes a new one
		(defq ticks (% (inc (get :ticks this)) +tick_rate) jobs (get :jobs this))
		(def this :ticks ticks)
		;the GPU's first frame out too long, its shader is not ready yet: the
		;CPU has the frames till it is, that one too, drawn again now, not
		;lost: an app that draws only now and then, the sun's map, waits on
		;that one, and would take it as whole with nothing drawn
		(when (and jobs (get :parks this) (eql (get :kind this) :gpu) (get :out this) (nql (get :out this) :ready) (not (get :gpu_ready this))
				(> (- (pii-time) (get :began this)) (get :gpu_warm this)))
			(gpu-park)
			(. this :frame (get :draws this)))
		;a frame the GPU did not give is given again, for an app that has given no other
		(and (get :lost_at this) (not (. this :busy)) (. this :frame (get :draws this) (get :passes this)))
		(if (defq parked (get :parked this)) (. parked :refresh (get :gpu_patience this)))
		(setq jobs (get :jobs this))
		(and jobs (= ticks 0)
			(. jobs :refresh (if (eql (get :kind this) :gpu) (get :gpu_patience this) (get :patience this))))
		;a frame the nodes are still drawing is shown as far as it has got
		(and jobs (= ticks 0) (get :out this) (get :partial this) (eql (get :kind this) :cpu)
			(show-pixels))
		(and jobs (not (get :out this)) (defq idle (get :idle this))
			(> (- (pii-time) (get :last this)) idle)
			(farm-end))
		this)

	(defmethod :how ()
		; (. render :how) -> str
		;how the last frame was drawn, and how long it took, for a line
		;of status. A frame the GPU drew straight into the canvas's texture
		;has no time said: an app that draws them one after another says
		;its rate
		(defq how (get :how this) lost (get :lost this))
		(cond
			((> lost 0) (cat "the GPU, which gave none of the last " (str lost)))
			((eql how :gpu) "the GPU")
			((cat (cond
					((eql how :gpu_copy) "the GPU, read back")
					((eql how :farm) (cat "native code, a " (get :part this) " each by "
							(str (if (defq jobs (get :jobs this)) (. jobs :size) 0)) " nodes"))
					(:t "native code, on this node"))
				", " (tenths (/ (get :took this) 100)) "ms a frame"))))

	(defmethod :stop ()
		; (. render :stop) -> render
		;the farm let go of, its children told to go, and what it has out
		;not waited for: its work has stopped, or is no longer wanted. The
		;next frame makes a new one, and nothing late comes to it
		(farm-end)
		this)

	(defmethod :close ()
		; (. render :close) -> render
		;the farm let go of, the app is closing
		(farm-end)
		this))

(defun gpu-farm ()
	; (gpu-farm)
	;the GPU's farm there, a child on this node, made if it is not
	(unless (get :jobs this)
		(def this :kind :gpu :jobs (Jobs +shader_tris_gpu_child
				(elem-get (get :mboxes this) +rt_mbox_task) (elem-get (get :mboxes this) +rt_mbox_reply)
				1 :here))))

(defclass Render-tris (canvas vfile pfile &optional cull) (Render canvas)
	; (Render-tris canvas vfile pfile [cull]) -> render
	;frames of triangles on a canvas, drawn with the vertex shader and
	;the pixel shader of those two files. A triangle that faces away is
	;left out, as every mesh is wound so it can be, :front those that face
	;us instead, :none none: a draw of an open mesh says :none for itself,
	;(:frame). :flat is for a picture that is all a pixel shader's, a square
	;over all of it: none, and on the GPU no depth and a sample a pixel, and
	;then each draw of it and of its passes is so. For the nodes to draw,
	;and for the GPU on a node with no GUI, the canvas is one whose pixels
	;are shared, (canvas-shared). It starts on the GPU if this node has
	;one. A draw may name a pair of shader files of its own, for a scene
	;whose things are not all drawn alike, the sky and the land, (:frame)
	(defq vertex (shader-load vfile))
	(def this :canvas canvas :vfile vfile :pfile pfile :cull (if (eql cull :none) :nil (ifn cull :t))
		:vertex vertex :pixel (shader-load pfile) :pipeline :nil
		;how many numbers a vertex is, of the vertex attrs of the vertex shader
		:stride (shader-vertex-floats vertex)
		;the pairs of the draws that have their own, by their two files, and
		;the strides of the meshes that have, by their vertex file
		:pairs (Fmap 7) :strides (Fmap 7)
		;the frame that is out, and the meshes, by their numbers
		:draws :nil :meshes (Fmap 31) :mesh_fn :nil :here_fn :nil
		;the CPU has the frames while the GPU gets its pair ready, and the GPU
		;while the CPU's children get ready
		:parks :t :standbys :t
		;is every frame of the GPU read back onto the canvas's pixels, in
		;shared memory, never drawn straight into its texture: a picture
		;other draws read, the sun's map, lib/gpu/sun.inc
		:readback :nil)

	(defmethod :gpu? ()
		; (. render :gpu?) -> :nil | :t
		;is the next frame the GPU's to draw: only then are passes drawn,
		;(:frame), sub-frames say, lib/gpu/sub_frames.inc
		(and (eql (get :mode this) :gpu) (not (get :no_gpu this)) (not (get :parked this))))

	(defmethod :size ()
		; (. render :size) -> (width height)
		;a frame in pixels, the canvas's at its scale
		(frame-size))

	(defmethod :files ()
		; (. render :files) -> (vfile pfile)
		;the render's own two files, what a draw that names none is drawn
		;with, and a pass's draw must name, a pass having no pair of its own
		(list (get :vfile this) (get :pfile this)))

	(defmethod :pair (files)
		; (. render :pair files) -> (vertex pixel [pipeline])
		;the shaders a draw is drawn with: the render's own if it names none,
		;else those of its two files, (vfile pfile), read the once, and
		;with them the pipeline it is drawn with here, made when first wanted
		(cond
			((not files) (list (get :vertex this) (get :pixel this)))
			((. (get :pairs this) :find (defq key (sym (join files "\n")))))
			(:t (. (get :pairs this) :insert key
					(defq pair (list (shader-load (first files)) (shader-load (second files)) :nil)))
				pair)))

	(defmethod :mesh (id verts &optional vfile)
		; (. render :mesh id verts [vfile]) -> render
		;a mesh frames are drawn of, by a number of the app's, never given
		;to another while this render lasts, even after (:unmesh): verts a
		;floats, the numbers of a vertex one after another as the vertex
		;shader has its attrs, the render's, or that of vfile for a mesh
		;drawn with a pair of its own, read the once
		(defq stride (cond
			((not vfile) (get :stride this))
			((. (get :strides this) :find (defq key (sym vfile))))
			(:t (. (get :strides this) :insert key (defq stride (shader-vertex-floats (shader-load vfile))))
				stride)))
		(defq verts (shader-verts verts))
		(. (get :meshes this) :insert id (list verts (sv-verts-count verts stride) :nil))
		this)

	(defmethod :unmesh (id)
		; (. render :unmesh id) -> render
		;a mesh no longer drawn, let go of here. The children let go of a
		;mesh they have not drawn for a while of themselves, so an app whose
		;meshes come and go, chunks of a world, has no more kept than it
		;draws. The number is not given to another
		(. (get :meshes this) :erase id)
		this)

	(defmethod :ready (pairs)
		; (. render :ready pairs) -> pairs
		;the pairs of shaders things will be drawn with, each (vfile pfile
		;[cull]), the cull as a draw's, built by the GPU before any of them
		;is wanted: the first frame that draws with a pair waits till it is
		;built, tenths of a second for one its driver has not met, seen as a
		;halt. As many are asked for at once as there are nodes for, +ready_most, and (:busy) is so till they
		;are built, and those still to be asked for given back: an app calls
		;this as its name is up, (hold-ready) of ./app_view.inc. None are
		;given back where the CPU draws, that has nothing to wait for
		(defq some_of (slice pairs 0 (min (* +ready_most (length (lisp-nodes :t))) (length pairs)))
			;a mesh of nothing, so many floats of 0
			blank (# (pad "" (* %0 +int_size) "\x00")))
		(cond
			((or (empty? some_of) (not (. this :gpu?))) '())
			(:t ;each draws one triangle of no size, by its defaults
				;in a pass of those whose depth is as theirs, reversed or not
				(defq near_less (list) near_more (list))
				(each (lambda ((vfile pfile &optional cull))
						(defq files (list vfile pfile) id (+ +ready_mesh (* 2 (!))))
						(bind '(vertex pixel &ignore) (. this :pair files))
						(defq inst (shader-instance-floats vertex))
						(. this :mesh id (blank (* 3 (shader-vertex-floats vertex))) vfile)
						(if (> inst 0) (. this :mesh (inc id) (blank inst) vfile))
						(push (if (shader-reversed vertex) near_more near_less)
							(cat (list (if (> inst 0) (list id (inc id)) id) (shader-pack vertex) (shader-pack pixel) 0 +ready_size
									(cat (map (lambda (&ignore) +ready_picture) (shader-textures pixel))
										(map (lambda (&ignore) +ready_buffer) (shader-buffers pixel))) files)
								(if cull (list cull) '()))))
					some_of)
				(gpu-farm)
				(. (get :jobs this) :add (list (shader-strip (get :vfile this) (get :pfile this)
					(elem-get (get :mboxes this) +rt_mbox_ask) 0 +ready_size +ready_size 0 0 (get :cull this) '() 0 :nil
					(map (# (list +ready_pass +ready_size +ready_size (get :cull this) %0)) (list near_less near_more)))))
				(def this :out :ready :began (pii-time) :last (pii-time))
				(slice pairs (length some_of) -1))))

	(defmethod :forget ()
		; (. render :forget) -> render
		;no mesh is known any more, and the farm, whose children have
		;them, is let go of: for a new scene
		(farm-end)
		(def this :meshes (Fmap 31))
		this)

	(defmethod :here (draws)
		; (. render :here draws) -> :t
		;a frame by native code in this task, a thing after another into the
		;one depth buffer, and shown
		(defq canvas (pixels) pixmap (getf canvas +canvas_pixmap 0))
		(cond
			((defq fn (get :here_fn this)) (fn canvas draws))
			(:t (defq depth (shader-vp-depth (getf pixmap +pixmap_width 0) (getf pixmap +pixmap_height 0)))
				(unless (get :pipeline this)
					(def this :pipeline (shader-vp-pipeline (get :vertex this) (get :pixel this))))
				(. canvas :fill (get :clear this))
				(each (lambda ((id vvals pvals &optional pictures files dcull &rest _))
						;a draw of instances names its mesh and theirs, (definstance),
						;or carries them itself, a floats of them
						(defq inst (if (list? id) (second id)) id (if (list? id) (first id) id))
						(when (and (list? vvals) (defq m (mesh-of id))
								(or (not inst) (defq im (if (num? inst) (mesh-of inst) (list inst)))))
							;the pipeline of the draw's pair, the render's own if it
							;names none, each made the once
							(defq pair (. this :pair files) pipeline (if files (third pair) (get :pipeline this)))
							(unless pipeline
								(elem-set pair 2 (setq pipeline (shader-vp-pipeline (first pair) (second pair)))))
							;a mesh of instances drawn as the one mesh of them all
							(defq verts (first m) tris (mesh-tris m))
							(when inst
								(setq verts (shader-instance-expand (first pair) verts (first im))
									tris (shader-vp-order
										(/ (length verts) (+ (shader-vertex-floats (first pair)) (shader-instance-floats (first pair)))))))
							;each picture and buffer under the name the pixel shader
							;has it by. Without all its buffers it is not drawn
							(defq reads (map (lambda ((name &ignore) picture)
										(list name (if (list?? picture) (first picture) (getf picture +canvas_pixmap 0))))
									(cat (shader-textures (second pair)) (shader-buffers (second pair))) (ifn pictures '())))
							(and (shader-vp-buffers? (second pair) reads)
								(shader-vp-draw-tris pipeline verts tris pixmap depth vvals (cat pvals reads)
									;its own cull if it has one, :none every triangle
									(cond ((eql dcull :none) :nil) (dcull) ((get :cull this)))))))
					draws)))
		(show-pixels)
		(def this :took (- (pii-time) (get :began this)) :how :here :last (pii-time))
		:t)

	(defmethod :frame (draws &optional passes)
		; (. render :frame draws [passes]) -> :nil | :t
		;a frame, a list of (id vvals pvals [pictures files cull]): the
		;number of a mesh, the inputs of the vertex shader and of the pixel
		;shader for it, each a list of (name value), the pictures the pixel
		;shader reads from, canvases, in the order it has them, and then its
		;buffers, each a list of a :buf and its generation, the two files
		;of a pair of its own, (vfile pfile), if it is not drawn with the
		;render's, and a cull of its own, :none for an open mesh whose every
		;triangle is seen, if not the render's. Or each as (shader-strip)
		;takes it, (id vblock pblock [y y1 pictures files cull]), the blocks
		;made, by an app with a :here_fn. :t if it is whole and
		;shown, it was drawn here. :nil if it is out with a farm, and
		;(:busy) says when it no longer is; no more is given till then.
		;passes, for the GPU only, is a list of (name width height cull
		;draws [jitter]), each drawn first into a target the GPU's child
		;keeps by name, its draws as these are, each with its files; a draw
		;names what it drew as a picture "p " and the name, (shader-strip).
		;A mesh of instances is (mesh inst), and many of them alike but for
		;those numbers, a ground's squares say, are the one draw with a run
		;after them, (mesh inst run), a nums of the mesh and the instances of
		;each of the others, that an app may make the once and keep.
		;draws :same is those of the pass before, sent the once, and jitter,
		;(dx dy), moves all of the pass a part of a pixel, a sub-frame. A
		;frame not drawn by the GPU has no passes, and its draws that name
		;one are left out
		(defq gpu (. this :gpu?)
			size (frame-size) w (first size) h (second size)
			;the pixels are wanted for a frame not drawn straight into a
			;texture, and only then made
			key (if (and gpu (own-pixels?)) 0 (canvas-key (pixels)))
			;can the nodes draw it: the pixels and every picture shared,
			;and a node besides this one
			;a draw that names a pass's picture is the GPU's only
			draws (if gpu draws (filter (lambda ((id vvals pvals &optional pictures &rest _))
					(nand (list? vvals) (some (const str?) (ifn pictures '())))) (runs-out draws)))
			farm (and (not gpu) (not (get :no_farm this)) (/= key 0) (> (length (lisp-nodes :t)) 1)
				(not (some (lambda ((id vvals pvals &optional pictures &rest _))
						(and (list? vvals) (some (# (= (if (list?? %0) (buf-key (first %0)) (canvas-key %0)) 0)) (ifn pictures '())))) draws))))
		(def this :draws draws :passes passes :lost_at :nil :began (pii-time) :last (pii-time))
		;a farm of the other kind is let go of
		(and (get :jobs this) (nql (get :kind this) (cond (gpu :gpu) (farm :cpu))) (farm-end))
		;one whose blocks are made is as a strip takes it, the rest packed by
		;the shaders of their pair. Draws one after another with the very
		;list of inputs of the one before, and its pair, the tiles of a
		;land say, or a shader's inputs the same for many draws, are packed
		;the once, and the very list of pictures of the one before named the
		;once; a list of inputs not the very same is packed from the one
		;before, only what is not the same of it, (shader-repack)
		(defq had_files :nil had_pics :nil named '() packed_by :nil kept (Fmap 11)
			pack (lambda (draw)
						(bind '(id vvals pvals &optional pictures files dcull &rest _) draw)
						(if (str? vvals) draw
							;the pair of the draw before, if it names the very same, or
							;what was last packed for it, (pair vvals vblock pvals
							;pblock)
							(unless (and packed_by (eql files had_files))
								(setq had_files files packed_by (. kept :find (defq key (join (ifn files '()) "\n"))))
								(unless packed_by (. kept :insert key (setq packed_by (list (. this :pair files) :nil :nil :nil :nil)))))
							(bind '((vprog pprog &ignore) had_v vblock had_p pblock) packed_by)
							(unless (and vblock (eql vvals had_v))
								(setq vblock (if vblock (shader-repack vprog vblock had_v vvals) (shader-pack vprog vvals)))
								(elem-set (elem-set packed_by 1 vvals) 2 vblock))
							(unless (and pblock (eql pvals had_p))
								(setq pblock (if pblock (shader-repack pprog pblock had_p pvals) (shader-pack pprog pvals)))
								(elem-set (elem-set packed_by 3 pvals) 4 pblock))
							(unless (eql pictures had_pics)
								(setq had_pics pictures named (map (# (cond ((str? %0) %0) ((list?? %0) (apply (const shader-strip-buffer) %0)) ((ifn (shader-strip-texture %0) ""))))
									(ifn pictures '()))))
							(cat (list id vblock pblock 0 h named)
								(cond (dcull (list files dcull)) (files (list files)) ('())))))
			;the draws of a list packed. For the GPU, those one after another
			;that are the very same but for a mesh and instances of numbers
			;are the first of them and its run, (strip-draws)
			pack_all (lambda (draws)
				(defq out (list) run :nil run_vals :nil run_pvals :nil run_pics :nil run_files :nil run_cull :nil)
				(each (lambda (draw)
						(bind '(id vals pvals &optional pics files dcull &rest _) draw)
						;one with a run of its own made already is as it is
						(defq inst (if (list? id) (second id) -1) plain (and gpu (num? inst) (list? vals) (nand (list? id) (> (length id) 2))))
						(cond
							((and plain run (eql vals run_vals) (eql pvals run_pvals) (eql pics run_pics) (eql files run_files) (eql dcull run_cull))
								(push run (if (list? id) (first id) id) inst))
							(:t (defq one (pack draw))
								(setq run (if plain (nums)) run_vals vals run_pvals pvals run_pics pics run_files files run_cull dcull)
								(if plain (elem-set one 0 (list (if (list? id) (first id) id) inst run)))
								(push out one))))
					draws)
				out)
			packed (if (or gpu farm) (pack_all draws)))
		(cond
			(gpu ;the one job, all of the frame, to a child on this node
				(gpu-farm)
				(. (get :jobs this) :add (list (shader-strip (get :vfile this) (get :pfile this)
						(elem-get (get :mboxes this) +rt_mbox_ask) key w h 0 h (get :cull this) packed
						(if (get :readback this) 0 (canvas-target (back))) :nil
						(map (lambda ((name pw ph pcull pdraws &optional jitter))
								(list name pw ph pcull (if (eql pdraws :same) :same (pack_all pdraws)) jitter))
							(ifn passes '())))))
				(def this :out :t)
				:nil)
			(farm
				(unless (get :jobs this)
					;a new farm, a child for each node but this one, and none
					;of them on this one, a strip is one long call and would
					;hold up the app. Till they say they are ready the frames
					;are drawn here
					(def this :kind :cpu :jobs (Jobs +shader_tris_child
							(elem-get (get :mboxes this) +rt_mbox_task) (elem-get (get :mboxes this) +rt_mbox_reply)
							(list 64 (max 1 (dec (length (lisp-nodes :t)))) 0) :t))
					(strips packed :nil))
				(cond
					((get :ready this)
						(. (pixels) :fill (get :clear this))
						(strips packed :t)
						(def this :out :t)
						:nil)
					;the GPU stands in till they are, (gpu-standby)
					((get :standby this)
						(. (get :parked this) :add (list (shader-strip (get :vfile this) (get :pfile this)
								(elem-get (get :mboxes this) +rt_mbox_ask) key w h 0 h
								(get :cull this) packed (if (get :readback this) 0 (canvas-target (back))))))
						(def this :standby_out :t)
						:nil)
					((. this :here draws))))
			((. this :here draws))))

	(defmethod :mail (idx msg)
		; (. render :mail idx msg) -> :nil | :t
		;what came to mailbox idx of (:mboxes). :t if a frame that was out
		;is now whole and shown, the app may give the next
		(defq jobs (get :jobs this))
		(cond
			((>= idx +rt_mbox_parked_task) (parked-mail idx msg +strip_reply_drawn))
			((= idx +rt_mbox_task)
				(if jobs (. jobs :launched msg))
				:nil)
			((= idx +rt_mbox_ask)
				;a child has not got a mesh. It waits for it, so it is
				;answered whatever: one that asks for a mesh that has gone,
				;a child of a farm let go of, is given any there is
				(defq m (mesh-of (getf msg +strip_ask_mesh)))
				(unless m (. (get :meshes this) :each (lambda (k v) (setq m v))))
				(when m
					(unless (third m) (elem-set m 2 (shader-verts-str (first m))))
					(shader-mesh-send msg (third m)))
				:nil)
			((and jobs (defq out (. jobs :answered msg)))
				(defq how (getf msg +strip_reply_drawn) gpu (eql (get :kind this) :gpu)
					was_out (get :out this) draws (get :draws this))
				(cond
					((and gpu (= how +drawn_none) (get :gpu_only this))
						;the GPU gave none of this one, and the frames are only its: the next is asked
						;of it too, after a while, (:busy), the app's own or this one again, (:tick)
						(unless (eql was_out :ready)
							(def this :lost (inc (get :lost this)) :lost_at (pii-time)))
						(def this :out :nil)
						:t)
					((and gpu (= how +drawn_none) (eql was_out :ready))
						;no GPU after all: the frames will be the CPU's, and there
						;is none to draw again yet
						(farm-end)
						(def this :no_gpu :t :mode :cpu)
						:t)
					((and gpu (= how +drawn_none))
						;there is no GPU for it after all, the CPU has the frames
						;from here, this one too
						(farm-end)
						(def this :no_gpu :t :mode :cpu)
						(and was_out (. this :frame draws)))
					((= how +drawn_none)
						;a child that could not reach the pixels, the frames are
						;drawn here from now on, this one too
						(farm-end)
						(def this :no_farm :t)
						(and was_out (. this :here draws)))
					((/= out 0) :nil)
					;pairs are ready, (:ready), and nothing was drawn to show
					((eql was_out :ready) (def this :out :nil) :t)
					(was_out (whole how))
					;the children of the CPU's farm are ready, and a GPU that stood
					;in for them is let go of. What it drew is the GPU's, its
					;edges smoothed by the samples of its targets, and a frame it
					;had out is not waited for: the last frame is drawn again,
					;now by the CPU, so what stays on show is the CPU's, though
					;the app gives no more
					(:t (def this :ready :t)
						(defq stood (get :standby this))
						(standby-end)
						(and stood (not (get :out this)) (get :draws this)
							(. this :frame (get :draws this)))
						:nil))))))

(defclass Render-shade (canvas file &optional lines) (Render canvas)
	; (Render-shade canvas file [lines]) -> render
	;frames of a pixel shader, of that file, over all of a canvas. By the
	;GPU, a farm of one on this node, which draws the frame straight into
	;the canvas's texture where the node has the GUI, and reads it back onto
	;the canvas's pixels where it has not; or by the nodes, a tile of so
	;many lines of the frame each, 8 if not given, shown as it fills. The
	;canvas is one whose pixels are shared, (canvas-shared), for the nodes
	;to shade straight onto: a child that can not reach them sends its
	;pixels back
	;:direct is the GPU to draw into the texture where it can. An app that
	;wants every frame's pixels, to keep them, has it :nil: they are then
	;always on the canvas's pixels, read back, and the same to the bit
	;whatever node drew them
	;:partial is a frame of the nodes shown as far as it has got, now and
	;then, for a picture that stands still as it fills in; a picture that
	;moves is shown whole frames only, which is how it starts
	;:farm is the nodes to draw a frame the GPU does not. With it :nil such
	;a frame is drawn here, in the app's own task, by native code, (:here):
	;for a small picture drawn now and then, not worth a child a node
	(def this :file file :program (shader-load file) :lines (ifn lines 8) :vals :nil
		:direct :t :farm :t :native :nil :patience (const (* 5 +second)) :part "tile"
		;the CPU has the frames while the GPU gets its shader ready
		:parks :t)
	;its inputs are all a tile's job carries
	(if (nempty? (shader-buffers (get :program this)))
		(throw "Render-shade, a shader that reads buffers is drawn by (Render-tris) !" file))

	(defmethod :here (vals)
		; (. render :here vals) -> :t
		;a frame by native code in this task, and shown
		(defq pixmap (getf (pixels) +canvas_pixmap 0) program (get :program this)
			w (getf pixmap +pixmap_width 0) h (getf pixmap +pixmap_height 0))
		(unless (get :native this) (def this :native (shader-vp program)))
		;a row at a time, this task is on the node the GUI is on
		(shader-vp-draw-rows (get :native this) (shader-vp-frame program (get :native this) vals)
			pixmap 0 0 w h h :t)
		(show-pixels)
		(def this :took (- (pii-time) (get :began this)) :how :here :last (pii-time))
		:t)

	(defmethod :frame (vals)
		; (. render :frame vals) -> :nil | :t
		;a frame, the inputs of the shader for it, a list of (name value).
		;:t if it is whole and shown, it was drawn here. :nil if it is out
		;with a farm, (:busy) says when it no longer is; no more is given
		;till then
		(defq gpu (and (eql (get :mode this) :gpu) (not (get :no_gpu this)) (not (get :parked this)))
			size (frame-size) w (first size) h (second size)
			;the pixels are wanted for a frame not drawn straight into a
			;texture, and only then made
			key (if (and gpu (get :direct this) (own-pixels?)) 0 (canvas-key (pixels)))
			file (get :file this) mboxes (get :mboxes this)
			inputs (shader-pack (get :program this) vals) lines (get :lines this))
		(def this :vals vals :began (pii-time) :last (pii-time))
		;a farm of the other kind is let go of
		(and (get :jobs this) (nql (get :kind this) (cond (gpu :gpu) ((get :farm this) :cpu))) (farm-end))
		(cond
			((and (not gpu) (not (get :farm this))) (. this :here vals))
			(gpu ;the one tile, all of the frame, to a child on this node
				(unless (get :jobs this)
					(def this :kind :gpu :jobs (Jobs +shader_shade_child
							(elem-get mboxes +rt_mbox_task) (elem-get mboxes +rt_mbox_reply) 1 :here)))
				(. (get :jobs this) :add (list (shader-tile file inputs 0 0 w h w h key
						(if (get :direct this) (canvas-target (back)) 0))))
				(def this :out :t)
				:nil)
			(:t ;a tile each, the children kept off this node, a tile is one
				;long call of native code
				(unless (get :jobs this)
					(def this :kind :cpu :ready :t :jobs (Jobs +shader_tile_child
							(elem-get mboxes +rt_mbox_task) (elem-get mboxes +rt_mbox_reply)
							(list +max_int 1 1) :t)))
				(. (get :jobs this) :add (map! (lambda () (defq y (* (!) lines))
							(shader-tile file inputs 0 y w (min h (+ y lines)) w h key))
						'() 0 (/ (+ h lines -1) lines)))
				(def this :out :t)
				:nil)))

	(defmethod :mail (idx msg)
		; (. render :mail idx msg) -> :nil | :t
		;what came to mailbox idx of the render's. :t if a frame that was
		;out is now whole and shown, the app may give the next
		(defq jobs (get :jobs this))
		(cond
			((>= idx +rt_mbox_parked_task) (parked-mail idx msg +shade_reply_drawn))
			((= idx +rt_mbox_task)
				(if jobs (. jobs :launched msg))
				:nil)
			((and (= idx +rt_mbox_reply) jobs (defq out (. jobs :answered msg)))
				(cond
					((nql (get :kind this) :gpu)
						;a child that could not reach the canvas sends the pixels
						(shader-tile-show (pixels) msg)
						(and (= out 0) (whole +drawn_pixels)))
					((= (defq how (getf msg +shade_reply_drawn)) +drawn_none)
						;there is no GPU for it after all, the CPU has the frames
						;from here, this one too
						(farm-end)
						(def this :no_gpu :t :mode :cpu)
						(. this :frame (get :vals this)))
					((whole how)))))))

(defclass Render-work (canvas child &optional gpu_child) (Render canvas)
	; (Render-work canvas child [gpu_child]) -> render
	;frames by children of the app's own, with jobs of the app's own: a
	;farm of that child on the nodes of this machine, a part of the frame
	;each, onto the canvas's pixels, which are shared, (canvas-shared); or
	;a farm of one of gpu_child, if the app has one, given the frame as the
	;GPU is to have it; or here, in the app's own task. The modes are :cpu,
	;:gpu and :here. What a frame is the app says, in properties:
	;:jobs_fn (lambda (kind count ready)) the jobs of a frame for a farm of
	;that kind, :cpu or :gpu, of count children, or with ready the jobs
	;that ask its children if they are ready, :nil if they need not be
	;asked; :here_fn (lambda (canvas)) the frame drawn here, not shown;
	;:reply_fn (lambda (msg)) an answer of a frame, what the app keeps of
	;it, and :none from it is a child that could not do the work where it
	;is; :cannot_fn (lambda (msg)) asked of an answer before it is counted,
	;:t if the child could not do its job where it is: the GPU's child has
	;no GPU after all, and the CPU has the frames, or a child of the CPU's
	;could not, and its job goes to another node, its own is left out
	;while the farm lasts. :herd is how many children the nodes have, as
	;(Jobs) takes it, and :away keeps them off this node. :send_back is
	;children that send the pixels of a part they could not reach, which
	;the :reply_fn puts on the canvas, so the nodes draw a frame with the
	;pixels not shared too. :launched_fn (lambda (kind msg)) is told of
	;each child as it starts, the first, or one in place of one that went.
	;With no canvas, :nil, the work is not a picture: nothing is shown, the
	;jobs are given to (:frame), and (:busy) says when all are answered
	(def this :child child :gpu_child gpu_child :jobs_fn :nil :here_fn :nil :reply_fn :nil
		:cannot_fn :nil :launched_fn :nil :herd (list 64) :away :nil :send_back :nil :part "part")
	(unless gpu_child (def this :no_gpu :t :mode :cpu))

	(defmethod :here ()
		; (. render :here) -> :t
		;a frame drawn in this task, and shown
		(defq canvas (get :canvas this))
		((get :here_fn this) canvas)
		(. canvas :swap +swap_write)
		(def this :took (- (pii-time) (get :began this)) :how :here :last (pii-time))
		:t)

	(defmethod :frame (&optional work)
		; (. render :frame [work]) -> :nil | :t
		;a frame of the moment, its jobs asked of the :jobs_fn, or work, the
		;jobs themselves. :t if it is whole and shown, it was drawn here:
		;the mode is :here, the pixels are not shared, or the children are
		;not yet ready. :nil if it is out with a farm, (:busy) says when it
		;no longer is; no more is given till then
		(defq mode (get :mode this) mboxes (get :mboxes this) make (get :jobs_fn this)
			canvas (get :canvas this)
			gpu (and (eql mode :gpu) (not (get :no_gpu this)))
			farm (and (eql mode :cpu) (not (get :no_farm this))
				(or (not canvas) (get :send_back this) (/= (canvas-key canvas) 0))))
		(def this :began (pii-time) :last (pii-time))
		;a farm of the other kind is let go of
		(and (get :jobs this) (nql (get :kind this) (cond (gpu :gpu) (farm :cpu))) (farm-end))
		(cond
			((nor gpu farm) (. this :here))
			(:t (unless (get :jobs this)
					(def this :kind (if gpu :gpu :cpu) :jobs (if gpu
							(Jobs (get :gpu_child this) (elem-get mboxes +rt_mbox_task)
								(elem-get mboxes +rt_mbox_reply) 1 :t)
							(Jobs (get :child this) (elem-get mboxes +rt_mbox_task)
								(elem-get mboxes +rt_mbox_reply) (get :herd this) (get :away this))))
					;its children asked if they are ready, if the app has a job
					;for that: till they are the frames are drawn here
					(if (and make (defq ready (make (get :kind this) (. (get :jobs this) :size) :t)))
						(. (get :jobs this) :add ready)
						(def this :ready :t)))
				(cond
					((get :ready this)
						(. (get :jobs this) :add (ifn work (make (get :kind this) (. (get :jobs this) :size) :nil)))
						(def this :out :t)
						:nil)
					((. this :here))))))

	(defmethod :mail (idx msg)
		; (. render :mail idx msg) -> :nil | :t
		;what came to mailbox idx of the render's. :t if a frame that was
		;out is now whole and shown, the app may give the next
		(defq jobs (get :jobs this) gpu (eql (get :kind this) :gpu))
		(cond
			((= idx +rt_mbox_task)
				(when jobs
					(if (defq fn (get :launched_fn this)) (fn (get :kind this) msg))
					(. jobs :launched msg))
				:nil)
			((/= idx +rt_mbox_reply) :nil)
			((not jobs) :nil)
			((and (not gpu) (defq fn (get :cannot_fn this)) (fn msg))
				;its node can not do it, another does the job
				(. jobs :cannot msg)
				:nil)
			((or (and gpu (defq fn (get :cannot_fn this)) (fn msg))
					(and (defq out (. jobs :answered msg)) (get :out this)
						(eql (if (defq fn (get :reply_fn this)) (fn msg)) :none)))
				;a child that can not do the work where it is: no GPU for it
				;after all, or pixels it can not reach. The frame is drawn the
				;next way down, and those after it
				(farm-end)
				(if gpu (def this :no_gpu :t :mode :cpu) (def this :no_farm :t))
				(. this :frame))
			((not out) :nil)
			((not (get :out this))
				;its children have said they are ready
				(if (= out 0) (def this :ready :t))
				:nil)
			((= out 0) (whole +drawn_pixels)))))

;module
(export-classes '(Render Render-tris Render-shade Render-work))
(env-pop)
