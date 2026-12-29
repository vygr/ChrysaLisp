;the child of lib/gpu/tris.inc, it draws strips of a frame of triangles
;with a vertex shader and a pixel shader, as native code

(import "gui/pixmap/lisp.inc")
(import "./vp.inc")
(import "./tris.inc")

;each pair of shaders it has been asked for, by its two files, as native
;code: (vertex pixel pipeline). They are assembled by the first child on
;this machine to ask for them
(defq pipelines (Fmap 11))

(defun pipeline-of (vfile pfile)
	; (pipeline-of vfile pfile) -> (vertex pixel pipeline)
	(unless (defq with (. pipelines :find (defq files (cat vfile "\n" pfile))))
		(defq vertex (shader-load vfile) pixel (shader-load pfile))
		(. pipelines :insert files (setq with (list vertex pixel (shader-vp-pipeline vertex pixel)))))
	with)

;the buffers it has been named, each by its key and its size, (data time),
;and when it was last drawn with, let go of as a mesh is, so one the app is
;done with is not held here. One that could not be found is kept as that
(defq buffers (Fmap 11))

;the meshes it has been sent, by their numbers, a mesh's triangles just
;its vertices in order, (shader-vp-order); when
;each mesh was last drawn, and when they were last looked over. One not
;drawn for a while is let go of, an app whose meshes come and go has them
;asked for again if it draws them again
(defq meshes (Fmap 31) drawn_at (Fmap 31) swept 0
	+mesh_idle (* 10 +second) +sweep_every (* 2 +second))

(defun sweep ()
	;every mesh not drawn for +mesh_idle let go of
	(when (> (- (defq now (pii-time)) swept) +sweep_every)
		(setq swept now)
		(defq old (list))
		(. drawn_at :each (lambda (id at) (if (> (- now at) +mesh_idle) (push old id))))
		(each (lambda (id) (. meshes :erase id) (. drawn_at :erase id)) old)
		;and every buffer
		(setq old (list))
		(. buffers :each (lambda (key e) (if (> (- now (second e)) +mesh_idle) (push old key))))
		(each (# (. buffers :erase %0)) old)))

;the pictures it has been named, each by what it was named as, kept for
;as long as the child is. One that could not be found is kept as that
(defq pictures (Fmap 11))

(defun shared-buffer (named)
	;the :buf of a buffer of a pixel shader, as (shader-strip-buffer) names
	;it, found the first time it is named. It is the app's, read as it is
	;now, whatever its generation
	(bind '(key size &ignore) (rest (split named " ")))
	(defq kept_as (cat key " " size) e (. buffers :find kept_as)
		data (cond (e (first e)) ((/= (defq key (str-to-num key)) 0) (ifn (buf (str-to-num size) key) :none)) (:none)))
	(. buffers :insert kept_as (list data (pii-time)))
	(if (nql data :none) data))

(defun picture (named)
	;the pixmap of a picture, found the first time it is named. It is in
	;shared memory, named by its key, its width and its height, and it
	;is the app's, there is the one copy of it on the machine. A picture
	;drawn again, its generation after them, is the same pixels, read as
	;they are now, (shader-strip-texture)
	(defq parts (slice (split named " ") 0 3) named (join parts " "))
	(unless (defq pixmap (. pictures :find named))
		(bind '(key w h) (map (const str-to-num) parts))
		(. pictures :insert named (setq pixmap (ifn (and (/= key 0) (pixmap-shared w h key)) :none))))
	(if (nql pixmap :none) pixmap))

;the pixels of the app's canvas, in shared memory, (pixmap-attach)
(defq held (list))

(defun mesh (id ask main)
	;the vertices of a mesh, asked for of the app if this is the first it
	;has been heard of. :gone if the child is told to go as it waits: an
	;app that has closed answers no more, and the word is left for the
	;child's loop to read
	(unless (defq verts (. meshes :find id))
		(defq mbox (mail-mbox))
		(mail-send ask (setf-> (str-alloc +strip_ask_size)
				(+strip_ask_reply mbox) (+strip_ask_mesh id)))
		(if (= (mail-select (list mbox main)) 0)
			(. meshes :insert id (setq verts (push (floats) (mail-read mbox))))
			(setq verts :gone)))
	(unless (eql verts :gone) (. drawn_at :insert id (pii-time)))
	verts)

(defun strip (msg main)
	;draw the strip, and say it is done. Every mesh of it is got, even if
	;the strip has no rows, an app asks for such a strip to have its
	;children ready before the first frame. A child that was too long over
	;its strip has been told to go, its strip given to another: it stops
	;as it sees that, before its next mesh, and says nothing, so it does
	;not draw into a frame that is no longer its own. A child has one strip
	;at a time, so all that can come to its mailbox meanwhile is that
	(bind '(key reply ask pixels_key fill_argb width height y y1 cull vfile_length pfile_length draws carried)
		(getf-> msg +job_key +job_reply +strip_ask +strip_shared +strip_fill +strip_width +strip_height
			+strip_y +strip_y1 +strip_cull +strip_vfile_length +strip_pfile_length +strip_draws +strip_carried))
	(defq carry (+ +strip_files vfile_length pfile_length) at (+ carry carried) was :nil
		;the pair of the strip, what a draw with none of its own is drawn with
		usual (pipeline-of (slice msg +strip_files (+ +strip_files vfile_length))
			(slice msg (+ +strip_files vfile_length) carry))
		pixmap (pixmap-attach held width height pixels_key)
		depth (and pixmap (> y1 y) (shader-vp-depth width (- y1 y)))
		gone (mail-poll (list main)))
	;its rows filled first, unless it was told to go as it came, so a
	;strip drawn again is drawn the same, not a translucent thing laid
	;over itself
	(and depth (not gone) (>= fill_argb 0) (pixmap-clear pixmap fill_argb 0 y width (- y1 y)))
	(times draws
		(setq gone (or gone (mail-poll (list main))))
		(bind '(id inst vlen plen dy dy1 tlen slen ilen iat dcull same) (getf-> (slice msg at (+ at +strip_draw_size))
				+strip_draw_mesh +strip_draw_inst +strip_draw_vblock_length +strip_draw_pblock_length
				+strip_draw_y +strip_draw_y1 +strip_draw_tfiles_length +strip_draw_sfiles_length +strip_draw_ilength
				+strip_draw_iat +strip_draw_cull +strip_draw_same))
		;a mesh that is on none of the rows of this strip is not drawn,
		;and not asked for till it is. A strip of no rows asks for them all
		(defq blocks (+ at +strip_draw_blocks) next (+ blocks vlen plen tlen slen))
		;all of it the draw before's but the mesh and the instances, or kept
		;for the next
		(if (= same 1) (bind '(blocks vlen plen dy dy1 tlen slen dcull) was)
			(setq was (list blocks vlen plen dy dy1 tlen slen dcull)))
		(defq tfiles (+ blocks vlen plen) sfiles (+ tfiles tlen) insts (+ carry iat)
			verts (and (not gone) (or (= y1 y) (and (< dy y1) (> dy1 y))) (mesh id ask main)))
		(if (eql verts :gone) (setq gone :t verts :nil))
		(when (and depth verts (not gone))
			(bind '(vertex pixel pipeline) (if (= slen 0) usual
					(apply (const pipeline-of) (split (slice msg sfiles (+ sfiles slen)) "\n"))))
			;a mesh of instances, (definstance), drawn as the one mesh of them
			;all, made the once and kept as a mesh is
			;or the instances the draw carries itself, this frame's
			(cond
				((> ilen 0) (setq verts (shader-instance-expand vertex verts (push (floats) (slice msg insts (+ insts ilen))))))
				((>= inst 0)
				(defq key (cat (str id) " " (str inst)))
				(unless (defq all (. meshes :find key))
					(defq of (mesh inst ask main))
					(setq all (if (eql of :gone) :gone (shader-instance-expand vertex verts of)))
					(unless (eql all :gone) (. meshes :insert key all)))
				(cond
					((eql all :gone) (setq gone :t verts :nil))
					(:t (. drawn_at :insert key (pii-time)) (setq verts all)))))
			(defq reads (map (lambda ((name &ignore) named)
						(list name (if (strip-buffer? named) (shared-buffer named) (picture named))))
					(cat (shader-textures pixel) (shader-buffers pixel)) (split (slice msg tfiles sfiles) "\n")))
			;with a buffer that can not be found it is not drawn, as the GPU's
			(and verts (not gone) (shader-vp-buffers? pixel reads) (shader-vp-draw-tris pipeline verts (shader-vp-order (/ (length verts) (elem-get (elem-get pipeline +pipeline_place) +native_vertex_attrs))) pixmap depth
				(shader-unpack vertex (slice msg blocks (+ blocks vlen)))
				;the inputs of the pixel shader, and each of its textures
				;and buffers under its name, what it was named as. A picture
				;not named, or that can not be found, is no picture
				(cat (shader-unpack pixel (slice msg (+ blocks vlen) tfiles)) reads)
				;its own cull, or the strip's
				(elem-get +cull_words (if (= dcull +cull_strips) cull dcull)) 3 0 y width y1 y)))
		(setq at next))
	(sweep)
	(unless gone
		(mail-send reply (setf-> (str-alloc +strip_reply_size)
				(+job_reply_key key) (+strip_reply_y y) (+strip_reply_drawn (if pixmap +drawn_pixels +drawn_none))))))

(defun main ()
	(job-child (const (* 5 +second)) (lambda (msg mbox) (strip msg mbox))))
