;the GPU's child of lib/gpu/tris.inc, a farm of one. It has the GPU of its
;node draw a frame of triangles with a vertex shader and a pixel shader,
;and finds for itself how the frame gets to its app

(import "gui/pixmap/lisp.inc")
(import "./render.inc")
(import "./tris.inc")

;each pair of shaders it has been asked for, on the GPU, by its two files
;and the cull, kept for as long as the child is. One the GPU could not
;have is kept as that. And of each, by its number, a bit for each picture
;it reads filtered, (shader-texture-mips), how many it reads, and how many
;buffers, which are named after them
(defq pairs (Fmap 11) pair_reads (Fmap 11)
	;has a draw of this job files of its own that no pair can be made of
	no_pair :nil)

(defun pair-of (vfile pfile cull)
	; (pair-of vfile pfile cull) -> :nil | pair
	(unless (defq pair (. pairs :find (defq files (cat vfile "\n" pfile "\n" (str cull)))))
		(defq pixel (shader-load pfile))
		(. pairs :insert files (setq pair (ifn (shader-gpu-pair (shader-load vfile) pixel
				(elem-get +cull_words cull)) :none)))
		(if (nql pair :none) (. pair_reads :insert (str pair) (list (shader-texture-mips pixel) (length (shader-textures pixel)) (length (shader-buffers pixel))))))
	(if (nql pair :none) pair))

;the meshes it has been sent, by their numbers, each (mesh time), on the
;GPU and when it was last drawn, the time of the job that drew it, and when
;they were last looked over. One not drawn for a while is let go of, an app
;whose meshes come and go has them asked for again if it draws them again
(defq meshes (Fmap 31) job_time 0 swept 0 +mesh_idle (* 10 +second) +sweep_every (* 2 +second))


;the runs drawn of late, each the bytes of it, as (meshes instances time), so one
;that is the same frame after frame, a ground's, is looked up the once. One is
;looked up again before its meshes would be let go of, that notes them as drawn
(defq runs (Fmap 11))

;the buffers it has been named, each by its key and its size, a copy on the
;GPU, (buffer gen time): the generation it is of, written again for one after,
;and when it was last drawn with, let go of as a mesh is. One that could
;not be found is kept as that
(defq buffers (Fmap 11))

(defun sweep ()
	;every mesh not drawn for +mesh_idle let go of
	(when (> (- (defq now (pii-time)) swept) +sweep_every)
		(setq swept now runs (Fmap 11))
		(defq old (list))
		(. meshes :each (lambda (id e) (if (> (- now (second e)) +mesh_idle) (push old id))))
		(each (lambda (id)
				(if (nql (defq m (first (. meshes :find id))) :none) (gpu-mesh-free m))
				(. meshes :erase id))
			old)
		;and every buffer
		(setq old (list))
		(. buffers :each (lambda (key e) (if (> (- now (third e)) +mesh_idle) (push old key))))
		(each (lambda (key)
				(if (nql (defq b (first (. buffers :find key))) :none) (gpu-buffer-free b))
				(. buffers :erase key))
			old)))

;the pictures it has been named, each by what it was named as, a copy on
;the GPU, kept for as long as the child is, or till it is named with a
;generation after, drawn again; and by its pixels, its key and size, the
;name it was last named by. One that could not be found is kept as that
(defq pictures (Fmap 11) picture_names (Fmap 11))

;for a frame that is read back: a target of this node's GPU, the size of
;the last frame, and the pixels of the app's canvas, in shared memory,
;(pixmap-attach)
(defq target :nil target_size :nil held (list))

;the targets of the passes, each by its name, (target width height), kept
;on the GPU for as long as the child is, what was last drawn in it read
;by the frames after as a picture "p " and its name, (shader-strip); and
;a picture of one pixel of nothing, as far as can be, for one named
;before its pass is drawn
(defq kept (Fmap 3) kept_none :nil)

;the meshes of the instances the draws of a job carry themselves, on the
;GPU for that job alone, let go of once it is drawn
(defq temps (list))

(defun mesh (id ask main)
	;a mesh, on the GPU, its vertices asked for of the app if this is the
	;first it has been heard of. :nil if the GPU could not have it, :gone
	;if the child is told to go as it waits: an app that has closed answers
	;no more, and the word is left for the child's loop to read
	(unless (defq e (. meshes :find id))
		(defq mbox (mail-mbox))
		(mail-send ask (setf-> (str-alloc +strip_ask_size)
				(+strip_ask_reply mbox) (+strip_ask_mesh id)))
		(if (= (mail-select (list mbox main)) 0)
			(. meshes :insert id (setq e (list (ifn (gpu-mesh (mail-read mbox)) :none) 0)))
			(setq e :gone)))
	(cond
		((eql e :gone) :gone)
		(:t (elem-set e 1 job_time)
			(if (nql (first e) :none) (first e)))))

(defun run-of (run ask main)
	; (run-of run ask main) -> :gone | (meshes instances time)
	;the meshes of a run and those of their instances, 0 for none, on the GPU, but
	;for any it could not have
	(defq e (. runs :find run))
	(unless (and e (< (- job_time (third e)) +sweep_every))
		(defq ms (list) ims (list) ids (push (nums) run) k 0)
		(while (< k (length ids))
			(defq m (mesh (elem-get ids k) ask main) inst (elem-get ids (inc k)) im (if (< inst 0) 0 (mesh inst ask main)))
			(setq k (+ k 2))
			(cond
				((or (eql m :gone) (eql im :gone)) (setq ms :nil k (length ids)))
				((and m im) (push ms m) (push ims im))))
		(setq e :gone)
		(if ms (. runs :insert run (setq e (list ms ims job_time)))))
	e)

(defun kept-picture (name)
	; (kept-picture name) -> :nil | target
	(cond
		((defq k (. kept :find name)) (first k))
		(:t (unless kept_none (setq kept_none (ifn (gpu-picture (char 0 4) 1 1) :none)))
			(if (nql kept_none :none) kept_none))))

(defun kept-target (name w h)
	; (kept-target name w h) -> :nil | target
	;the target of a pass by its name, made again if it is not of that size
	(defq k (. kept :find name))
	(unless (and k (= (second k) w) (= (third k) h))
		(if k (gpu-target-free (first k)))
		(. kept :erase name)
		(setq k (if (defq pt (gpu-target w h)) (list pt w h)))
		(if k (. kept :insert name k)))
	(if k (first k)))

(defun shared-picture (named mips)
	;a picture, on the GPU, found the first time it is named: it is in
	;shared memory, named by its key, its width and its height, the app's,
	;and the generation of it if it is drawn again, (shader-strip-texture):
	;a new one is copied to the GPU afresh, and the copy of the one before
	;let go of. With mips, for a pair that reads it filtered, it has its
	;copies each half the size, (gpu-picture), and is kept apart from one
	;without. :nil if it could not be found there, or the GPU could not
	;have it
	(defq kept_as (if mips (cat named " m") named))
	(unless (defq p (. pictures :find kept_as))
		(defq parts (slice (split named " ") 0 3) pixels (cat (join parts " ") (if mips " m" "")))
		(when (defq old (. picture_names :find pixels))
			(if (nql (defq q (. pictures :find old)) :none) (gpu-picture-free q))
			(. pictures :erase old))
		(. picture_names :insert pixels kept_as)
		(bind '(key w h) (map (const str-to-num) parts))
		(. pictures :insert kept_as (setq p (ifn (and (/= key 0) (defq pixmap (pixmap-shared w h key))
				(gpu-picture (pixmap-buf pixmap) w h mips)) :none))))
	(if (nql p :none) p))

;what is given to the GPU and not yet over, as tickets, and the meshes of
;instances those jobs carried, let go of once they are: of the frame last
;answered, (tickets temps), and of the one now being given. The frame
;itself waits for the one before to be over, so no more than one is out,
;the GPU drawing it as the app makes its next. Its passes are given as
;each is unpacked, none waited for, where the GPU draws what it is given
;in order, Metal, one queue and each texture's readers after its writer;
;any other, in_order :nil, has each given only once all before it is over,
;as a driver of Vulkan's may order nothing between command buffers, the
;Pi's does not
(defq flight_was (list (list) (list)) flight_now (list (list) (list)) in_order (= (gpu-format) +gpu_code_msl))

;the GUI is drawn by the same GPU, behind all it has been given, and its node
;stands still till it is shown. So a frame that keeps the GPU long is given
;some at a time, each waited for by its ticket, and the GUI has its turn
;between: of a flat one the rows that take about a tick of the GUI, of one
;with a depth buffer a pass. How long this child has waited for the GPU in
;this frame, and if it is a slow one, as the last of so many passes was, an
;app held still giving short ones between its long; and how many rows of
;each pass by its name, of the frame itself by none, are given at a time
(defq waited 0 slow :nil slows (Fmap 3) paces (Fmap 3) +piece_time 12000 +piece_least 500 +piece_rows 4
	+slow_from 25000 +slow_till 16000)

(defun wait-for (ticket)
	; (wait-for ticket) -> ticket
	(defq began (pii-time))
	(gpu-wait ticket)
	(setq waited (+ waited (- (pii-time) began)))
	ticket)

(defun settle (flight)
	; (settle flight)
	;all of a frame out waited for, if any, and let go of
	(each (# (gpu-take (wait-for %0))) (first flight))
	(each (const gpu-mesh-free) (second flight))
	(clear (first flight) (second flight)))

(defun in-turn ()
	; (in-turn)
	;all that is out over, before more is given to a GPU that may not draw
	;in order
	(unless in_order (settle flight_was) (settle flight_now)))

(defun shared-buffer (named)
	; (shared-buffer named) -> :nil | buffer
	;a buffer of a pixel shader, on the GPU, as (shader-strip-buffer) names
	;it, found in shared memory the first time, and what is in it copied
	;to the GPU then and for each new generation. :nil if it could not be
	;found there, or the GPU could not have it. One of key 0 is nothing,
	;for a pair got ready before it is drawn
	(bind '(key size gen) (rest (split named " ")))
	(defq kept_as (cat key " " size) e (. buffers :find kept_as))
	(unless (and e (eql (second e) gen))
		(defq bytes (str-to-num size) key (str-to-num key)
			data (if (= key 0) (char 0 bytes) (buf bytes key))
			b (if (and e (nql (first e) :none)) (first e) (and data (gpu-buffer bytes :t))))
		;written where it is, so not while a frame that reads it is drawn
		(if e (in-turn))
		(and data b (gpu-write b 0 data))
		(. buffers :insert kept_as (setq e (list (ifn b :none) gen 0))))
	(elem-set e 2 job_time)
	(if (nql (first e) :none) (first e)))

(defun picture (named mips)
	; (picture named mips) -> :nil | picture
	;a pass's target, named "p " and its name, as it is, not copied, or a
	;picture in shared memory, with its copies each half the size if mips
	(if (starts-with "p " named) (kept-picture (slice named 2 -1)) (shared-picture named mips)))

(defun drawn (handle frame gui main &optional y y1)
	; (drawn handle frame gui main [y y1]) -> :nil | :gone | ticket
	;the frame, or the rows y to y1 of it, given to the GPU, tried again while a pair is being built
	;or the GUI's texture is not yet to be drawn into. :gone if the child
	;is told to go meanwhile, it stops waiting. Told by the host when the
	;pair that kept it is built, (gpu-notify) of +gpu_tell_pair, waiting on that
	;and on main together; the GUI's texture is asked again in a while
	(defq out 0)
	(while (eql 0 (setq out (gpu-draw handle frame gui y y1)))
		(cond
			((mail-poll (list main)) (setq out :gone))
			((gpu-notify 0 +gpu_tell_pair (defq mbox (mail-mbox)))
				(if (= (mail-select (list main mbox)) 0) (setq out :gone) (mail-read mbox)))
			((task-sleep 500))))
	out)

(defun given (handle frame gui main name height flat)
	; (given handle frame gui main name height flat) -> :nil | :gone | ticket
	;the frame given to the GPU, all of it, or if they are slow a piece at a
	;time, the last of them over too, its ticket the one to let go of
	(cond
		(slow
			(settle flight_was) (settle flight_now)
			(defq rows (if flat (ifn (. paces :find name) (max 1 (/ height +piece_rows))) height) y 0 out :nil)
			(while (< y height)
				(defq y1 (min height (+ y rows)) before waited)
				(if out (gpu-take out))
				(setq out (if flat (drawn handle frame gui main y y1) (drawn handle frame gui main)))
				(cond
					((or (not out) (eql out :gone)) (setq y height))
					(:t (wait-for out)
						(setq rows (max +piece_rows (min height (* rows 4) (/ (* (- y1 y) +piece_time) (max +piece_least (- waited before)))))
							y y1))))
			(if flat (. paces :insert name rows))
			out)
		(:t (in-turn) (drawn handle frame gui main))))

;n draws of a job from at, each its pair, its mesh and its pictures on
;the GPU, (frame at gone), those it carries from carry: one whose pair or mesh is not there is left
;out, and so is one with a picture that is not; at after them; gone if
;the child is told to go meanwhile
(defun draw-list (msg at n ask main cull carry pair files)
	;the pair, what it reads and the pictures of the draw before, for the next,
	;which most often names the same: a list of a land's tiles, the
	;sub-frames of a frame
	(defq frame (list) gone :nil vblock :nil pblock :nil was_dc :nil was_files :nil with :nil reads '(0 0 0)
		was_named :nil had :nil had_all :nil)
	(times n
		;its head, each field by a getf of its own, a native call each
		(defq head (slice msg at (+ at +strip_draw_size))
			id (getf head +strip_draw_mesh) inst (getf head +strip_draw_inst)
			ilen (getf head +strip_draw_ilength) m (unless gone (mesh id ask main))
			;the mesh of its instances, if it has them, (definstance): one it
			;carries itself, this job's, made the once for all that have it,
			;or one kept by its number
			im (cond
				((nand m (nql m :gone)) :nil)
				((> ilen 0)
					(defq iat (getf head +strip_draw_iat) tm (. carried :find iat))
					(when (and (not tm) (setq tm (gpu-mesh (slice msg (+ carry iat) (+ carry iat ilen)))))
						(push temps tm) (. carried :insert iat tm))
					tm)
				((< inst 0) :none)
				((mesh inst ask main))))
		(setq at (+ at +strip_draw_blocks))
		;the rest of it, unless that is the draw before's, (strip-draws)
		(when (= (getf head +strip_draw_same) 0)
			(defq vlen (getf head +strip_draw_vblock_length) plen (getf head +strip_draw_pblock_length)
				tlen (getf head +strip_draw_tfiles_length) slen (getf head +strip_draw_sfiles_length)
				dcull (getf head +strip_draw_cull)
				blocks at pixels (+ blocks vlen) tfiles (+ pixels plen) sfiles (+ tfiles tlen)
				named (slice msg tfiles sfiles)
				;its own cull, or the strip's or pass's, and its own files
				dc (if (= dcull +cull_strips) cull dcull)
				sfile (if (> slen 0) (slice msg sfiles (+ sfiles slen))))
			(setq at (+ sfiles slen) vblock (slice msg blocks pixels) pblock (slice msg pixels tfiles))
			;the pair of that, its own files' or the strip's, as the draw
			;before's if it names the same
			(unless (and (eql dc was_dc) (eql sfile was_files))
				(setq was_dc dc was_files sfile was_named :nil
					with (cond
						(sfile (apply (const pair-of) (push (split sfile "\n") dc)))
						((= dc cull) pair)
						(files (apply (const pair-of) (push (copy files) dc))))
					reads (if with (. pair_reads :find (str with)) '(0 0 0)))
				;the frame is then the CPU's, (strip), which has no passes, so not
				;for one of theirs
				(and files sfile (not with) (setq no_pair :t)))
			;its pictures, each with its copies if the pair reads it filtered,
			;and after them its buffers,
			;as the draw before's if it names the same
			(unless (eql named was_named)
				(setq was_named named
					had (if (empty? named) (list) (map (lambda (named)
								(cond
									((< (!) (second reads)) (unless (strip-buffer? named) (picture named (bits? (first reads) (<< 1 (!))))))
									((strip-buffer? named) (shared-buffer named)))) (split named "\n")))
					had_all (and (= (length had) (+ (second reads) (third reads))) (every (const identity) had)))))
		(if (or (eql m :gone) (eql im :gone)) (setq gone :t m :nil))
		(defq more (getf head +strip_draw_more) ok (and with had_all))
		(cond
			((= more 0)
				(and ok m im (push frame (list with m vblock pblock had (if (eql im :none) 0 im)))))
			(:t ;and its run, one of the frame, (gpu-draw-frame)
				(defq run (slice msg at (setq at (+ at (* more (const (* 2 +long_size))))))
					of_run (if gone :gone (run-of run ask main)))
				(cond
					((eql of_run :gone) (setq gone :t))
					(:t (bind '(ms ims &ignore) of_run)
						(and m im (setq ms (cat (list m) ms) ims (cat (list (if (eql im :none) 0 im)) ims)))
						(and ok (nempty? ms) (push frame (list with ms vblock pblock had ims))))))))
	(list frame at gone))

(defun draws-end (msg at n)
	;where n draws of a job from at end
	(times n
		(defq head (slice msg at (+ at +strip_draw_size)))
		(setq at (+ at +strip_draw_blocks (getf head +strip_draw_vblock_length) (getf head +strip_draw_pblock_length)
			(getf head +strip_draw_tfiles_length) (getf head +strip_draw_sfiles_length)
			(* (getf head +strip_draw_more) (const (* 2 +long_size))))))
	at)

(defun passes-draw (msg at n ask main carry)
	; (passes-draw msg at n ask main carry) -> :nil | :t
	;n passes of a job from at, each drawn into its target, kept there, and
	;given as it is unpacked, (in-turn). A pass that is the draws of the
	;pass before is given the frame made of them, not made again, each
	;moved by its own jitter, a sub-frame. :t if the child is told to go
	;meanwhile
	(defq gone :nil was :nil)
	(times n
		(defq head (slice msg at (+ at +strip_pass_size))
			nlen (getf head +strip_pass_name_length) w (getf head +strip_pass_width) h (getf head +strip_pass_height)
			cull (getf head +strip_pass_cull) pn (getf head +strip_pass_draws)
			jx (getf head +strip_pass_jitter_x) jy (getf head +strip_pass_jitter_y) same (= (getf head +strip_pass_same) 1)
			name (slice msg (+ at +strip_pass_name) (+ at +strip_pass_name nlen))
			got (if same (list :nil (+ at +strip_pass_name nlen) :nil)
				(draw-list msg (+ at +strip_pass_name nlen) pn ask main cull carry :nil :nil)))
		(setq at (second got))
		(cond
			((or gone (third got)) (setq gone :t))
			((and same (not was)))
			((defq pt (kept-target name w h))
				(defq frame (if same was (setq was (gpu-draw-frame (first got)))))
				;of each, one of none too: it is the frame of the pass before
				(gpu-frame-jitter frame jx jy)
				(defq ticket (given pt frame :keep main name h (= cull +cull_flat)))
				(cond
					((eql ticket :gone) (setq gone :t))
					(ticket (push (first flight_now) ticket))))))
	gone)

(defun strip (msg main)
	;the frame drawn, and how it was said. A strip is all of the frame to
	;this child, whatever rows it names, but one of no rows: an app asks
	;for that to have its child ready, the pair made and every mesh and
	;picture on the GPU, before the first frame. Its passes are drawn
	;first. If the child is told to go while it waits for the GPU, or for
	;a mesh of the app, it says nothing, the frame is no longer its own
	(bind '(key reply ask pixels_key handle width height y y1 cull vfile_length pfile_length draws passes carrying)
		(getf-> msg +job_key +job_reply +strip_ask +strip_shared +strip_target +strip_width +strip_height
			+strip_y +strip_y1 +strip_cull +strip_vfile_length +strip_pfile_length +strip_draws +strip_passes +strip_carried))
	;the time of the job, which each mesh it draws is noted as drawn at
	(setq job_time (pii-time) no_pair :nil waited 0 slow (. slows :find passes))
	;the meshes of the instances it carries, by where they are, (draw-list)
	(defq carry (+ +strip_files vfile_length pfile_length) at (+ carry carrying) carried (Fmap 31) how +drawn_none
		;the pair of the strip, what a draw with none of its own is drawn with
		files (list (slice msg +strip_files (+ +strip_files vfile_length)) (slice msg (+ +strip_files vfile_length) carry))
		pair (apply (const pair-of) (push (copy files) cull))
		gone (if (> passes 0) (passes-draw msg (draws-end msg at draws) passes ask main carry))
		got (if gone (list (list) at :t) (draw-list msg at draws ask main cull carry pair files))
		frame (first got))
	(if (third got) (setq gone :t))
	;with a pair it can not make it says so, and draws none of it
	(if no_pair (setq pair :nil))
	(when (and pair (> y1 y) (not gone))
		(setq frame (gpu-draw-frame frame))
		(settle flight_was)
		;straight into the texture of the app's canvas, if this is the node
		;that has it: the GPU of this node is then the GUI's own
		(when (and (/= handle 0) (eql (slice ask +mailbox_id_size -1) (task-nodeid)))
			(defq out (given handle frame :t main "" height (= cull +cull_flat)))
			(cond
				((eql out :gone) (setq gone :t))
				;said once given, the GPU drawing it as the app makes its
				;next, which is given only once this is over, (settle)
				(out (push (first flight_now) out) (setq how +drawn_texture))))
		;or to a target of this node's, read back onto the app's pixels
		(when (and (= how +drawn_none) (not gone)
				(defq pixmap (pixmap-attach held width height pixels_key)))
			(unless (and target (eql target_size (list width height)))
				(if target (gpu-target-free target))
				(setq target (gpu-target width height) target_size (list width height)))
			(when target
				(in-turn)
				(defq ticket (drawn target frame :nil main))
				(cond
					((eql ticket :gone) (setq gone :t))
					(ticket (gpu-take-pixels ticket (* width height +int_size) (pixmap-buf pixmap) 0)
						(setq how +drawn_pixels))))))
	;the instances this job carried let go of once it is drawn. This frame
	;is then the one out; one that was never given, of no rows or given up,
	;has only its passes to wait for
	(defq flight (list (first flight_now) temps))
	(if (= how +drawn_texture) (setq flight_was flight) (settle flight))
	(setq flight_now (list (list) (list)))
	(setq temps (list))
	(. slows :insert passes (> waited (if slow +slow_till +slow_from)))
	(sweep)
	;a strip of no rows is answered as drawn if there is a GPU to draw the
	;next with
	(and (= y1 y) pair (setq how +drawn_pixels))
	(unless gone
		(mail-send reply (setf-> (str-alloc +strip_reply_size)
				(+job_reply_key key) (+strip_reply_y y) (+strip_reply_drawn how)))))

(defun main ()
	(job-child (const (* 5 +second)) (lambda (msg mbox) (strip msg mbox)))
	(settle flight_was) (settle flight_now)
	(. meshes :each (lambda (k e) (if (nql (first e) :none) (gpu-mesh-free (first e)))))
	(. pictures :each (lambda (k p) (if (nql p :none) (gpu-picture-free p))))
	(. buffers :each (lambda (k e) (if (nql (first e) :none) (gpu-buffer-free (first e)))))
	(if target (gpu-target-free target))
	(. kept :each (lambda (k v) (gpu-target-free (first v))))
	(and kept_none (nql kept_none :none) (gpu-picture-free kept_none))
	(. pairs :each (lambda (k p) (if (nql p :none) (gpu-pair-free p)))))
