;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A picture drawn on a canvas, by this task or a slice of its rows by each node.
;
; An app that draws with Canvas has one thing to say, how the rows of a frame
; from y up to y1 are drawn, (draw canvas frame y y1) -> num, frame a str of all
; that is not the same from one frame to the next, and the number how many things
; it drew. Its (Render-rows) calls that here for all of the rows, or has a child
; on each node call it for some of them, straight onto the canvas's pixels, which
; are shared, (rows-canvas). The child is one call, (rows-child).
;
; The app makes a (Render-rows), says what a frame is, and from its timer calls
; (. render :next), if it is not (:busy), and (. render :tick). Its mail is read with
; (. render :read), as every render's is, ./render_farm.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./render_farm.inc")

;some rows for a child to draw: the key of the shared pixels, which rows, and
;the frame. Its answer, how many things it drew, -1 if it could not reach the
;pixels
(structure +rows +job_size
	(long shared)
	(uint y y1)
	(offset frame))
(structure +rows_reply +job_reply_size
	(int drawn))

(defun rows-canvas (width height)
	; (rows-canvas width height) -> canvas
	;one whose pixels the nodes can draw on, if this host has shared memory
	(ifn (canvas-shared width height 1) (Canvas width height)))

(defun rows-child (width height draw_fn)
	; (rows-child width height draw_fn)
	;the loop of a child that draws rows of a canvas of that size, by
	;(draw_fn canvas frame y y1) -> num. No rows at all is the app asking if
	;it is up, with all it needs for that frame made
	(defq rows_held (list))
	(job-child (const (* 5 +second)) (lambda (rows_msg &ignore)
		(bind '(rows_key rows_reply rows_shared rows_y rows_y1)
			(getf-> rows_msg +job_key +job_reply +rows_shared +rows_y +rows_y1))
		(defq rows_on (canvas-attach rows_held width height 1 rows_shared +canvas_flag_antialias))
		(mail-send rows_reply (setf-> (str-alloc +rows_reply_size)
			(+job_reply_key rows_key)
			(+rows_reply_drawn (if rows_on (draw_fn rows_on (slice rows_msg +rows_frame -1) rows_y rows_y1) -1)))))))

;module
(env-push)

;how often the status is said
(defq +said_every (/ +second 2))

;these are called by the methods of a render, so this is that

(defun rows-height ()
	(second (. (get :canvas this) :constraint)))

(defun rows-jobs (kind count ready)
	;the jobs of a frame for the nodes, a slice for each of them. More slices than
	;that was slower when it was timed, a shape near the edge of a slice is worked
	;on by both sides of it. Or, to ask if they are ready, each of no rows
	(defq rows_h (rows-height) rows_frame ((get :frame_fn this)) shared (canvas-key (get :canvas this)))
	(def this :drawn 0)
	(map! (lambda ()
		(cat (setf-> (str-alloc +rows_size)
				(+rows_shared shared)
				(+rows_y (if ready rows_h (/ (* (!) rows_h) count)))
				(+rows_y1 (if ready rows_h (/ (* (inc (!)) rows_h) count)))) rows_frame)) '() 0 count))

(defun rows-here (canvas)
	;a frame drawn here, all of it
	((get :draw_fn this) canvas ((get :frame_fn this)) 0 (rows-height)))

(defun rows-said (msg)
	;an answer of a frame
	(def this :drawn (+ (get :drawn this) (max 0 (getf msg +rows_reply_drawn)))))

(defun rows-whole ()
	;a frame is whole and shown: every so often how long one takes is said
	(raise :frames :frames_us)
	(setq frames (inc frames) frames_us (+ frames_us (get :took this)))
	(when (>= frames_us +said_every)
		(defq tenths (/ frames_us frames 100))
		(. (get :status this) :set_text (cat (str (/ tenths 10)) "." (str (% tenths 10)) "ms a frame, "
			((get :what_fn this)) ", " (cond
				((eql (get :how this) :farm)
					(cat (str (length (lisp-nodes :t))) " nodes, " (str (get :drawn this)) " drawn over the slices"))
				((eql (get :mode this) :here) "one task")
				((get :no_farm this) "one task, the nodes can not reach the pixels")
				("one task, while the nodes get ready"))))
		(setq frames 0 frames_us 0))
	(lower :frames :frames_us))

(defclass Render-rows (canvas child status frame_fn draw_fn what_fn) (Render-work canvas child)
	; (Render-rows canvas child status frame_fn draw_fn what_fn) -> render
	;frames of a canvas, (rows-canvas), by this task or by a farm of child,
	;whose loop is (rows-child), a slice of the rows each. (frame_fn) -> str is all a
	;frame is of, asked once a frame; (draw_fn canvas frame y y1) -> num draws rows
	;of it, the same function the child has. How long a frame takes is said on
	;status, a Label, with (what_fn) -> str, what is drawn, "450 bubbles". It
	;starts in this task, (:nodes) has the nodes draw
	(def this :jobs_fn (const rows-jobs) :here_fn (const rows-here) :reply_fn (const rows-said)
		:status status :frame_fn frame_fn :draw_fn draw_fn :what_fn what_fn
		:drawn 0 :frames 0 :frames_us 0 :mode :here)

	(defmethod :nodes (on)
		; (. render :nodes on) -> :nil | :t
		;the frames drawn by all the nodes from the next, or by this task. :nil if it
		;is this task, as it is with no shared memory for the nodes to draw on
		(when (and on (= (canvas-key (get :canvas this)) 0))
			(. (get :status this) :set_text "This host has no shared memory for the nodes to draw on")
			(setq on :nil))
		(. this :mode (if on :cpu :here))
		on)

	(defmethod :next ()
		; (. render :next) -> render
		;a frame of the moment: out with the nodes, or drawn here
		(if (. this :frame) (rows-whole))
		this)

	(defmethod :mail (idx msg)
		; (. render :mail idx msg) -> :nil | :t
		;what came to mailbox idx of the render's. :t if a frame that was out is
		;now whole and shown
		(when (.super this :mail idx msg)
			(rows-whole)
			:t)))

;module
(export-classes '(Render-rows))
(env-pop)
