(report-header "Render-rows: a frame by the nodes, a slice of the rows each, is the frame one task draws")

(import "gui/lisp.inc")
(import "./././system/data/rows_scene.inc")

;a status that keeps what it is told: a Label measures its text, and there is no
;font with no desktop
(defclass Rw-status () (View)
	(defmethod :set_text (text)
		(def this :text text)
		this))

(defq rw_shift 0 rw_canvas (rows-canvas +rw_width +rw_height) rw_status (Rw-status)
	rw_select (list (mail-mbox))
	rw_render (Render-rows rw_canvas "tests/system/data/rows_child.lisp" rw_status
		(lambda () (setf-> (str-alloc +rw_frame_size) (+rw_frame_count 12) (+rw_frame_shift rw_shift)))
		(const rw-draw) (lambda () "12 boxes")))
(. rw_canvas :set_canvas_flags +canvas_flag_antialias)
(defun rw-pixels ()
	(defq out (string-stream (cat "")))
	(pixmap-write (getf rw_canvas +canvas_pixmap 0) out 32)
	(str out))
(defun rw-frames (num)
	; (rw-frames num) -> (pixels ...)
	;so many frames, each a shift further, and what is on the canvas after each
	(map! (lambda ()
		(setq rw_shift (* (!) 5))
		(. rw_render :next)
		(while (. rw_render :busy)
			(mail-timeout (first rw_select) 10000 0)
			(. rw_render :read rw_select 0)
			(. rw_render :tick))
		(rw-pixels)) '() 0 num))

(assert-true "it starts in this task" (eql (. rw_render :mode) :here))
(defq rw_here (rw-frames 6))
(assert-true "which draws a frame unlike the next" (nql (first rw_here) (second rw_here)))
;as if they had taken half a second, so that it is said, however fast this is
(def rw_render :frames_us +second)
(rw-frames 1)
(assert-true "how long a frame takes is said, of what, and by whom"
	(ends-with "ms a frame, 12 boxes, one task" (get :text rw_status)))
(cond
	((. rw_render :nodes :t)
		;till its children say they are ready the frames are drawn here
		(until (eql (get :how rw_render) :farm)
			(mail-timeout (first rw_select) 10000 0)
			(. rw_render :read rw_select 0)
			(unless (. rw_render :busy) (. rw_render :next)))
		(while (. rw_render :busy)
			(mail-timeout (first rw_select) 10000 0)
			(. rw_render :read rw_select 0))
		(assert-list-eq "the nodes draw them the same, to the byte, and it is they who drew them, each box by one of them or more" (list :t :farm :t) (list
			(if (every (const eql) rw_here (rw-frames 6)) :t)
			(get :how rw_render)
			(>= (get :drawn rw_render) 12)))
		(def rw_render :frames_us +second)
		(rw-frames 1)
		(assert-true "and it is said" (ends-with "drawn over the slices" (get :text rw_status)))
		(assert-list-eq "put back to one task it is, with the same frames" '(:nil :t) (list
			(. rw_render :nodes :nil)
			(if (every (const eql) rw_here (rw-frames 6)) :t))))
	(:t (assert-true "with no shared memory it says so" (found? (get :text rw_status) "no shared memory"))
		(assert-eq "and stays in this task" :here (. rw_render :mode))))
(. rw_render :close)
