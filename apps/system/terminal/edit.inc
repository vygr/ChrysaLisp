;;;;;;;;;;;;;;;;;
; editing actions
;;;;;;;;;;;;;;;;;

(defun insert-line-wrapped (buffer line wrap_width)
	;so many characters to a line, none of them cut
	(bind '(cx cy &ignore) (. buffer :get_cursor))
	(defq room (- wrap_width (length (utf8-cells (slice (. buffer :get_text_line cy) 0 cx)))) from 0)
	(while (< (defq to (utf8-place line room from)) (length line))
		(.-> buffer (:insert (slice line from to)) (:insert +char_class_lf))
		(setq from to room wrap_width))
	(. buffer :insert (slice line from -1)))

(defun wrap-text (text &optional wrap_width)
	(setd wrap_width +max_int)
	(defq first_line :t)
	(while (defq idx (find +char_class_lf text))
		(when (> idx 0) (task-slice)
			;expand tabs on the current line
			(defq line (expand (slice text 0 idx) (. buffer :get_tab_width) (if first_line x 0)))
			(insert-line-wrapped buffer line wrap_width))
		(. buffer :insert +char_class_lf)
		(setq text (slice text (inc idx) -1) first_line :nil))
	(when (> (length text) 0)
		;expand tabs on any remaining text
		(setq text (expand text (. buffer :get_tab_width) (if first_line x 0)))
		(insert-line-wrapped buffer text wrap_width)))

(defun action-insert (text &optional wrap_width)
	(input-cursor (wrap-text text wrap_width))
	(bind '(w h) (. buffer :get_size))
	(when (> h (get :terminal_lines *env*))
		(.-> buffer (:set_cursor 0 0 0 (- h (get :terminal_lines *env*))) :delete)
		(setq *cursor_y* (- *cursor_y* (- h (get :terminal_lines *env*))))
		(. buffer :set_cursor *cursor_x* *cursor_y*))
	(refresh))

(defun action-backspace ()
	(input-cursor (if (or (> x *margin_x*) (/= x ax)) (. buffer :backspace)))
	(refresh))

(defun action-delete ()
	(input-cursor (. buffer :delete))
	(refresh))

(defun action-tab ()
	(unless *pipe*
		(input-cursor
			(defq cmd (typed-line y))
			(. buffer :insert (url-ext cmd (- x *margin_x*))))
		(refresh)))

(defun action-break ()
	(input-cursor
		(bind '(x y &ignore) (. *edit* :clip_cursor +max_int y))
		(. buffer :set_cursor x y)
		(cond
			(*pipe*
				;active pipe so feed it
				(. *pipe* :write (cat (typed-line y) +char_class_lf))
				(. buffer :insert +char_class_lf))
			(:t ;no active pipe
				(defq cmd (typed-line y))
				(. buffer :insert (const (cat +char_class_lf +char_class_lf)))
				(cond
					((nql cmd "")
						;start pipe
						(catch (setq *pipe* (Pipe cmd *select*)) (progn (setq *pipe* :nil) :t))
						(if *pipe*
							;push new line history entry if not same as last entry
							(unless (eql cmd "")
								(bind '(history) (gather *meta_map* :history))
								(if (defq i (find cmd history))
									(setq history (erase history i (inc i))))
								(push history (trim cmd))
								(scatter *meta_map* :history history)
								(setq *history_idx* (length history)))
							;error with pipe
							(. buffer :insert (cat "Pipe Error !"
									+char_class_lf +char_class_lf
									(get :terminal_prompt *env*)))))
					(:t (. buffer :insert (get :terminal_prompt *env*)))))))
	(refresh))

(defun action-escape ()
	;EOF: the command is told its input has ended, and the pipe is closed
	;when it has, as any that ends. To close it here waited for the command
	;to end, and one that did not end held the window, abort too
	(if *pipe* (. *pipe* :eof)))

(defun action-abort ()
	(when *pipe*
		(input-cursor
			;abort
			(. *pipe* :abort)
			(setq *pipe* :nil)
			(. buffer :insert (cat +char_class_lf (get :terminal_prompt *env*))))
		(setq *margin_x* *cursor_x*)
		(refresh)))
