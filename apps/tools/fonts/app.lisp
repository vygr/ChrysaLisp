(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/files/files.inc")
(import "service/clipboard/app.inc")
(import "apps/system/files/picker.inc")

(enums +event +event_size
	(enum open)
	(enum copy))

(enums +select 0
	(enum main tip picker))

(defun num-to-hex-str (%0)
	(cat "0x" (short-to-hex-str %0)))

(defun win-refresh (ctf)
	;a font of the host's, (create-font) reads it, so files only
	(defq font (create-font ctf 42) grid_width 8 grid_height 0
		ranges (reverse (font-glyph-ranges font)) drawn_rows (list)
		;the code of each row, and beside them the characters, a group
		symbols (Flow) code_grid (Grid) symbol_grid (Grid))
	(setq *file* ctf)
	(def *window_title* :text (cat "Fonts -> " (path-stem ctf)))
	(while (defq s (pop ranges) e (pop ranges))
		(defq s (logand s (neg grid_width)) e (align e grid_width) n (/ (- e s) grid_width))
		(each! (lambda () (defq row_idx (!)) (defq c (+ s (* row_idx grid_width)))
				(unless (find c drawn_rows)
					(push drawn_rows c)
					(setq grid_height (inc grid_height))
					(def (defq l (Label)) :border 0 :min_width 56 :text (num-to-hex-str c)
						:flow_flags (const (bit-mask +flow_flag_align_hcenter +flow_flag_align_vcenter)))
					(view-variant l :font :font_small_terminal)
					(. code_grid :add_child l)
					(each! (lambda () (def (. (defq l (Button)) :connect +event_copy)
								:border 1 :border_pad 2 :border_gap 0
								:flow_flags (const (bit-mask +flow_flag_align_hcenter +flow_flag_align_vcenter))
								:text (num-to-utf8 (!)) :tip_text (num-to-hex-str (!)))
							(. symbol_grid :add_child l)) '() c (+ c grid_width)))) '() 0 n))
	(def code_grid :grid_width 1 :grid_height grid_height)
	(def symbol_grid :grid_width grid_width :grid_height grid_height :font font)
	(view-variant symbol_grid :paper :paper_toolbar)
	;as tall as each other, so a row of one is beside its row of the other
	(def symbols :flow_flags +flow_right_fill)
	(.-> symbols (:add_child code_grid) (:add_child symbol_grid))
	(. *symbol_scroll* :add_child symbols)
	(def *symbol_scroll* :want_height (min (second (. symbols :get_size)) 720))
	(. *window* :fit))

;the font shown, opened by the file picker, which keeps where fonts were
;taken from and the last one, shown again as it starts; the second of the
;tree's if none was
(defq id :t *file* (ifn (file-pick-last "fonts") (second (sort (files-all "fonts/" '(".ctf"))))))

(ui-window *window* ()
	(ui-title-bar *window_title* "" (+sym_close) +event_close)
	(ui-tool-bar *main_toolbar* ()
		(ui-buttons (+sym_open) +event_open))
	(ui-scroll *symbol_scroll* +scroll_flag_vertical (:min_height 128 :fit_width 100)))

(defun tooltips ()
	(def *window* :tip_mbox (elem-get select +select_tip))
	(ui-tool-tips *main_toolbar*
		'("open")))

(defun main ()
	(defq select (task-mboxes +select_size) *picker* (Picker (elem-get select +select_picker)))
	(tooltips)
	(win-refresh *file*)
	(. *window* :open)
	(while id
		(defq *msg* (mail-read (elem-get select (defq idx (mail-select select)))))
		(cond
			((= idx +select_tip)
				;tip time mail
				(. *window* :tip *msg*))
			((= idx +select_picker)
				(if (defq file (. *picker* :took *msg*)) (win-refresh file)))
			((= (setq id (getf *msg* +ev_msg_target_id)) +event_close)
				(setq id :nil))
			((= id +event_open)
				;at the font shown
				(. *picker* :ask :open "Open font..." *file* ".ctf" :nil "fonts" :nil '("fonts")))
			((= +event_copy id)
				(clip-put-rpc (to-lower (get :tip_text
							(. *window* :find_id (getf *msg* +ev_msg_action_source_id))))))
			((. *window* :event *msg*))))
	(. *picker* :close)
	(. *window* :close))
