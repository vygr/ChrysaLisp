;the text apps, Edit and the Viewer, with no window opened, no clipboard and
;nothing of the user's read, for the tests of them: imported before the app,
;then (ek-start) once it is

;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "service/clipboard/app.inc")
;the clipboard, here only this
(defq ek_clip "")
(redefun clip-put-rpc (text) (setq ek_clip text))
(redefun clip-get-rpc () ek_clip)

;what the app's main has
(defq *running* :t *edit* :nil *regexp* :nil *ignore_case* :nil *syntax* :nil *whole_words* :nil *refresh_mode* :nil
	*macro_record* :nil *macro_actions* (list) *cursor_stack* (list) dictionary :nil match_window :nil match_flow :nil match_index -1
	*meta_map* :nil *open_files* (list) *current_file* :nil *msg* :nil)

(defun ek-start (edit)
	; (ek-start edit)
	;as main has it when its window opens, on a text with no file
	(setq *edit* edit *syntax* (Syntax) *refresh_mode* (list +refresh_mode_visible)
		*meta_map* (scatter (Emap) :files (Fmap 11)))
	(. edit :set_buffer (Document))
	(def edit :vdu_width +vdu_min_width :vdu_height +vdu_min_height :font (create-font +edit_font (page-scale +edit_size)))
	(set *vdu_lines* :font (get :font edit))
	(. *edit_flow* :add_back edit)
	(populate-vdu :nil)
	(vdu-resize +vdu_min_width +vdu_min_height))

(defun ek-text (text x y)
	; (ek-text text x y)
	;a text on its own, and the cursor at a place in it
	(.-> *meta_map* (:find :files) :empty)
	(populate-vdu :nil)
	(.-> *edit* (:paste text) (:set_cursor x y))
	(setq ek_clip "")
	(refresh))

(defun ek-now ()
	; (ek-now) -> text
	;every line of it ended, as a buffer has them, less the empty one it
	;keeps after the last
	(apply (const cat) (most (. (. *edit* :get_buffer) :get_buffer_lines))))

(defun ek-key (key)
	; (ek-key key) -> clip
	;what a key with control does
	((. *key_map_control* :find (code key)))
	ek_clip)

(defun ek-picked ()
	; (ek-picked) -> text
	;what is selected
	(. *edit* :copy))
