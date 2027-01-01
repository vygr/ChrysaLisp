;;;;;;;;;;;;;;;;;;
; textfield widget
;;;;;;;;;;;;;;;;;;

(import "././label/lisp.inc")
(import "././font/lisp.inc")
(import "lib/consts/chars.inc")
(import "lib/files/urls.inc")
(import "service/clipboard/app.inc")

;module
(env-push)

(defq ;how wide the cursor is
	+cursor_width 2)

(defun text-left ()
	;where in the field its text starts, past whatever border and room the
	;user's look has: what is drawn or pressed on is measured from there
	(raise :label_flow :label_text)
	(+ (first (. label_flow :get_pos)) (first (. label_text :get_pos))))

(defun setoffset ()
	;adjust text offset, so the cursor is in the room there is for text
	(raise :clear_text :label_flow :label_text :font :cursor)
	(bind '(tw th) (font-glyph-bounds font (slice clear_text 0 cursor)))
	(bind '(w h) (. label_flow :get_size))
	;no text at all is as wide as the gap a font has before its first letter
	(defq offset (get :offset label_text) gap (first (font-glyph-bounds font "")))
	(cond
		((> (+ tw offset +cursor_width) w)
			(setq offset (- w tw +cursor_width)))
		((< (+ tw offset) gap)
			(setq offset (- gap tw))))
	(set label_text :offset offset))

(defun drop-selected ()
	;what is selected out of the text, the cursor where it was, if any is
	(when (/= cursor anchor)
		(defq start (min anchor cursor))
		(setq clear_text (erase clear_text start (max anchor cursor))
			cursor start anchor start)))

(defun copy-selected ()
	;what is selected to the clipboard
	(clip-put-rpc (slice clear_text (min anchor cursor) (max anchor cursor))))

(defun put-text (text)
	;typed or pasted, in place of what is selected
	(drop-selected)
	(setq clear_text (insert clear_text cursor text)
		cursor (+ cursor (length text)) anchor cursor))

(defun mouse-place (event)
	;the place in the text the mouse is at. The text that is shown is that of
	;the last layout. If the text was set since, (:set_text), to one that is
	;shorter, a place past its end is its end
	(raise :text :font :label_text)
	(defq rx (- (getf event +ev_msg_mouse_rx) (text-left) (get :offset label_text)) at -1)
	(while (and (<= (++ at) (length text))
			(> rx (first (font-glyph-bounds font (slice text 0 at))))))
	(max 0 (min (dec at) (length (get :clear_text this)))))

(defclass Textfield () (Label)
	; (Textfield) -> textfield
	;with no cursor till it is first laid out, at the end of what it has then
	(def this :cursor :nil :anchor :nil :clear_text "" :hint_text "" :text ""
		:mode :nil :state 1)

	(defmethod :draw ()
		; (. textfield :draw) -> textfield
		;the ink of its words, the hint's or the text's, is found as it is
		;drawn, in the window it is in. Laid out it may be in nothing yet,
		;a window of a page of Docs that is being made
		(def this :ink (get (if (get :hinting this) :ink_hint :ink_no_hint) this))
		(def this :paper (get :paper_field this))
		(bind '(w h) (. this :get_size))
		(if (> (ifn (get :border_radius this) 0) 0)
			(progn (defq gap (ifn (get :border_gap this) 0))
				(. this :ctx_skin :border_skin_sunk (abs (get :border this)) (get :border_radius this)
					(get :paper_field this) gap gap (- w gap gap) (- h gap gap)))
			(.super this :draw))
		(raise :font :text :cursor :anchor :label_text)
		(when text
			;the cursor is in the gap before the letter it is at
			(defq left (- (+ (text-left) (get :offset label_text)) +cursor_width))
			(bind '(tw th) (font-glyph-bounds font (slice text 0 cursor)))
			(when (/= cursor anchor)
				(bind '(sw &ignore) (font-glyph-bounds font (slice text 0 (min anchor cursor))))
				(bind '(sw1 &ignore) (font-glyph-bounds font (slice text 0 (max anchor cursor))))
				(.-> this
					(:ctx_set_color (get :ink_hint this))
					(:ctx_filled_box (+ left sw) (>>> (- h th) 1) (+ (- sw1 sw) +cursor_width) th)))
			(.-> this
				(:ctx_set_color (get :ink this))
				(:ctx_filled_box (+ left tw) (>>> (- h th) 1) +cursor_width th)))
		this)

	(defmethod :layout ()
		; (. textfield :layout) -> textfield
		(unless (get :cursor this)
			(defq cursor (length (get :clear_text this)))
			(def this :cursor cursor :anchor cursor))
		(cond
			((eql (defq text (get :clear_text this)) "")
				(defq text (get :hint_text this) mode :nil)
				(def this :hinting :t))
			(:t (defq mode (get :mode this))
				(def this :hinting :nil)))
		(if mode (setq text (pad "" (length text) "******************")))
		(unless (eql text (get :text this))
			(def this :text text)
			(label-measure this))
		(.super this :layout))

	(defmethod :solid ()
		; (. textfield :solid) -> :t | :nil
		(and (<= (ifn (get :border_radius this) 0) 0) (view-solid? (ifn (get :paper_field this) 0))))

	(defmethod :constraint ()
		; (. textfield :constraint) -> (width height)
		(bind '(w h) (.super this :constraint))
		(list 128 h))

	(defmethod :set_text (text)
		; (. textfield :set_text text) -> textfield
		;the cursor at its end, none of it selected
		(defq cursor (length text))
		(def this :clear_text text :cursor cursor :anchor cursor)
		(.-> this :layout :dirty))

	(defmethod :get_text ()
		; (. textfield :get_text) -> text
		(get :clear_text this))

	(defmethod :key_down (event)
		; (. textfield :key_down event) -> textfield
		(raise :clear_text :cursor :anchor :mode)
		(defq key (getf event +ev_msg_key_key) mod (getf event +ev_msg_key_mod)
			cursor (min cursor (length clear_text)))
		(cond
			((bits? mod +ev_key_mod_control +ev_key_mod_meta)
				;control/command key
				(cond
					((= key (ascii-code "a"))
						;select all
						(setq anchor 0 cursor (length clear_text)))
					((= key (ascii-code "x"))
						;cut
						(unless (or mode (= cursor anchor))
							(copy-selected)
							(drop-selected)))
					((= key (ascii-code "c"))
						;copy
						(unless (or mode (= cursor anchor)) (copy-selected)))
					((= key (ascii-code "v"))
						;paste
						(defq data (clip-get-rpc))
						(put-text (slice data 0 (ifn (find "\n" data) -1))))))
			((bits? mod +ev_key_mod_shift)
				;shift key
				(cond
					((= key +key_left)
						;left
						(setq cursor (max 0 (dec cursor))))
					((= key +key_right)
						;right
						(setq cursor (min (length clear_text) (inc cursor))))
					((<= +char_space key +char_tilde)
						;insert char
						(put-text (char key)))))
			((or (= key +char_lf) (= key +char_cr))
				;enter action
				(setq anchor cursor)
				(. this :emit))
			((= key +char_backspace)
				;backspace
				(cond
					((drop-selected))
					((and (/= cursor 0) (/= (length clear_text) 0))
						(setq clear_text (erase clear_text (dec cursor) cursor)
							cursor (dec cursor))))
				(setq anchor cursor))
			((= key +char_delete)
				;delete
				(cond
					((drop-selected))
					((and (/= cursor (length clear_text)) (/= (length clear_text) 0))
						(setq clear_text (erase clear_text cursor (inc cursor)))))
				(setq anchor cursor))
			((= key +char_tab)
				;tab
				(setq clear_text (cat (slice clear_text 0 cursor)
						(url-ext clear_text cursor 1))
					anchor (length clear_text) cursor anchor))
			((= key +key_left)
				;left
				(if (= cursor anchor)
					(setq cursor (max 0 (dec cursor)))
					(setq cursor (min anchor cursor)))
				(setq anchor cursor))
			((= key +key_right)
				;right
				(if (= cursor anchor)
					(setq cursor (min (length clear_text) (inc cursor)))
					(setq cursor (max anchor cursor)))
				(setq anchor cursor))
			((<= +char_space key +char_tilde)
				;insert char
				(put-text (char key))))
		(lower :clear_text :cursor :anchor)
		;adjust text offset
		(setoffset)
		(.-> this (:constrain :t) :dirty_all))

	(defmethod :mouse_down (event)
		; (. textfield :mouse_down event) -> textfield
		(unless (eql (get :clear_text this) "")
			(def this :anchor (defq cursor (mouse-place event)) :cursor cursor :state -1)
			;adjust text offset
			(setoffset)
			(.-> this (:constrain :t) :dirty_all))
		this)

	(defmethod :mouse_up (event)
		; (. textfield :mouse_up event) -> textfield
		(when (/= (get :state this) 1)
			(def this :state 1))
		this)

	(defmethod :mouse_move (event)
		; (. textfield :mouse_move event) -> textfield
		(unless (or (eql (get :clear_text this) "") (= (get :state this) 1))
			(def this :cursor (mouse-place event))
			;adjust text offset
			(setoffset)
			(.-> this (:constrain :t) :dirty_all))
		this))

;module
(export-classes '(Textfield))
(env-pop)
