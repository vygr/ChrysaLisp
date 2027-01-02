;;;;;;;;;;;;;
; the page
;;;;;;;;;;;;;

(defun picture-held (idx kind said)
	; (picture-held idx kind str) -> (idx holder rows row)
	;the picture of a part, or the piece of a file, as Docs has it on a page, so in a scroll if it is wider than that, and how many rows it
	;covers, none if it can not be read. In the window as it is made, for what it finds there
	(unless (defq held (some (# (if (= (first %0) idx) %0)) *pictures*))
		(def (defq holder (Flow)) :flow_flags +flow_down_fill :min_width (first (. *talk* :get_size)) :font_terminal_small (get :font_terminal *env*))
		(. *talk* :add_front holder)
		(defq state (if (eql kind :piece) :file :image))
		(catch ((handler-func state) state holder said) :t)
		(defq char_h (second (.-> *page* :get_vdu_text :char_size)))
		(push *pictures* (setq held (list idx holder (/ (+ (second (. holder :pref_size)) (dec char_h)) char_h) 0))))
	held)

(defun part-laid (idx before)
	; (part-laid idx rows) -> rows
	;a part after the rows before it, a picture as the empty rows that it covers
	(bind '(kind text) (elem-get *parts* idx))
	(cond
		((find kind '(:picture :piece))
			(defq held (picture-held idx kind text) none (nums))
			(elem-set held +held_row (length before))
			(if (= (elem-get held +held_rows) 0) (cat before (part-rows :why (cat text " can not be shown") (get :vdu_width *page*)))
				(cat before (map! (# none) '() 0 (inc (elem-get held +held_rows))))))
		((cat before (part-rows kind text (get :vdu_width *page*))))))

(defun pictures-place ()
	;each over its rows, wherever they are now
	(bind '(& char_h) (.-> *page* :get_vdu_text :char_size))
	(each (lambda ((& holder rows row))
			(bind '(x y w h) (. holder :get_bounds))
			(bind '(nw nh) (. holder :get_constraint))
			(defq ny (* (- row *top*) char_h))
			(unless (and (= y ny) (= w nw) (= h nh)) (. holder :change_dirty 0 ny nw nh)))
		*pictures*))

(defun pictures-drop ()
	(each (lambda ((& holder &ignore)) (. holder :sub)) *pictures*)
	(setq *pictures* (list)))

(defun page-rows ()
	;every row there is: those of the parts that are whole, kept, and those of the last
	(defq last_part (dec (length *parts*)))
	(while (< *done* last_part)
		(setq *rows* (part-laid *done* *rows*))
		(++ *done*))
	(if (< last_part 0) *rows* (part-laid last_part *rows*)))

(defun page-text (rows)
	;the rows as the text of the panel, which a place in it is found by
	(setq *picking* (length rows))
	(.-> *page* :get_buffer (:stream_load (string-stream (join (map (const row-says) rows) "\n")))))

(defun page-picked ()
	; (page-picked) -> :nil | :t
	;is any of it selected
	(and *picking* (some (lambda ((cx cy ax ay &ignore)) (or (/= cx ax) (/= cy ay))) (.-> *page* :get_buffer :get_cursors))))

(defun page-show ()
	;what is in sight, the end of it if that is where it was
	(defq rows (page-rows) high (get :vdu_height *page*) most_top (max 0 (- (length rows) high)))
	(setq *top* (if *follow* most_top (clamp *top* 0 most_top)) *follow* (= *top* most_top) *stale* :nil)
	(def (. *slider* :dirty) :maximum most_top :portion high :value *top*)
	(.-> *page* :get_vdu_text (:load (map! (const row-drawn) (list rows) *top* (min (length rows) (+ *top* high))) 0 0 -1 -1))
	(. *page* :set_scroll 0 *top*)
	(pictures-place)
	(when *picking*
		(if (/= (length rows) *picking*) (page-text rows))
		(.-> *page* :underlay :dirty)))

(defun page-pick (on)
	;a cursor in the page, and what is selected by it, or neither
	(unless (eql (not on) (not *picking*))
		(if on (page-text (page-rows))
			(setq *picking* :nil)
			(.-> *page* :get_buffer (:set_cursor 0 0)))
		(. *page* :set_ink_color (if on +argb_grey12 0))
		(.-> *page* :underlay :dirty)))

(defun page-scroll (by)
	(setq *top* (max 0 (+ *top* by)) *follow* :nil)
	(page-show))

(defclass Talk (page) (View)
	; (Talk page) -> talk
	;what holds the page, all of its size, and over it the pictures that are in it, which are put where they are to be.
	;It is not a layer that the mouse goes through: what is in one of those gets none of it
	(def this :page page)
	(. this :add_back page)

	(defmethod :constraint () (. (get :page this) :get_constraint))

	(defmethod :layout ()
		(bind '(w h) (. this :get_size))
		(. (get :page this) :change 0 0 w h)
		(. this :mark_solid))

	(defmethod :mouse_wheel (event)
		; (. talk :mouse_wheel event) -> talk
		;of the page, and what a picture in a scroll has no use for
		(if (/= (defq turn (getf event +ev_msg_wheel_y)) 0) (page-scroll (* -3 turn)))
		this)

	;what is behind it is seen round its letters
	(defmethod :solid () :nil)

	(defmethod :draw () this))

(defun page-clear (parts)
	;another talk, or the same from its start
	(page-pick :nil)
	(pictures-drop)
	(setq *parts* parts *rows* (list) *done* 0 *follow* :t *stale* :t))

(defun page-size ()
	;as many cells as there is room for, all of it laid in them again
	(bind '(w h) (. *page* :max_size))
	(set *page* :vdu_width (max 8 w) :vdu_height (max 1 h))
	(. *page* :constrain)
	(page-pick :nil)
	(pictures-drop)
	(setq *rows* (list) *done* 0)
	(page-show))

(defclass Page () (Edit)
	; (Page) -> page
	;what was said, to be read and copied from, an Edit that nothing is typed in
	(. this :set_buffer (Document 0))

	(defmethod :mouse_down (event)
		; (. page :mouse_down event) -> page
		(page-pick :t)
		(.super this :mouse_down event)
		(page-show)
		this)

	(defmethod :mouse_wheel (event)
		; (. page :mouse_wheel event) -> page
		(. (penv this) :mouse_wheel event)
		this)

	(defmethod :mouse_move (event)
		; (. page :mouse_move event) -> page
		;past the top or the foot of it the page goes too
		(.super this :mouse_move event)
		(bind '(& y) (. this :char_pos event))
		(page-scroll (cond ((< y *top*) -1) ((>= y (+ *top* (get :vdu_height this))) 1) (0)))
		this)

	(defmethod :mouse_up (event)
		; (. page :mouse_up event) -> page
		(.super this :mouse_up event)
		(case (getf event +ev_msg_mouse_count)
			(2 (. this :select_word))
			(3 (. this :select_line))
			(4 (. this :select_paragraph)))
		(page-show)
		this))

(defun status (text)
	;what is said, and if the model is in memory, where the server says so
	(setq *said* text)
	(. *status* :set_text (join (filter (const nempty?) (list text (ifn *state* ""))) "   |   ")))

(defun ask-shown ()
	; (ask-shown) -> :nil | ask
	;the question that is being answered of the session that is shown
	(some (# (if (eql (elem-get %0 +ask_session) *session*) %0)) *asks*))

(defun state-ask ()
	;if the model is in memory, asked by a task of its own, each second while a question waits, else now and then
	(++ *ticks*)
	(when (and (or (ask-shown) (= (% *ticks* +state_every) 0)) (> (- (pii-time) *state_asked*) +state_patience))
		(setq *state_asked* (pii-time))
		;of one that is not here all there is to say is that it is not
		(if (model-local? *url*)
			(task-away "lib/agent/chat.inc" `(list (chat-state ,*url*)) (elem-get *select* +select_state)))))

(defun settings-took ()
	;the settings as they are kept, read as it starts and after the window of them has gone
	(bind '(url model key &ignore) (model-settings))
	(setq *url* url *model* model *api_key* key *setup* :nil *state_asked* 0
		*state* (unless (model-local? url) (cat "NOT on this machine: " (model-host url))))
	(status *said*))

(defun action-setup ()
	;one window of them at a time
	(unless (and *setup* (mail-validate *setup*))
		(setq *setup* (settings-ask (elem-get *select* +select_setup)))))

(defun yes-show ()
	;the two buttons for a change are lit while there is one to be said yes or no to
	(defq waits (and (defq ask (ask-shown)) (elem-get ask +ask_waits)))
	(. *main_toolbar* :set_states (list :nil :nil :nil :nil :nil waits waits :nil)))

(defun doing-show ()
	;what the question of the session shown is at, and for how long it has been asked
	(when (defq ask (ask-shown))
		(status (if (elem-get ask +ask_waits) "Enter to make this change, Esc to leave it"
				(str (elem-get ask +ask_doing) ", " (/ (- (pii-time) (elem-get ask +ask_began)) +second) " s")))))

(defun part-add (kind text)
	;a bit more of what it says, or something else it says or does
	(cond
		((eql kind :thought))
		((and (eql kind :text) (nempty? *parts*) (eql (first (defq part (last *parts*))) :text))
			(elem-set part 1 (cat (second part) text)))
		((push *parts* (list kind text))))
	(yes-show)
	(setq *stale* :t))

;;;;;;;;;;;;;;
; the sessions
;;;;;;;;;;;;;;

(defun session-button (text lit)
	; (session-button text lit) -> button
	(def (defq button (Button)) :text text :border 0 :paper (if lit +argb_grey4 +argb_black) :ink (if lit +argb_white +argb_grey12)
		:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	(view-variant button :font :font_body)
	button)

(defun session-item (at)
	; (session-item index) -> button
	;the row of a session, asked for by the list as it comes into sight
	(bind '(id title &ignore) (elem-get *known* at))
	(def (defq button (session-button title (eql id *session*))) :session id)
	(. button :connect +event_session))

(defun sessions-show ()
	;the list, as the service has it now
	(setq *known* (model-sessions))
	(. *sessions* :set_count (length *known*))
	(.-> *sessions_scroll* :layout :dirty_all))

(defun session-show (id)
	;another session, or "" a new one, to be made when something is said in it
	(setq *session* id *dropping* :nil)
	(page-clear (if (eql id "") (list) (talk-parts (ifn (model-talk id) '()))))
	(status "")
	(doing-show)
	(yes-show)
	(.-> *sessions* :refresh))

(defun ask-ended (began why timings)
	;the talk as the service has it, and how it went
	(page-clear (talk-parts (ifn (model-talk *session*) '())))
	(yes-show)
	(and why (nql why "stopped") (push *parts* (list :why why)))
	(status (cond
		(why (if (eql why "stopped") why "it did not end well"))
		((and timings (defq rate (pfind timings :predicted_per_second))) (str (/ (- (pii-time) began) +second) " s, " (n2i rate) " words a second"))
		(""))))

;;;;;;;;;
; actions
;;;;;;;;;

(defun action-close () (setq *running* :nil))

(defun action-minimise () (. *window* :fit) (page-size))

(defun action-maximise () (. *window* :fit :t) (page-size))

(defun action-layout () (page-size))

(defun action-scroll ()
	(defq at (get :value *slider*))
	(page-scroll (- at *top*)))

(defun words-known ()
	; (words-known) -> completer
	;English, the names of every function and macro, and what is at the root of the system, the commonest by how often
	;they are in its own documents
	(defq words (Dictionary 16381))
	(lines! (lambda (line)
			(task-slice)
			(each (# (. words :insert_word %0)) (split line " "))
			:nil)
		(file-stream "lib/text/english.txt"))
	(each (lambda (file)
			(lines! (lambda (line)
					(task-slice)
					(if (starts-with "### " line) (. words :insert_word (slice line 4 -1)))
					:nil)
				(file-stream file)))
		'("docs/reference/functions.md" "docs/reference/macros.md"))
	(each (# (unless (starts-with "." %0) (. words :insert_word %0))) (first (dir-list ".")))
	(each (# (. words :count_words (file-stream %0))) (files-all "docs/ai_digest" '(".md")))
	;a name with a - in it that the documents have more than the once is one, the natives are in no list
	(each (# (and (find "-" %0) (<= (ascii-code "a") (code %0) (ascii-code "z")) (> (. words :used %0) 1) (. words :insert_word %0))) (. words :met))
	(Completer words))

(defun tab-words ()
	;the word or the path being typed filled in, and the choices there are said, the one that is in the line in [ ]
	(unless *completer*
		(status "reading the words")
		(setq *completer* (words-known))
		(status ""))
	(bind '(text cursor choices at) (. *completer* :tab (. *words* :get_text) (get :cursor *words*)))
	(. *words* :set_text text)
	(def *words* :cursor cursor :anchor cursor)
	;from the one in the line on, as there may be more than there is room for
	(defq shown (map (# (cat (if (= (!) at) "[" "") (trim %0) (if (= (!) at) "]" ""))) choices) from (max 0 at))
	(status (join (cat (slice shown from -1) (slice shown 0 from)) "   ")))

(defun history-add (words)
	;a question kept, as the Terminal keeps a line: each the once, the last asked last
	(if (defq i (find words *history*)) (setq *history* (erase *history* i (inc i))))
	(push *history* words)
	(if (> (length *history*) +history_most) (setq *history* (slice *history* (- -1 +history_most) -1)))
	(setq *history_at* (length *history*)))

(defun history-move (by)
	;an earlier question or a later in the line, and past the last what was being typed
	(if (= *history_at* (length *history*)) (setq *draft* (. *words* :get_text)))
	(setq *history_at* (max 0 (min (length *history*) (+ *history_at* by))))
	(. *words* :set_text (if (= *history_at* (length *history*)) *draft* (elem-get *history* *history_at*))))

(defun action-new () (session-show ""))

(defun action-session ()
	(if (defq button (. *window* :find_id (getf *msg* +ev_msg_action_source_id))) (session-show (get :session button))))

(defun change-say (word text)
	; (change-say word text) -> :nil | :t
	;what is wanted of a change that waits to hear it
	(when (and (defq ask (ask-shown)) (elem-get ask +ask_waits))
		(elem-set ask +ask_waits :nil)
		(mail-send (elem-get ask +ask_child) word)
		(elem-set ask +ask_doing text)
		(doing-show)
		(yes-show)
		:t))

(defun action-yes () (change-say "yes" "making it"))

(defun action-no () (change-say "no" "left as it was"))

(defun action-stop ()
	;of a change that waits it is no, and it goes on, else it leaves off
	(unless (action-no)
		(when (defq ask (ask-shown))
			(mail-send (elem-get ask +ask_child) "stop")
			(elem-set ask +ask_doing "leaving off")
			(doing-show))))

(defun action-copy ()
	;what is selected, if some is, else the last it said
	(defq rows (page-rows) text (if (page-picked)
		(join (map (lambda (csr)
				(bind '(cx cy ax ay) (csr-sort csr))
				(rows-copy rows cx cy ax ay))
			(.-> *page* :get_buffer :get_cursors_sorted)) "\n")
		(second (ifn (some! (# (if (eql (first %0) :text) %0)) (list *parts*) :nil (length *parts*) 0) '(:text "")))))
	(when (nempty? text)
		(clip-put-rpc text)
		(status "copied")))

(defun action-drop ()
	;gone for good, so it is asked for twice
	(cond
		((eql *session* "") :nil)
		((nql *dropping* *session*)
			(setq *dropping* *session*)
			(status "press it again to delete this session"))
		((defq why (model-drop *session*)) (setq *dropping* :nil) (status why))
		(:t (sessions-show) (session-show ""))))

(defun action-say ()
	;what is typed asked of it, by a child, one question at a time in a session
	(defq words (trim (. *words* :get_text)))
	(cond
		((empty? words) (action-yes))
		((ask-shown) (status "it is still answering, Esc to stop it"))
		((not (task-started? (defq child (open-child "apps/desktop/agent/child.lisp" +kn_call_pin)))) (status "no task could be started"))
		(:t (mail-send child (tree-str (pmap :key (++ *keys*) :window (hex-encode (elem-get *select* +select_child))
				:url *url* :model *model* :api_key *api_key* :session *session* :words words)))
			(push *asks* (list *keys* child *session* :nil (pii-time) "waiting for the model"))
			(push *parts* (list :user words))
			(history-add words)
			(setq *follow* :t *stale* :t *dropping* :nil)
			(. *words* :set_text "")
			(doing-show))))

;keys typed with the mouse on anything but the line are typed in it all the same, and so is what is pasted
(defun words-put (text &optional back)
	;text in the line where its cursor is, in the place of what is selected, or with none of that and back the letter before it
	(defq line (. *words* :get_text) from (min (get :cursor *words*) (get :anchor *words*)) to (max (get :cursor *words*) (get :anchor *words*)))
	(and back (= from to) (setq from (max 0 (dec from))))
	(. *words* :set_text (cat (slice line 0 from) text (slice line to -1)))
	(def *words* :cursor (defq at (+ from (length text))) :anchor at)
	(.-> *words* :layout :dirty))

(defun action-insert (text) (words-put text))

(defun action-backspace () (words-put "" :t))

(defun action-paste ()
	;it is one line, so the lines of what is pasted are joined, and a tab is a space
	(words-put (join (filter (const nempty?) (map (# (trim %0 " ")) (split (join (split (clip-get-rpc) "\t\r") " ") "\n"))) " ")))

;;;;;;;;
; config
;;;;;;;;

(defun config-default () (scatter (Emap) :version +config_version :session "" :history (list) :typed "" :bounds (list)))

(defun config-now ()
	; (config-now) -> str
	;what there is to keep, as it is now, to tell if it has changed
	(str *session* " " (. *window* :get_bounds) " " (length *history*) " " (if (empty? *history*) "" (last *history*)) " " (. *words* :get_text)))

(defun config-load ()
	;and the window where it was and the size it was, no less than it can be and as far as the screen lets it
	(setq *config* (config-kept +config_file +config_version (config-default))
		*session* (. *config* :find :session) *history* (. *config* :find :history) *history_at* (length *history*))
	(. *words* :set_text (. *config* :find :typed))
	(bind '(w h) (. *window* :pref_size))
	(when (= (length (defq kept (. *config* :find :bounds))) 4)
		(bind '(kx ky kw kh) kept)
		(bind '(x y w h) (view-fit kx ky (max kw w) (max kh h)))
		(. *window* :change x y w h)
		:t))

(defun config-save ()
	;written only if something is other than it was, so it can be asked for as often as is liked
	(when (nql (defq now (config-now)) *kept*)
		(setq *kept* now)
		(config-keep +config_file (scatter *config* :session *session* :history *history*
			:typed (. *words* :get_text) :bounds (cat (list) (. *window* :get_bounds))))))
