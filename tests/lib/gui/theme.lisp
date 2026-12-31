(report-header "Theme: what a desktop looks like and its symbol font, kept, and changed in a window that is open")

(import "usr/env.inc")
(import "gui/lisp.inc")

;the symbol fonts, the themes there are, and the two a user has
(assert-true "the first of the symbol fonts is Light, and each one's font is there" (and (eql (first (first +theme_symbols)) "Light")
	(every (lambda ((name symbols)) (pii-fstat symbols)) +theme_symbols)))
(assert-list-eq "the font of one, and of one that is not, the first's" '("fonts/Symbols-Light.ctf" "fonts/Symbols-Light.ctf") (map (const theme-file) '("Light" "Nope")))
(assert-list-eq "the themes are the files there are of them, in order" '("Classic" "Slate") (theme-looks))
(defun th-keys (look) (sort (map (# (str (first %0))) (theme-props look (theme-file "Light")))))
(assert-list-eq "every theme has the names the first has, one with less would be left with some of the last" '()
	(filter (# (nql (str (th-keys %0)) (str (th-keys +theme_look)))) (theme-looks)))
(assert-list-eq "a choice is two in one, and what there is none of is who has not chosen's" '(("Classic" "Bold") ("Slate" "Bold") ("Classic" "Light") ("Slate" "Light"))
	(map (const theme-parts) (list (theme-named "Classic" "Bold") "Nope,Bold" "Classic,Nope" "")))
(defq th_home "tests/scratch/theme/")
(if (pii-fstat (cat th_home "theme.tre")) (pii-remove (cat th_home "theme.tre")))
(defq th_named (list (theme-current th_home)))
(theme-save th_home "Classic,Sharp")
(push th_named (theme-current th_home))
(save "Nonsense" (cat th_home "theme.tre"))
(assert-list-eq "a user who never chose has the first, what is chosen is kept, and a file that does not read is one never written" '("Slate,Light" "Classic,Sharp" "Slate,Light")
	(push th_named (theme-current th_home)))
(pii-remove (cat th_home "theme.tre"))

;a window, with a bar of symbols, a label in a font of its own, and one in
;the font of text. It is not on a screen, a swap is of what it holds
(defq th_own (create-font "fonts/Symbols.ctf" 30))
(ui-window th_window ()
	(ui-title-bar th_title "Theme" (+sym_close) 0)
	(ui-tool-bar th_bar ()
		(ui-buttons (+sym_undo +sym_redo) 1))
	(ui-label th_mine (:text "x" :font th_own))
	(ui-label th_text (:text "words" :font :font_body)))
(defq th_regular (theme-file "Regular") th_bold (theme-file "Bold")
	th_body (get :font_body *env*) th_own_look (get :look_own *env*) th_before (theme-current (get :home *env*)))
;the test has the theme of whoever runs it, start from one that is known, and
;with nothing of their own of it
(def *env* :look_own '())
(. th_window :theme "Classic,Regular")
(assert-true "the bar has the symbol font of the theme"
	(eql (get :font th_bar) (create-font th_regular 28)))
(. th_window :theme "Classic,Bold")
(assert-list-eq "the theme is changed, the bar has the new one's, the same size, the buttons of the title a size of their own, and the task's own name for the font is the new one"
	(map (# (create-font th_bold %0)) '(28 22 28)) (list (get :font th_bar) (get :font (penv th_title)) (get :font_symbol *env*)))
(assert-list-eq "a font the app made for itself is left, and the font of text is" (list th_own th_body) (list (get :font th_mine) (get :font th_text)))
;as an event, as the GUI sends it to a window
(. th_window :event (cat (setf-> (str-alloc +ev_msg_theme_size)
			(+ev_msg_type +ev_type_action) (+ev_msg_target_id +event_theme)
			(+ev_msg_action_source_id (. th_window :get_id))) "Classic,Light"))
(assert-true "the event does it" (eql (get :font th_bar) (create-font "fonts/Symbols-Light.ctf" 28)))
;all of the look goes with it, and what is in the window stays where it is on
;the screen though its edge is another width
(defun th-look ()
	; (th-look) -> (paper ink radius where)
	(bind '(x y) (. th_window :get_pos))
	(defq edge (+ (abs (get :border th_window)) (get :shadow th_window)))
	(list (get :paper th_window) (get :ink th_window) (get :border_radius th_bar) (list (+ x edge) (+ y edge))))
(defun th-said (look at)
	; (th-said look at) -> (paper ink radius where)
	;the same of the theme's own file
	(defq props (scatter (Fmap)) held (each (lambda ((key val)) (. props :insert key val)) (theme-props look th_bold)))
	(push (gather props :paper_window :ink_window :border_radius) at))
(bind '(th_pw th_ph) (. th_window :pref_size))
(. th_window :change 40 30 th_pw th_ph)
(defq th_at (last (th-look)))
(assert-list-eq "a theme changes its papers, its inks and its corners, and back, with what is in the window where it was" (map (# (th-said %0 th_at)) '("Slate" "Classic"))
	(map (# (. th_window :theme (theme-named %0 "Light")) (th-look)) '("Slate" "Classic")))
(def *env* :look_own '(:paper_window) :paper_window 0xff123456)
(. th_window :theme "Slate,Light")
(assert-list-eq "but for what the user has of their own" (list 0xff123456 (second (th-said "Slate" th_at))) (slice (th-look) 0 2))
(def *env* :look_own '())
(assert-true "the smallest symbols are the bold font, whatever the theme"
	(eql (get :font_tiny_symbol *env*) (create-font "fonts/Symbols-Bold.ctf" 10)))

;a new theme tells the app, as a window sized by hand does: what is in the window
;may have a new size, and a vdu has to count its columns and rows again
(defq th_told 0)
(defclass Th-window () (Window)
	(defmethod :emit ()
		(setq th_told (inc th_told))
		this))
(ui-root th_tw (Th-window) (:font :font_window :ink :ink_window :paper :paper_window
		:border :border_window :shadow :shadow_window)
	(ui-flow _ (:flow_flags +flow_down_fill)))
(window-attach th_tw)
(. th_tw :theme "Classic,Light")
(assert-eq "a new theme tells the app" 1 th_told)

;a composite says what a role is for those in it. A button names :border_button,
;its title bar says that is :border_title_buttons, and a button of a bar finds
;that from where it is, one beside it what the user has. A value no other has, so
;it is seen where it went, and as a new one is had when it is found again
(defq th_b_was (get :border_button *env*) th_t_was (get :border_title_buttons *env*))
(defun th-borders (button title)
	;the user's, in *env* for what is made, on the root for what finds it
	(def *env* :border_button button :border_title_buttons title)
	(def (env-root) :border_button button :border_title_buttons title))
(th-borders 2 7)
(ui-window th_w ()
	(ui-title-bar th_tb "x" (+sym_close) +event_close)
	(ui-button th_plain (:text "y")))
(defq th_in_bar (ui-find th_w :type "Button"))
(assert-list-eq "a button of a title bar has what the bar says it is, one beside it what the user has, and the bar has no border of its own to hand down" '(7 2 :nil)
	(list (get :border th_in_bar) (get :border th_plain) (def? :border (penv th_in_bar))))
(th-borders 3 5)
(view-resolve th_w)
(assert-list-eq "changed, it is found again from where it is, the bar first, and the one beside it" '(5 3) (list (get :border th_in_bar) (get :border th_plain)))
;a value given by hand is the view's own, a new theme or user leaves it,
;and given its variant again it finds it again
(def th_plain :border 9)
(th-borders 4 6)
(view-resolve th_w)
(assert-list-eq "a value given by hand stays, one beside it not given one finds it again" '(9 6) (list (get :border th_plain) (get :border th_in_bar)))
(view-variant th_plain :border :border_button)
(th-borders 1 6)
(view-resolve th_w)
(assert-eq "given its variant again, it is the user's" 1 (get :border th_plain))
;the forms: each says what it is, a bar one of them or each on or off, a
;sheet as a scroll is, and a view given nothing, or a default erased, has no more
(ui-window th_f_w ()
	(ui-radio-bar th_radio ("a" "b"))
	(ui-toggle-bar th_toggle ("a" "b"))
	(ui-sheet th_sheet (:min_width 10)
		(ui-flow th_in_sheet ()))
	(ui-flow th_bare ()))
(assert-list-eq "a radio bar is one of them, a toggle bar is each on or off, and the two have the one look" (list :nil :t (get :paper th_toggle))
	(list (get :mode th_radio) (get :mode th_toggle) (get :paper th_radio)))
(assert-list-eq "a sheet is a Sheet, with a scroll's paper, what it was given, and what is in it" (list (get :paper_slider *env*) 10 :t :t)
	(list (def? :paper th_sheet) (def? :min_width th_sheet) (if (Sheet? th_sheet) :t) (if (find th_in_sheet (. th_sheet :children)) :t)))
(assert-eq "a form given nothing sets nothing" :nil (def? :flow_flags th_bare))
;a look a widget needs is the user's or a form's, it has no default of its own.
;With nothing above it to find one, a Text says so, it does not take up no room
(defq th_alone (Text))
(def th_alone :text "words")
(assert-error "a Text with no font and nothing above it is a fault" (. th_alone :pref_size) {(font-glyph-bounds font str) wrong_types})
(defq th_quiet (Text))
(assert-list-eq "and one with no text has nothing to measure" '(0 0) (. th_quiet :pref_size))
;a default erased, it finds what is above it
(ui-window th_x ()
	(ui-flow th_f (:border 4)
		(ui-button th_e (:text "z" :border :erase))))
(assert-eq "a default erased, it finds what is above it" 4 (get :border th_e))
(th-borders th_b_was th_t_was)

;a font an app makes for itself, by its zoom, is the app's. A new theme leaves it
(bind '(th_ef th_es) (font-info (get :font_editor *env*)))
(ui-root th_zw (Window) (:font :font_window :ink :ink_window :paper :paper_window
		:border :border_window :shadow :shadow_window)
	(ui-flow _ (:flow_flags +flow_down_fill)
		(ui-element th_zv (Vdu) (:vdu_width 8 :vdu_height 2 :ink +argb_white
				:font (get :font_editor *env*)))))
(window-attach th_zw)
(def th_zv :font (defq th_zf (create-font th_ef (+ th_es 4))))
(. th_zw :theme "Slate,Bold")
(assert-eq "a new theme leaves an app's own font" th_zf (get :font th_zv))
;what the user had is put back for the modules after this one
(def *env* :look_own th_own_look)
(env-theme th_before)
