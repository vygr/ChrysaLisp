(report-header "Edit: its sliders, sizes, mouse and files, with no window opened")
(import "./edit_kit.inc")
(import "apps/tools/edit/app_impl.lisp")
(ek-start (Editor-edit))

(defun eu-does (event) ((. *event_map* :find event)))
(defun eu-shown () (list (get :vdu_width *edit*) (get :vdu_height *edit*)))

;as wide and high as it can be, and as little
(eu-does +event_max)
(assert-list-eq "the most" (list +vdu_max_width +vdu_max_height) (eu-shown))
(assert-eq "a line number to each line" +vdu_max_height (get :vdu_height *vdu_lines*))
(eu-does +event_min)
(assert-list-eq "the least" (list +vdu_min_width +vdu_min_height) (eu-shown))

;a text of 100 lines, wider than is shown
(ek-text (join (map! (# (cat (str (!)) (pad "" 98 "x"))) '() 0 100) "\n") 0 0)
(assert-list-eq "the sliders are of what is shown" (list +vdu_min_width +vdu_min_height)
	(list (get :portion *xslider*) (get :portion *yslider*)))
(def *yslider* :value 30)
(eu-does +event_yscroll)
(def *xslider* :value 12)
(eu-does +event_xscroll)
(assert-list-eq "each slider its own way, the other left" '(12 30) (. *edit* :get_scroll))
(assert-list-eq "and the cursor is where it was" '(0 0) (slice (. *edit* :get_cursor) 0 2))

;bigger and smaller, to a most and a least
(def *window* :zoom 1.0)
(defun eu-zooms (key n)
	; (eu-zooms key n) -> zoom
	(times n (ek-key key))
	(get :zoom *window*))
(assert-list-eq "an eighth at a time, up and down" '(1.125 1.0) (list (eu-zooms "}" 1) (eu-zooms "{" 1)))
(assert-list-eq "half as big again at the most, three quarters at the least" '(1.5 0.75) (list (eu-zooms "}" 9) (eu-zooms "{" 9)))
(assert-true "the line numbers are of the font of the text" (eql (get :font *edit*) (get :font *vdu_lines*)))
(eu-zooms "}" 2)

;the mouse: a click for the cursor, two for the word, three the line, four
;the paragraph
(ek-text "alpha beta\ngamma delta\n\nlast" 0 0)
(bind '(eu_cw eu_ch) (. (. *edit* :get_vdu_text) :char_size))
(defun eu-click (count x y)
	; (eu-click count x y) -> text
	;a mouse button down and up, the count of them, in the middle of a char
	(defq event (setf-> (pad "" +ev_msg_mouse_size "\x00") (+ev_msg_type +ev_type_mouse) (+ev_msg_mouse_count count) (+ev_msg_mouse_buttons +button_left)
			(+ev_msg_mouse_rx (+ (* x eu_cw) (/ eu_cw 4))) (+ev_msg_mouse_ry (+ (* y eu_ch) (/ eu_ch 2)))))
	(.-> *edit* (:mouse_down event) (:mouse_up event))
	(ek-picked))
(assert-eq "one is no selection" "" (eu-click 1 7 1))
(assert-list-eq "but where the cursor is" '(7 1) (slice (. *edit* :get_cursor) 0 2))
(assert-list-eq "two, three and four" '("delta" "gamma delta\n" "alpha beta\ngamma delta\n")
	(map (# (eu-click %0 7 1)) '(2 3 4)))

(eu-does +event_close)
(assert-eq "closed, it runs no more" :nil *running*)
