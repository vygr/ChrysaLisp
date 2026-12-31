(report-header "Solid: what of a widget hides what is under it, in each theme, no more than it draws and no less than is so")

(import "usr/env.inc")
(import "gui/lisp.inc")
(import "./ctx/draws.inc")

;What is under a solid part is not drawn. Too much of it said leaves what was
;there before on the screen, too little has it drawn twice.
(ui-window so_window ()
	(ui-title-bar so_title "Solid" (+sym_close) 0)
	(ui-tool-bar so_bar () (ui-buttons ("a" "b" "c") 1))
	(ui-button so_alone (:text "alone"))
	(ui-textfield so_field (:clear_text "words"))
	(ui-label so_label (:text "on the window"))
	(ui-label so_paper (:text "on its own" :paper 0xff102030))
	(ui-slider so_slider (:min_width 100 :min_height 10))
	(ui-flow so_flow () (ui-label _ (:text "x")))
	(ui-flow so_filled (:filled :paper_page) (ui-label _ (:text "x")))
	(ui-grid so_grid (:filled 0x80102030 :grid_width 1) (ui-label _ (:text "x"))))

(defun so-dress (look)
	; (so-dress look)
	;the window has that theme, whoever runs this, and is laid out
	(each (lambda ((key val)) (def so_window key val)) (theme-props look (theme-file "Light")))
	(view-resolve so_window)
	(bind '(w h) (. so_window :pref_size))
	(. so_window :change 0 0 (+ w 20) h :t))

(defun so-boxes (view)
	; (so-boxes view) -> ((x y w h) ...)
	;what of it is solid
	(bind '(w h) (. view :get_size))
	(if (bits? (. view :get_flags) +view_flag_opaque) `((0 0 ,w ,h)) (draws-region view +view_opaque_region)))

(defun so-area (view)
	; (so-area view) -> num
	;how many pixels of it are not solid
	(bind '(w h) (. view :get_size))
	(reduce (# (if (= %1 0) (inc %0) %0)) (draws-counts (so-boxes view) w h) 0))

(defun so-drawn? (view)
	; (so-drawn? view) -> :t | :nil
	;is each pixel that is solid one it draws
	(bind '(w h) (. view :get_size))
	(defq drawn (draws-counts (reduce (lambda (out (op &rest args))
				(bind '(x y w h) (if (eql op :color) '(0 0 0 0) (slice args 0 4)))
				(case op
					((:filled :blit) (push out (list x y w h)))
					;the outline of it alone
					(:box (push out (list x y w 1) (list x (+ y h -1) w 1) (list x y 1 h) (list (+ x w -1) y 1 h))))
				out) (draws-of view) (list)) w h))
	(every (# (or (= %0 0) (/= %1 0))) (draws-counts (so-boxes view) w h) drawn))

(defq so_buttons (. so_bar :children) so_drop (ui-find so_window :type "Button")
	so_all (cat (list so_title so_drop so_alone so_field so_label so_paper so_slider so_filled) so_buttons))
(each (lambda (look)
		(so-dress look)
		(assert-list-eq (cat look ", nothing is called solid that is not drawn") '() (map (# (last (. %0 :type_of))) (filter (# (not (so-drawn? %0))) so_all)))
		(assert-list-eq (cat look ", what draws nothing, or a colour seen through, hides nothing") '(() ())
			(list (so-boxes so_flow) (so-boxes so_grid)))
		(assert-eq (cat look ", what fills all of itself hides all under it") 0 (so-area so_filled)))
	(theme-looks))

;the round one. A window is solid but for its shadow and four corners, and what is
;small and round in it is seen through
(so-dress "Slate")
(defun so-window (paper)
	; (so-window paper) -> (seen_through wanted)
	;the pixels of the window that are not said to be solid, and those of its shadow and corners
	(def so_window :paper paper)
	(. so_window :mark_solid)
	(bind '(w h) (. so_window :get_size))
	(defq shadow (get :shadow so_window) r (get :border_radius_window so_window))
	(list (so-area so_window) (- (* w h) (- (* (- w shadow shadow) (- h shadow shadow)) (* 4 r r)))))
(bind '(so_seen so_edges) (so-window (get :paper_window so_window)))
(assert-eq "a window is solid but for its shadow and its four corners" so_edges so_seen)
(assert-list-eq "one with a paper that is seen through is not solid at all" '()
	(progn (so-window 0x80ffffff) (so-boxes so_window)))
(so-window (get :paper_window so_window))
(assert-list-eq "a button alone or in a group, and a field, have round corners and hide nothing" '(() () () () ())
	(map (const so-boxes) (cat (list so_alone so_field) so_buttons)))
(assert-list-eq "words on the window's own paper have none of their own, on another they have all of it" '(() 0)
	(list (so-boxes so_label) (so-area so_paper)))
(assert-eq "a slider hides all under it, what is scrolled is not seen in its corners" 0 (so-area so_slider))

;the square one, and back: a view that was solid is not left so
(defq so_round (map (const so-area) so_all))
(so-dress "Classic")
(assert-list-eq "with square corners, each is all solid" (map (lambda (&ignore) 0) so_all) (map (const so-area) so_all))
(so-dress "Slate")
(assert-list-eq "and round again, each is as it was" so_round (map (const so-area) so_all))
