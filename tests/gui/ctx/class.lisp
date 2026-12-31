(report-header "Drawing: the list of draws a view keeps, however long, and what it holds on to")
;nothing before it, so what it needs and does not import is an error here
(import "./draws.inc")
(import "gui/lisp.inc")

(defq cl_view (View))
(.-> cl_view (:ctx_set_color 0xffffffff) (:ctx_box -1 -2 0 0) (:ctx_filled_box +max_int +min_int +max_int 1))
(assert-list-eq "what is off a side, or as far as there is, is as it was given"
	(list '(:color 0xffffffff) '(:box -1 -2 0 0) (list :filled +max_int +min_int +max_int 1)) (draws-ops cl_view))

;it grows as it is drawn in, and what is in it does not change
(defq cl_long (View) cl_num 500)
(times cl_num (.-> cl_long (:ctx_set_color (!)) (:ctx_filled_box (!) (neg (!)) 3 (inc (!)))))
(assert-true "five hundred boxes, each of its own color, in order, and all of them"
	(and (= cl_num (length (defq cl_boxes (draws-filled (draws-ops cl_long)))))
		(every (lambda ((argb x y w h)) (and (= argb x (!) (neg y) (dec h)) (= w 3))) cl_boxes)))

;a list keeps the texture it draws, and lets go of it with the view
(defq cl_texture (font-sym-texture (create-font "fonts/OpenSans-Regular.ctf" 11) 'held)
	cl_was (getf cl_texture +obj_count 0) cl_holder (View))
(. cl_holder :ctx_blit cl_texture +argb_white 0 0 4 4)
(. cl_holder :ctx_blit cl_texture +argb_white 4 4 4 4)
(defq cl_twice (getf cl_texture +obj_count 0))
(setq cl_holder :nil)
(assert-list-eq "a texture drawn twice is held by the list for each, and let go of with the view" (list (+ cl_was 2) cl_was) (list cl_twice (getf cl_texture +obj_count 0)))
