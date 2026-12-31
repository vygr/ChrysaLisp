(report-header "Label: its text and what is put in it within its border, and its panel")
;nothing before it, so what it needs and does not import is an error here
(import "gui/label/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "././ctx/draws.inc")

;square, whatever theme it is run in
(ui-window lb_window (:border_radius 0 :border_gap 0 :border_pad 0)
	(ui-label lb_label (:text "words" :border 3 :min_width 100 :min_height 40)
		(ui-view lb_in (:min_width 11 :min_height 60))))
(bind '(lb_tw lb_th) (font-glyph-bounds (get :font lb_label) "words"))

;what is given it goes in the flow of its text, after the text
(assert-list-eq "in it are its text and what it was given, and the label has only the flow of them" (list (list (get :label_text lb_label) lb_in) (list (get :label_flow lb_label)))
	(list (. (get :label_flow lb_label) :children) (. lb_label :children)))
(assert-list-eq "the least it may be, or what is in it if that is more, and the border each side"
	(list (+ 6 (max 100 (+ lb_tw 11))) (+ 6 (max 40 lb_th 60))) (. lb_label :pref_size))
(def lb_label :border -3 :min_width 0 :min_height 0)
(assert-list-eq "a border sunk takes as much room, with no least" (list (+ 6 lb_tw 11) (+ 6 (max lb_th 60))) (. lb_label :pref_size))

(. lb_label :change 0 0 90 72)
(assert-list-eq "laid out, what is in it is within the border, its text first, in the middle of the height, then what it was given"
	(list '(3 3 84 66) (list 0 (/ (- 66 lb_th) 2) lb_tw lb_th) (list lb_tw 3 11 60))
	(map (# (. %0 :get_bounds)) (list (get :label_flow lb_label) (get :label_text lb_label) lb_in)))

;its panel: each pixel once, all of its own paper but the edges, two of
;them darker and two brighter, those at the top and left the bright ones
;when it stands up and the dark when it is sunk
(def lb_label :paper 0xff808080)
(defq lb_bright 0xff9f9f9f lb_dark 0xff606060)
(each (lambda ((border top bottom))
		(def lb_label :border border)
		(defq filled (draws-filled (draws-of lb_label)))
		(defun lb-of (argb) (map (const rest) (filter (# (= (first %0) argb)) filled)))
		(assert-list-eq (cat "border " (str border) ", each pixel of it is drawn once, two edges of the one shade above and to the left, two of the other to the far corner") '(:t (0 0) :t)
			(list (every (# (= %0 1)) (draws-counts (map (const rest) filled) 90 72)) (slice (first (lb-of top)) 0 2)
				(some (lambda ((x y w h)) (and (= (+ x w) 90) (= (+ y h) 72))) (lb-of bottom))))
		(undef (env) 'lb-of))
	(list (list 2 lb_bright lb_dark) (list -2 lb_dark lb_bright)))
(def lb_label :border 0)
(assert-list-eq "with no border it is all paper" (list (list 0xff808080 0 0 90 72)) (draws-filled (draws-of lb_label)))
