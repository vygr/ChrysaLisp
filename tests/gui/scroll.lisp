(report-header "Scroll: its sliders have the room they ask for")

(import "usr/env.inc")
(import "gui/lisp.inc")

;a slider wider than it is high, and one higher than it is wide, so that the
;width of one is not taken for the height of it
(defq gs_scroll (Scroll +scroll_flag_both))
(def (get :vslider gs_scroll) :min_width 14 :min_height 30)
(def (get :hslider gs_scroll) :min_width 40 :min_height 12)
(def gs_scroll :min_width 100 :min_height 80 :paper +argb_white :ink +argb_black)
(. gs_scroll :constrain :t)
(assert-list-eq "it is as wide as what it shows and the upright slider, as high as that and the other"
	'(114 92) (. gs_scroll :constraint))
(. gs_scroll :set_bounds 0 0 214 192)
(. gs_scroll :layout)
(assert-list-eq "the slider along the bottom is as high as it asks" '(200 12) (. (get :hslider gs_scroll) :get_size))
(assert-eq "and the upright one as wide" 14 (first (. (get :vslider gs_scroll) :get_size)))
