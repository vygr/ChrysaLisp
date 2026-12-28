(report-header "Horizontal chart: its bars, the most any has been, and its scale")
;nothing before it, so what it needs and does not import is an error here
(import "gui/hchart/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

(ui-window hc_window ()
	(ui-hchart hc_chart "Memory" 4 (:units 1024)))
(defq hc_one (. hc_chart :add_bar) hc_two (. hc_chart :add_bar))
(assert-list-eq "a bar asked for is one of its bars, in order" (list hc_one hc_two)
	(. (. hc_chart :get_bar_grid) :children))
(assert-true "each a progress bar" (every (const Progress?) (list hc_one hc_two)))

(defun hc-show (bar val)
	; (hc-show bar val) -> (value maximum other)
	;the bar at val, and what each bar is then out of
	(. hc_chart :show_bar bar val 1024)
	(list (get :value bar) (get :maximum hc_one) (get :maximum hc_two)))
(assert-list-eq "a value, out of the next whole unit, all bars the same" '(700 1024 1024) (hc-show hc_one 700))
(assert-list-eq "a whole unit is out of itself" '(2048 2048 2048) (hc-show hc_two 2048))
(assert-list-eq "one more is out of the next" '(2049 3072 3072) (hc-show hc_two 2049))
(assert-list-eq "and a smaller one is still out of the most there has been" '(10 3072 3072) (hc-show hc_two 10))
(assert-eq "the other as it was" 700 (get :value hc_one))

(defun hc-marks ()
	(. hc_chart :update_scale)
	(map (# (get :text %0)) (. (get :scale_grid hc_chart) :children)))
(hc-show hc_one 8192)
(assert-list-eq "a mark for each quarter of it, in its units" '("2|" "4|" "6|" "8|") (hc-marks))
(def hc_chart :maximum 4000 :units 1)
(assert-list-eq "or in ones" '("1000|" "2000|" "3000|" "4000|") (hc-marks))

;one under another, its bars what is left
(bind '(hc_w hc_h) (. hc_chart :pref_size))
(. hc_chart :change 0 0 hc_w (+ hc_h 40))
(bind '(hc_title hc_scale hc_bars) (map (# (. %0 :get_bounds)) (. hc_chart :children)))
(assert-list-eq "its title, its scale, then its bars to the bottom" (list 0 (last hc_title) (+ hc_h 40))
	(list (second hc_title) (second hc_scale) (+ (second hc_bars) (last hc_bars))))
