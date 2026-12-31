(report-header "Horizontal chart: its bars, its maximum, and its scale")
;nothing before it, so what it needs and does not import is an error here
(import "gui/hchart/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

(ui-window hc_window ()
	(ui-hchart hc_chart "Memory" 4 (:units 1024)))
(defq hc_one (. hc_chart :add_bar) hc_two (. hc_chart :add_bar))
(assert-list-eq "a bar asked for is one of its bars, in order" (list hc_one hc_two)
	(. (. hc_chart :get_bar_grid) :children))

(assert-list-eq "a bar alone has round ends, those of a chart are one trough, round where it is outside"
	(list :nil (+ +flag_location_left +flag_location_right +flag_location_top) (+ +flag_location_left +flag_location_right +flag_location_bottom))
	(progn (. hc_chart :layout_bars) (cat (list (. (Progress) :groups)) (map (# (def? :location %0)) (list hc_one hc_two)))))

(defun hc-show (bar val)
	; (hc-show bar val) -> (value maximum other)
	;the bar at val, and what each bar is then out of
	(. hc_chart :show_bar bar val 1024)
	(list (get :value bar) (get :maximum hc_one) (get :maximum hc_two)))
(assert-list-eq "a value, out of the next whole unit, all bars the same, a whole unit out of itself, one more of the next, and a smaller one still of that"
	'((700 1024 1024) (2048 2048 2048) (2049 3072 3072) (10 3072 3072))
	(map (const hc-show) (list hc_one hc_two hc_two hc_two) '(700 2048 2049 10)))

(defun hc-marks ()
	(. hc_chart :update_scale)
	(map (# (get :text %0)) (. (get :scale_grid hc_chart) :children)))
(hc-show hc_one 8192)
(assert-list-eq "a mark for each quarter of it, in its units" '("2|" "4|" "6|" "8|") (hc-marks))

(defun hc-fall (val)
	; (hc-fall val) -> (first falling steps last)
	;the one bar at val, the other at 10: its maximum after a tick, if each
	;after was less till it stayed, if that took many, and where it stayed
	(hc-show hc_one val)
	(defq tops (list (get :maximum hc_chart)))
	(until (progn (. hc_chart :update_scale) (= (last tops) (get :maximum hc_chart))) (push tops (get :maximum hc_chart)))
	(list (second tops) (every (const >) (most tops) (rest tops)) (> (length tops) 16) (last tops)))
(assert-list-eq "a peak gone, its maximum comes down a little at a time, to a whole unit over the most any bar is"
	'(7808 :t :t 2048) (hc-fall 1500))
(assert-list-eq "and is up at once" '(9000 9216 9216) (hc-show hc_one 9000))

(def hc_chart :maximum 4000 :units 1)
(assert-list-eq "or in ones" '("1000|" "2000|" "3000|" "4000|") (hc-marks))

;one under another, its bars what is left
(bind '(hc_w hc_h) (. hc_chart :pref_size))
(. hc_chart :change 0 0 hc_w (+ hc_h 40))
(bind '(hc_title hc_scale hc_bars) (map (# (. %0 :get_bounds)) (. hc_chart :children)))
(assert-list-eq "its title, its scale, then its bars to the bottom" (list 0 (last hc_title) (+ hc_h 40))
	(list (second hc_title) (second hc_scale) (+ (second hc_bars) (last hc_bars))))
