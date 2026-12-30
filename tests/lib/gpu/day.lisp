(report-header "GPU: a day that goes round, lib/gpu/day.inc")

(import "lib/consts/numbers.inc")
(import "lib/gpu/day.inc")

;the day, dusk, night and dawn, and that it goes round
(defun dy-state (at) (day-state (n2d at)))
(assert-true "by day the light is the sun's and it is not night"
	(and (= (elem-get (dy-state 150) 7) +double_0) (> (second (first (dy-state 150))) +double_1/4)))
(assert-true "by night it is the moon's, the sun down"
	(and (= (elem-get (dy-state 480) 7) +double_1) (< (second (first (dy-state 480))) +double_0)
		(> (second (second (dy-state 480))) +double_0)))
(defq dy_ways (map (lambda (_) (third (dy-state (!)))) (str-alloc 661)) dy_most +double_0 dy_low +double_1)
(reduce (lambda (was way)
	(setq dy_most (max dy_most (vec-length (nums-sub way was))) dy_low (min dy_low (second way))) way) dy_ways (first dy_ways))
(assert-true "the light never races over the sky, from the sun to the moon it is out first" (< dy_most +double_1/10))
(assert-true "it never comes from under the land" (> dy_low (const (n2d -0.01))))
(assert-true "it is all there by day and by night, and all but gone as the sun is down"
	(and (every (# (< (abs (- (vec-length (third (dy-state %0))) +double_1)) (const (n2d 0.01)))) '(150 480)) (< (reduce (# (min %0 (vec-length %1))) dy_ways +double_1) +double_1/10)))
(assert-eq "a day on is the same" (str (dy-state 100)) (str (dy-state 760)))
(assert-eq "and a day before" (str (dy-state 100)) (str (dy-state -560)))
(assert-list-eq "the clock's time: 07:00, 13:00, 19:00, 21:00, 05:00, round again" '(420 780 1140 1260 300 420)
	(map (# (day-clock (n2d %0))) '(0 150 300 360 600 660)))

;where a day is as an app goes on, and its slider: where it starts, and
;the app's seconds once round and 60 more
(defq +dy_start (n2d 60) +dy_round (n2d 6060))
(defclass Dy-slider () :nil
	(def this :value 0 :drawn 0)
	(defmethod :dirty () (def this :drawn (inc (get :drawn this))) this))
(defq dy_slider (Dy-slider) dy_day (Day dy_slider +dy_start +double_10))
(assert-eq "it starts where it is told" +dy_start (. dy_day :at))
(assert-eq "ten times slower, 60 s on is 6 s" (const (n2d 66)) (. dy_day :tick +dy_start))
(assert-eq "the slider is put there, 100 of 1000" 100 (get :value dy_slider))
(. dy_day :tick +dy_start)
(assert-eq "and drawn only as it moves" 1 (get :drawn dy_slider))
(assert-eq "it goes round" +double_6 (. dy_day :tick +dy_round))
;a hand
(def dy_slider :value 500)
(. dy_day :drag)
(assert-eq "it goes on from where a hand puts it" (const (n2d 330)) (. dy_day :tick +dy_round))
(assert-eq "on, and round" +double_0 (. dy_day :tick (const (n2d 9360))))
(assert-eq "the slider left to the hand for a second" 500 (get :value dy_slider))
(def dy_day :dragged 0)
(. dy_day :tick +dy_round)
(. dy_day :tick (const (n2d 6126)))
(assert-eq "then with the day again" 510 (get :value dy_slider))
;a day of an app's own
(assert-eq "a day of its own, 1 all of it" +double_1/4 (. (Day (Dy-slider) +double_0 (const (n2d 1800)) +double_1) :tick (const (n2d 2250))))
;the day put in an app's own vars
(defq dy_seconds (const (n2d 4321)) day dy_day sun_at :nil moon_way :nil sun :nil haze :nil above :nil daylight :nil shine :nil night :nil)
(day-on dy_seconds)
(assert-eq "an app's vars are the day's" (str (day-state (. day :at))) (str (list sun_at moon_way sun haze above daylight shine night)))
