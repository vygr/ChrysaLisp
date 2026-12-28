(report-header "Motion components: colours, waits, a line's points, jolts and what is made, each by its own turns")

(import "lib/motion/comps.inc")

(defun mc-near (a b) (< (abs (- a b)) 0.01))
(defun mc-turn (comp figure dt)
	; (mc-turn comp figure dt) -> :t | :nil
	;a turn of a component by itself, and what it does when it is over
	(defq going (comp-turn comp figure dt))
	(unless going (comp-over comp figure))
	going)

;a colour part of the way, alpha a channel as the others are
(assert-eq "none of the way" 0x12345678 (motion-mix 0x12345678 0xffabcdef 0.0))
(assert-eq "all of it" 0xffabcdef (motion-mix 0x12345678 0xffabcdef 1.0))
(assert-eq "each channel by itself, up and down" 0x40c02060 (motion-mix 0x00ff0040 0x80814080 0.5))
(assert-eq "red to none is red seen through" 0x40ff0000 (motion-mix 0xffff0000 0 0.75))
(assert-eq "none to none" 0 (motion-mix 0 0 0.5))
(assert-eq "past the end each stays a channel" 0xff00ff00 (motion-mix 0xff800000 0xff00ff00 2.0))

;what a new value lets go of
(defun mc-kept (key val)
	; (mc-kept key val) -> (local flat), as they are after key is set
	(defq fig (Figure))
	(def fig :fig_local :here :fig_flat :here :fig_fill 0xff000000)
	(motion-set fig key val)
	(assert-eq (cat (str key) " is set") val (get key fig))
	(list (get :fig_local fig) (get :fig_flat fig)))
(assert-list-eq "a place, its matrix" '(:nil :here) (mc-kept :fig_ry 1.0))
(assert-list-eq "a width, its flattening" '(:here :nil) (mc-kept :fig_width 2.0))
(assert-list-eq "an alpha, neither" '(:here :here) (mc-kept :fig_alpha 0.5))
(assert-list-eq "a fill to none, the flattening" '(:here :nil) (mc-kept :fig_fill 0))

;a tween that waits, and one of no time. It starts from what there is then
(defq mc_f (Figure) mc_t (Tween :fig_x 10.0 1.0 (const ease-linear) :nil 1.0))
(assert-eq "it waits" :t (mc-turn mc_t mc_f 0.5))
(def mc_f :fig_x 6.0)
(assert-list-eq "and half its time after that" '(:t 8.0) (list (mc-turn mc_t mc_f 1.0) (get :fig_x mc_f)))
(assert-list-eq "over" '(:nil 10.0) (list (mc-turn mc_t mc_f 1.0) (get :fig_x mc_f)))
(assert-list-eq "in no time it is there at once" '(:nil 3.0) (list (mc-turn (Tween :fig_y 3.0 0.0) mc_f 0.0) (get :fig_y mc_f)))
(def mc_f :fig_fill 0xff000000)
(mc-turn (Tween :fig_fill 0xffffffff 2.0 (const ease-linear)) mc_f 1.0)
(assert-eq "a colour goes by its channels" 0xff808080 (get :fig_fill mc_f))

;a rate that grows, for a time
(defq mc_f (Figure) mc_over 0 mc_r (Rate :fig_x 0.0 2.0 1.0 (lambda (f c) (setq mc_over (inc mc_over)))))
(assert-list-eq "a second at the rate it is after its half second" '(:t 0.5) (list (mc-turn mc_r mc_f 0.5) (get :fig_x mc_f)))
(assert-list-eq "over when its time is" '(:nil 1.5 1) (list (mc-turn mc_r mc_f 0.5) (get :fig_x mc_f) mc_over))

;a wave for a time goes back where it was
(defq mc_f (Figure) mc_w (Wave :fig_x 4.0 1.0 0.0 1.0))
(def mc_f :fig_x 7.0)
(mc-turn mc_w mc_f 0.75)
(assert-true "three quarters round it is at the bottom" (mc-near (get :fig_x mc_f) 3.0))
(assert-list-eq "and then where it was" '(:nil 7.0) (list (mc-turn mc_w mc_f 0.25) (get :fig_x mc_f)))

;a jolt dies away
(defq mc_f (Figure) mc_s (Shake :fig_y 8.0 1.0) mc_far 0)
(def mc_f :fig_y 100.0)
(defq mc_ats (map! (lambda () (mc-turn mc_s mc_f 0.1) (- (get :fig_y mc_f) 100.0)) '() 0 10))
(assert-true "never further than what is left of its size" (notany (# (> (abs %0) (* 8.0 (- 1.01 (/ (n2q (inc (!))) 10.0))))) mc_ats))
(assert-true "it does move" (some (# (> (abs %0) 0.5)) mc_ats))
(assert-eq "and is back where it was" 100.0 (get :fig_y mc_f))

;so many a second at any frame rate
(defun mc-made (dt turns)
	(defq made 0 comp (Emit 8.0 (lambda (f) (setq made (inc made)))))
	(times turns (mc-turn comp :nil dt))
	made)
(assert-list-eq "8 a second for 2, by long turns and short" '(16 16 16) (list (mc-made 2.0 1) (mc-made 0.5 4) (mc-made 0.0625 32)))
(assert-eq "none due yet" 0 (mc-made 0.0625 1))

;tied to another, scaled, until it goes
(defq mc_a (Figure) mc_b (Figure) mc_t (Tie mc_a '(:fig_x :fig_y) 1.0 -2.0))
(def mc_a :fig_x 5.0 :fig_y 0.0)
(assert-list-eq "each attribute, scaled then offset" '(:t -9.0 1.0) (list (mc-turn mc_t mc_b 0.1) (get :fig_x mc_b) (get :fig_y mc_b)))
(def mc_a :fig_dead :t)
(assert-eq "it is dead and this is over" :nil (mc-turn mc_t mc_b 0.1))

(assert-eq "no cues are over at once" :nil (mc-turn (Cues) mc_a 0.1))

;a line's points, to be as many as another's
(defq mc_to (path 0.0 0.0 1.0 1.0 2.0 2.0))
(assert-list-eq "fewer grow from its last" (path 5.0 6.0 7.0 8.0 7.0 8.0) (points-line (path 5.0 6.0 7.0 8.0) mc_to))
(assert-list-eq "more lose their end" (path 9.0 9.0 8.0 8.0 7.0 7.0)
	(points-line (path 9.0 9.0 8.0 8.0 7.0 7.0 6.0 6.0) mc_to))
(assert-list-eq "none is the line it will be" (list mc_to mc_to) (list (points-line :nil mc_to) (points-line (path) mc_to)))

(defq mc_f (Figure) mc_line (path 0.0 0.0 10.0 0.0) mc_goal (list (list :nil (path 0.0 4.0 10.0 8.0)) (list :t (path 1.0 1.0 2.0 2.0)))
	mc_p (Points mc_goal 1.0 (const ease-linear)))
(. mc_f :set_outline (list (list :nil mc_line)))
(assert-eq "an outline to another, half way" :t (mc-turn mc_p mc_f 0.5))
(assert-list-eq "each point half way, a line it had not is there" (list (list :nil (path 0.0 2.0 10.0 4.0)) (list :t (path 1.0 1.0 2.0 2.0)))
	(get :fig_outline mc_f))
(assert-list-eq "the line it began with is as it was" (path 0.0 0.0 10.0 0.0) mc_line)
(assert-eq "then it is over" :nil (mc-turn mc_p mc_f 0.5))
(assert-true "and has the very outline" (eql mc_goal (get :fig_outline mc_f)))
