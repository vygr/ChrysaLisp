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
(assert-list-eq "none of the way, less than none and past the end, each a channel still" '(0x12345678 0xff000000 0xff00ff00)
	(list (motion-mix 0x12345678 0xffabcdef 0.0) (motion-mix 0xff000000 0xffffffff -1.0) (motion-mix 0xff800000 0xff00ff00 2.0)))
(assert-list-eq "each channel by itself, up and down, red to none is red seen through, and none to none" '(0x40c02060 0x40ff0000 0)
	(list (motion-mix 0x00ff0040 0x80814080 0.5) (motion-mix 0xffff0000 0 0.75) (motion-mix 0 0 0.5)))

;what a new value lets go of
(defun mc-kept ((key val))
	; (mc-kept (key val)) -> (val local flat), as they are after key is set
	(defq fig (Figure))
	(def fig :fig_local :here :fig_flat :here :fig_fill 0xff000000)
	(motion-set fig key val)
	(list (get key fig) (get :fig_local fig) (get :fig_flat fig)))
(assert-list-eq "a place, its matrix, a width, its flattening, an alpha, neither, a fill to none, the flattening"
	'((1.0 :nil :here) (2.0 :here :nil) (0.5 :here :here) (0 :here :nil))
	(map (const mc-kept) '((:fig_ry 1.0) (:fig_width 2.0) (:fig_alpha 0.5) (:fig_fill 0))))

;a tween that waits, and one of no time. It starts from what there is then
(defq mc_f (Figure) mc_t (Tween :fig_x 10.0 1.0 (const ease-linear) :nil 1.0))
(defq mc_waits (mc-turn mc_t mc_f 0.5))
(def mc_f :fig_x 6.0)
(assert-list-eq "it waits, then half its time after that, then over" '(:t :t 8.0 :nil 10.0)
	(list mc_waits (mc-turn mc_t mc_f 1.0) (get :fig_x mc_f) (mc-turn mc_t mc_f 1.0) (get :fig_x mc_f)))
(assert-list-eq "in no time it is there at once" '(:nil 3.0) (list (mc-turn (Tween :fig_y 3.0 0.0) mc_f 0.0) (get :fig_y mc_f)))
(def mc_f :fig_fill 0xff000000)
(mc-turn (Tween :fig_fill 0xffffffff 2.0 (const ease-linear)) mc_f 1.0)
(assert-eq "a colour goes by its channels" 0xff808080 (get :fig_fill mc_f))

;a rate that grows, for a time
(defq mc_f (Figure) mc_over 0 mc_r (Rate :fig_x 0.0 2.0 1.0 (lambda (f c) (setq mc_over (inc mc_over)))))
(assert-list-eq "a second at the rate it is after its half second, over when its time is" '(:t 0.5 :nil 1.5 1)
	(list (mc-turn mc_r mc_f 0.5) (get :fig_x mc_f) (mc-turn mc_r mc_f 0.5) (get :fig_x mc_f) mc_over))

;a wave for a time goes back where it was
(defq mc_f (Figure) mc_w (Wave :fig_x 4.0 1.0 0.0 1.0))
(def mc_f :fig_x 7.0)
(mc-turn mc_w mc_f 0.75)
(defq mc_low (get :fig_x mc_f))
(assert-list-eq "three quarters round it is at the bottom, and then where it was" '(:t :nil 7.0)
	(list (mc-near mc_low 3.0) (mc-turn mc_w mc_f 0.25) (get :fig_x mc_f)))

;a jolt dies away
(defq mc_f (Figure) mc_s (Shake :fig_y 8.0 1.0) mc_far 0)
(def mc_f :fig_y 100.0)
(defq mc_ats (map! (lambda () (mc-turn mc_s mc_f 0.1) (- (get :fig_y mc_f) 100.0)) '() 0 10))
(assert-list-eq "it does move, never further than what is left of its size, and is back where it was" '(:t () 100.0)
	(list (if (some (# (> (abs %0) 0.5)) mc_ats) :t)
		(filter (# (> (abs %0) (* 8.0 (- 1.01 (/ (n2q (inc (!))) 10.0))))) mc_ats) (get :fig_y mc_f)))

;so many a second at any frame rate
(defun mc-made (dt turns)
	(defq made 0 comp (Emit 8.0 (lambda (f) (setq made (inc made)))))
	(times turns (mc-turn comp :nil dt))
	made)
(assert-list-eq "8 a second for 2, by long turns and short, and none due yet" '(16 16 16 0) (list (mc-made 2.0 1) (mc-made 0.5 4) (mc-made 0.0625 32) (mc-made 0.0625 1)))

;tied to another, scaled, until it goes
(defq mc_a (Figure) mc_b (Figure) mc_t (Tie mc_a '(:fig_x :fig_y) 1.0 -2.0))
(def mc_a :fig_x 5.0 :fig_y 0.0)
(assert-list-eq "each attribute, scaled then offset" '(:t -9.0 1.0) (list (mc-turn mc_t mc_b 0.1) (get :fig_x mc_b) (get :fig_y mc_b)))
(def mc_a :fig_dead :t)
(assert-list-eq "it is dead and this is over, and so are no cues, at once" '(:nil :nil) (list (mc-turn mc_t mc_b 0.1) (mc-turn (Cues) mc_a 0.1)))

;a line's points, to be as many as another's
(defq mc_to (path 0.0 0.0 1.0 1.0 2.0 2.0))
(assert-list-eq "fewer grow from its last, more lose their end, and none, or an empty one, is the line it will be"
	(list (path 5.0 6.0 7.0 8.0 7.0 8.0) (path 9.0 9.0 8.0 8.0 7.0 7.0) mc_to mc_to)
	(map (# (points-line %0 mc_to)) (list (path 5.0 6.0 7.0 8.0) (path 9.0 9.0 8.0 8.0 7.0 7.0 6.0 6.0) :nil (path))))

(defq mc_f (Figure) mc_line (path 0.0 0.0 10.0 0.0) mc_goal (list (list :nil (path 0.0 4.0 10.0 8.0)) (list :t (path 1.0 1.0 2.0 2.0)))
	mc_p (Points mc_goal 1.0 (const ease-linear)))
(. mc_f :set_outline (list (list :nil mc_line)))
(mc-turn mc_p mc_f 0.5)
(assert-list-eq "each point half way, a line it had not is there" (list (list :nil (path 0.0 2.0 10.0 4.0)) (list :t (path 1.0 1.0 2.0 2.0)))
	(get :fig_outline mc_f))
(assert-list-eq "the line it began with is as it was" (path 0.0 0.0 10.0 0.0) mc_line)
(assert-true "then it is over, and has the very outline" (and (not (mc-turn mc_p mc_f 0.5)) (eql mc_goal (get :fig_outline mc_f))))
