(report-header "Fleet: the big things that meet, knocked apart, the lighter the more, turned if off their middle, walls not moved, and a part cut off let out")

(import "apps/demos/fleet/shove.inc")
(import "apps/demos/fleet/adrift.inc")

(defq +tfo_still (doubles +double_0 +double_0 +double_0) *tfo_box* (list (doubles +double_-10 +double_-10 +double_-10) (doubles +double_10 +double_10 +double_10)))
(defun tfo-at (x y z) (list (doubles (n2d x) (n2d y) (n2d z)) (quat-unity)))
(defun tfo-vel (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tfo-momentum (shoves keys masses)
	(reduce (const nums-add) (map (# (nums-scale (first (. shoves :going %0)) %1)) keys masses)))
(defq +tfo_near (n2d 0.0001) +tfo_heavy (n2d 100))

;two as heavy, one coming on to the other, just in it
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list *tfo_box*) +double_10) (:add 2 (tfo-at 19 0 0) (list *tfo_box*) +double_10))
(. tfo_shoves :place 1 (tfo-at 0 0 0) (tfo-vel 4 0 0) (cat +tfo_still))
(defq tfo_met (. tfo_shoves :meet +double_1/20) tfo_one (first (. tfo_shoves :going 1)) tfo_two (first (. tfo_shoves :going 2)))
(assert-eq "the two meet, once" 1 (length tfo_met))
(assert-true "as fast as they closed" (< (abs (- (last (first tfo_met)) +double_4)) +tfo_near))
(assert-true "the one it met goes on faster than it" (> (first tfo_two) (first tfo_one)))
(assert-true "what they had between them they have yet" (< (vec-dist (tfo-momentum tfo_shoves '(1 2) (list +double_10 +double_10)) (tfo-vel 40 0 0)) +tfo_near))
(assert-true "met square on, neither turns" (every (# (< (vec-length (second (. tfo_shoves :going %0))) +tfo_near)) '(1 2)))
(assert-true "parting, they are let go" (progn (defq tfo_was (cat (first (. tfo_shoves :going 2)))) (. tfo_shoves :meet +double_1/20) (< (vec-dist tfo_was (first (. tfo_shoves :going 2))) +tfo_near)))

;the lighter goes the more, and one met off its middle turns
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list *tfo_box*) +tfo_heavy) (:add 2 (tfo-at 19 12 0) (list *tfo_box*) +double_10))
(. tfo_shoves :place 2 (tfo-at 19 12 0) (tfo-vel -4 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(bind '(tfo_vel1 tfo_spin1) (. tfo_shoves :going 1))
(bind '(tfo_vel2 tfo_spin2) (. tfo_shoves :going 2))
(assert-true "the lighter is changed the more" (> (vec-dist tfo_vel2 (tfo-vel -4 0 0)) (* +double_5 (vec-length tfo_vel1))))
(assert-true "off their middles, both turn, the lighter faster" (> (vec-length tfo_spin2) (vec-length tfo_spin1) +double_0))

;a wall, and one that is not moved, stay
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:wall -1 (list +tfo_still :nil (list :box +double_10 +double_10 +double_10)) (tfo-at 0 0 0)) (:add 3 (tfo-at 40 0 0) (list *tfo_box*) :nil)
	(:add 1 (tfo-at 20 0 0) (list (list (doubles +double_-10 +double_-2 +double_-2) (doubles +double_10 +double_2 +double_2))) +double_10))
(. tfo_shoves :place 1 (tfo-at 19 0 0) (tfo-vel -3 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(assert-true "thrown back by a wall" (> (first (first (. tfo_shoves :going 1))) +double_0))
(. tfo_shoves :place 1 (tfo-at 21 0 0) (tfo-vel 3 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(assert-true "and by what is not moved, still where it is" (and (< (first (first (. tfo_shoves :going 1))) +double_0) (eql (first (. tfo_shoves :going 3)) +tfo_still)))
(assert-list-eq "two that never move do not meet" '() (progn (. tfo_shoves :place 3 (tfo-at 5 0 0) (cat +tfo_still) (cat +tfo_still)) (. tfo_shoves :gone 1) (. tfo_shoves :meet +double_1/20)))

;cut from another, let out of it, then met as any other
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list *tfo_box* :nil) +double_10) (:add 2 (tfo-at 5 0 0) (list *tfo_box*) +double_10 '(1)))
(assert-list-eq "in what it was cut from, not met" '() (. tfo_shoves :meet +double_1/20))
(. tfo_shoves :place 2 (tfo-at 30 0 0) (cat +tfo_still) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(. tfo_shoves :place 2 (tfo-at 19 0 0) (tfo-vel -2 0 0) (cat +tfo_still))
(assert-eq "clear of it once, then met" 1 (length (. tfo_shoves :meet +double_1/20)))
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list *tfo_box*) +double_10) (:add 2 (tfo-at 5 0 0) (list *tfo_box*) +double_10 '(1)))
(assert-list-eq "or let out for so long, then met" '(0 1) (list (length (. tfo_shoves :meet +double_2)) (length (. tfo_shoves :meet +double_3))))
(assert-true "and eased out of it" (> (first (first (. tfo_shoves :going 2))) +double_0))
(. tfo_shoves :drop 1 0)
(. tfo_shoves :place 2 (tfo-at 19 0 0) (tfo-vel -2 0 0) (cat +tfo_still))
(assert-list-eq "a section gone is met no more" '() (. tfo_shoves :meet +double_1/20))

;a ship knocked, slowed by its engines till it is as good as still
(defq tfo_off (Adrift 1 1 (tfo-at 0 0 0) *tfo_box* 1))
(. tfo_off :knocked (tfo-vel 2 0 0) (tfo-vel 0 0 1))
(assert-list-eq "it goes and turns as it was knocked" (list (tfo-vel 2 0 0) (tfo-vel 0 0 1)) (. tfo_off :going))
(defq tfo_left 1000)
(while (and (> tfo_left 0) (not (. tfo_off :steady +double_1/20))) (. tfo_off :step +double_1/20) (setq tfo_left (dec tfo_left)))
(assert-true "it goes on a little, turned, and is still in time" (and (> tfo_left 0) (> (first (get :at tfo_off)) +double_1) (> (abs (nums-dot (get :turn tfo_off) (doubles +double_0 +double_0 +double_1 +double_1))) +double_0)))

;a part come away and left behind: let go of once it has been out of view a
;while, and is some way off; in view it is kept, however long
(defq tfv_box (list (doubles +double_-10 +double_-10 +double_-10) (doubles +double_10 +double_10 +double_10))
	+tfv_off (n2d 400) tfv_lost (lambda (far seen secs)
		; (tfv_lost far seen secs) -> :t | :nil
		(defq isle (Adrift 50 7 (list (doubles +double_0 +double_0 +double_0) (quat-unity)) tfv_box 900) lost :nil)
		(times secs (setq lost (. isle :lost? far seen +double_1)))
		lost))
(assert-list-eq "in view kept, out of it a while let go, not at once, nor by you" '(:nil :t :nil :nil)
	(list (tfv_lost +tfv_off :t 100) (tfv_lost +tfv_off :nil 31) (tfv_lost +tfv_off :nil 10) (tfv_lost (const (n2d 100)) :nil 100)))
(assert-true "too far to matter let go, in view or not" (tfv_lost (const (n2d 4000)) :t 1))
