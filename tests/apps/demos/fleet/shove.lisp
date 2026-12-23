(report-header "Fleet: the big things that meet, knocked apart, the lighter the more, turned if off their middle, walls not moved, and a part cut off let out")

(import "apps/demos/fleet/shove.inc")
(import "apps/demos/fleet/adrift.inc")
(import "apps/demos/fleet/hull_wreck.inc")

(defq +tfo_90 (n2d 90) +tfo_still (doubles +double_0 +double_0 +double_0) *tfo_box* (list (doubles +double_-10 +double_-10 +double_-10) (doubles +double_10 +double_10 +double_10)))
(defun tfo-at (x y z) (list (doubles (n2d x) (n2d y) (n2d z)) (quat-unity)))
(defun tfo-vel (x y z) (doubles (n2d x) (n2d y) (n2d z)))
(defun tfo-momentum (shoves keys masses)
	(reduce (const nums-add) (map (# (nums-scale (first (. shoves :going %0)) %1)) keys masses)))
(defq +tfo_near (n2d 0.0001) +tfo_heavy (n2d 100))

(defq tfo_shoves (Shoves))
(. tfo_shoves :add 1 (tfo-at 0 0 0) (list (list *tfo_box*) :nil (list (list (doubles +double_10 +double_-10 +double_-10) (doubles (const (n2d 30)) +double_10 +double_10)))) +double_10)
(assert-list-eq "one of two sections, the box of both" '((-10 -10 -10) (30 10 10)) (map (# (map (const n2i) %0)) (. tfo_shoves :box 1)))
(assert-list-eq "the end one gone, the box of what is left" '((-10 -10 -10) (10 10 10)) (map (# (map (const n2i) %0)) (. (. tfo_shoves :left 1 (# (/= %0 2))) :box 1)))

;in the box of all of one, in the gap between its two sections: not met,
;till it is in one of them, the one turned a quarter and far from the start
(defq tfo_shoves (Shoves) tfo_quarter (list (doubles (const (n2d 500)) +double_0 +double_0) (quat-axis-angle (doubles +double_0 +double_0 +double_1) +double_hpi)) tfo_gap (lambda (y)
	(. tfo_shoves :place 2 (tfo-at 500 y 0) (cat +tfo_still) (cat +tfo_still))
	(length (. tfo_shoves :meet +double_1/20))))
(.-> tfo_shoves
	(:add 1 tfo_quarter (list (list *tfo_box*) (list (list (doubles +tfo_90 +double_-10 +double_-10) (doubles (const (n2d 110)) +double_10 +double_10)))) (* +double_10 +double_10))
	(:add 2 (tfo-at 500 50 0) (list (list *tfo_box*)) +double_10))
(assert-list-eq "in its box but in none of it, not met" '(0 1 1 0) (map tfo_gap '(50 85 15 130)))

;a section of two boxes, an L, one leg along x and one up y: what is in its
;box but in the corner it leaves is not met, what is in either leg is, and
;the once
(defq tfo_shoves (Shoves) tfo_corner (lambda (x y)
	(. tfo_shoves :place 2 (tfo-at x y 0) (cat +tfo_still) (cat +tfo_still))
	(length (. tfo_shoves :meet +double_1/20)))
	tfo_ell (list (list (doubles +double_-10 +double_-10 +double_-10) (doubles +tfo_90 +double_10 +double_10)) (list (doubles +double_-10 +double_10 +double_-10) (doubles +double_10 +tfo_90 +double_10))))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list tfo_ell) (* +double_10 +double_10)) (:add 2 (tfo-at 60 60 0) (list (list *tfo_box*)) +double_10))
(assert-list-eq "in the corner of an L, not met; on its legs, met the once; past it, not" '(0 1 1 1 0) (map tfo_corner '(60 60 15 5 120) '(60 15 60 5 5)))
;its leg up y shot away: what was on that is met no more, and it is no
;taller than what is left
(. tfo_shoves :part 1 0 (list (first tfo_ell)))
(assert-list-eq "a leg gone, what was on it not met, the other yet" '(0 1) (map tfo_corner '(15 60) '(60 15)))
(assert-list-eq "and its box is of what is left" '((-10 -10 -10) (90 10 10)) (map (# (map (const n2i) %0)) (. tfo_shoves :box 1)))
;the same L met by another, its own turned half round: leg to leg, or each
;in the other's corner
(defq tfo_shoves (Shoves) tfo_half (quat-axis-angle (doubles +double_0 +double_0 +double_1) +double_pi) tfo_hook (lambda (x y)
	(. tfo_shoves :place 2 (list (first (tfo-at x y 0)) tfo_half) (cat +tfo_still) (cat +tfo_still))
	(length (. tfo_shoves :meet +double_1/20))))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list tfo_ell) (* +double_10 +double_10)) (:add 2 (tfo-at 70 70 0) (list tfo_ell) +double_10))
(assert-list-eq "two L's, each in the other's corner, not met; nearer, they are" '(0 1) (map tfo_hook '(120 95) '(120 95)))

;two as heavy, one coming on to the other, just in it
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list (list *tfo_box*)) +double_10) (:add 2 (tfo-at 19 0 0) (list (list *tfo_box*)) +double_10))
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
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list (list *tfo_box*)) +tfo_heavy) (:add 2 (tfo-at 19 12 0) (list (list *tfo_box*)) +double_10))
(. tfo_shoves :place 2 (tfo-at 19 12 0) (tfo-vel -4 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(bind '(tfo_vel1 tfo_spin1) (. tfo_shoves :going 1))
(bind '(tfo_vel2 tfo_spin2) (. tfo_shoves :going 2))
(assert-true "the lighter is changed the more" (> (vec-dist tfo_vel2 (tfo-vel -4 0 0)) (* +double_5 (vec-length tfo_vel1))))
(assert-true "off their middles, both turn, the lighter faster" (> (vec-length tfo_spin2) (vec-length tfo_spin1) +double_0))

;a wall, and one that is not moved, stay
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:wall -1 (list +tfo_still :nil (list :box +double_10 +double_10 +double_10)) (tfo-at 0 0 0)) (:add 3 (tfo-at 40 0 0) (list (list *tfo_box*)) :nil)
	(:add 1 (tfo-at 20 0 0) (list (list (list (doubles +double_-10 +double_-2 +double_-2) (doubles +double_10 +double_2 +double_2)))) +double_10))
(. tfo_shoves :place 1 (tfo-at 19 0 0) (tfo-vel -3 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(assert-true "thrown back by a wall" (> (first (first (. tfo_shoves :going 1))) +double_0))
(. tfo_shoves :place 1 (tfo-at 21 0 0) (tfo-vel 3 0 0) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(assert-true "and by what is not moved, still where it is" (and (< (first (first (. tfo_shoves :going 1))) +double_0) (eql (first (. tfo_shoves :going 3)) +tfo_still)))
(assert-list-eq "two that never move do not meet" '() (progn (. tfo_shoves :place 3 (tfo-at 5 0 0) (cat +tfo_still) (cat +tfo_still)) (. tfo_shoves :gone 1) (. tfo_shoves :meet +double_1/20)))

;cut from another, let out of it, then met as any other
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list (list *tfo_box*) :nil) +double_10) (:add 2 (tfo-at 5 0 0) (list (list *tfo_box*)) +double_10 '(1)))
(assert-list-eq "in what it was cut from, not met" '() (. tfo_shoves :meet +double_1/20))
(. tfo_shoves :place 2 (tfo-at 30 0 0) (cat +tfo_still) (cat +tfo_still))
(. tfo_shoves :meet +double_1/20)
(. tfo_shoves :place 2 (tfo-at 19 0 0) (tfo-vel -2 0 0) (cat +tfo_still))
(assert-eq "clear of it once, then met" 1 (length (. tfo_shoves :meet +double_1/20)))
(defq tfo_shoves (Shoves))
(.-> tfo_shoves (:add 1 (tfo-at 0 0 0) (list (list *tfo_box*)) +double_10) (:add 2 (tfo-at 5 0 0) (list (list *tfo_box*)) +double_10 '(1)))
(assert-list-eq "or let out for so long, then met" '(0 1) (list (length (. tfo_shoves :meet +double_2)) (length (. tfo_shoves :meet +double_3))))
(assert-true "and eased out of it" (> (first (first (. tfo_shoves :going 2))) +double_0))
(defq tfo_ints (lambda (box) (map (# (map (const n2i) %0)) box)))
(. tfo_shoves :place 1 (tfo-at 50 0 0) (cat +tfo_still) (cat +tfo_still))
(assert-list-eq "the box it is in goes with it" '((40 -10 -10) (60 10 10)) (tfo_ints (. tfo_shoves :box 1)))
(. tfo_shoves :drop 1 0)
(assert-eq "nothing left of it, no box" :nil (. tfo_shoves :box 1))
(assert-eq "nor of one never there" :nil (. tfo_shoves :box 99))
(. tfo_shoves :place 1 (tfo-at 0 0 0) (cat +tfo_still) (cat +tfo_still))
(. tfo_shoves :place 2 (tfo-at 19 0 0) (tfo-vel -2 0 0) (cat +tfo_still))
(assert-list-eq "a section gone is met no more" '() (. tfo_shoves :meet +double_1/20))

;lent to the world of what is loose, a thing its walls there are of: what
;flies into one knocks it, by the size of its boxes, about its middle
(defq tfo_shoves (Shoves) tfo_loose (. (Hull-wreck :nil '("" "") 1 1) :build :nil) tfo_mover (. (get :world tfo_loose) :mover)
	tfo_held (list (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0 +double_1 +double_0 +double_0 +double_0)
		(. tfo_loose :vessel (first (tfo-at 0 0 0))) :nil))
(. tfo_shoves :add 1 (tfo-at 0 0 0) (list (list *tfo_box*)) +double_10)
(. tfo_loose :walls :hull (list (list (list (first (tfo-at 0 0 0)) :nil (list :box +double_10 +double_10 +double_10)) (tfo-at 0 0 0))) tfo_held)
(assert-list-eq "what is at its walls is told from what is clear of them" '(:t :nil)
	(map (# (. tfo_loose :at_wall? (first (tfo-at %0 0 0)) +double_1)) '(10 40)))
(defun tfo-flung (y)
	; (tfo-flung y) -> (felt vel spin)
	;a box thrown at it from the right, so high, as heavy as 1/8 of it
	(defq thing (. (get :world tfo_loose) :add :part (first (tfo-at 14.9 y 0)) (list :box +double_5 +double_5 +double_5) :type +type_part :drift (tfo-vel -8 0 0)
		:spin (cat (tfo-vel 0 0 0) (quat-unity)) :mass (const (n2d 2000))))
	(. tfo_shoves :place 1 (tfo-at 0 0 0) (cat +tfo_still) (cat +tfo_still))
	(defq lent (. tfo_shoves :lend 1 tfo_mover (third tfo_held)))
	(. (get :world tfo_loose) :meet)
	(defq felt (. tfo_shoves :felt 1 tfo_mover (third tfo_held)))
	(. (get :world tfo_loose) :remove thing)
	(cat (list (and lent felt)) (. tfo_shoves :going 1)))
(bind '(tfo_felt tfo_vel1 tfo_spin1) (tfo-flung 0))
(assert-true "a ship is knocked by what flies into it" (and tfo_felt (< (first tfo_vel1) +double_0)))
(assert-true "by no more than it brought, it is eight times as heavy" (< (abs (first tfo_vel1)) +double_2))
(assert-true "high up, it is turned as well" (> (third (third (tfo-flung 8))) +tfo_near))
(assert-eq "clear of it, nothing is felt" :nil (first (tfo-flung 40)))
(. tfo_shoves :weigh 1 :nil)
(assert-eq "nor lent, one that nothing moves" :nil (. tfo_shoves :lend 1 tfo_mover (third tfo_held)))
;walls that go with it, once they are to
(defq tfo_wall (. (. (get :world tfo_loose) :collide) :bodies :fixed) tfo_wall_at (lambda () (n2i (first (. (. (get :world tfo_loose) :collide) :centre (first tfo_wall))))))
(. tfo_loose :walls_move :hull :t)
(elem-set (first tfo_held) 0 +double_10)
(. (. (get :world tfo_loose) :collide) :refile)
(assert-eq "its walls go with it" 10 (tfo_wall_at))

;a ship knocked, slowed by its engines till it is as good as still
(defq tfo_off (Adrift 1 1 (tfo-at 0 0 0) *tfo_box* 1))
(. tfo_off :knocked (tfo-vel 2 0 0) (tfo-vel 0 0 1))
(assert-list-eq "it goes and turns as it was knocked" (list (tfo-vel 2 0 0) (tfo-vel 0 0 1)) (. tfo_off :going))
(defq tfo_left 1000)
(while (and (> tfo_left 0) (not (. tfo_off :steady +double_1/20))) (. tfo_off :step +double_1/20) (setq tfo_left (dec tfo_left)))
(assert-true "it goes on a little, turned, and is still in time" (and (> tfo_left 0) (> (first (get :at tfo_off)) +double_1) (> (abs (nums-dot (get :turn tfo_off) (doubles +double_0 +double_0 +double_1 +double_1))) +double_0)))

;a part come away: it goes out the faster while in the field, and is to be
;let go of once it is out of it
(defq tfv_box (list (doubles +double_-10 +double_-10 +double_-10) (doubles +double_10 +double_10 +double_10))
	tfv_isle (Adrift 50 7 (list (doubles +double_0 +double_0 +double_0) (quat-unity)) tfv_box 900)
	tfv_leaves (lambda (far) (. tfv_isle :leaves far (const (doubles +double_1 +double_0 +double_0)) +double_1)))
(assert-eq "in the field it stays" :nil (tfv_leaves (const (n2d 100))))
(assert-true "and goes out the faster" (> (first (get :vel tfv_isle)) +double_0))
(assert-true "out of it, it goes" (tfv_leaves (const (n2d 601))))

;the bomb draws one in, the bigger the slower, and it stops there
(defq +tfv_200 (n2d 200) tfv_from (lambda (parts off secs)
	; (tfv_from parts off secs) -> metres
	;how far from the bomb one of so many parts is, so far off, after so long
	(defq isle (Adrift 50 7 (list (doubles off +double_0 +double_0) (quat-unity)) tfv_box parts) at (const (doubles +double_0 +double_0 +double_0)))
	(times (* secs 20) (. isle :drawn at (const (n2d 400)) +double_1/20) (. isle :step +double_1/20))
	(vec-length (get :at isle))))
(assert-true "a big one is drawn in" (< (tfv_from 4500 +tfv_200 5) (const (n2d 160))))
(assert-true "a smaller one faster" (< (tfv_from 300 +tfv_200 5) (- (tfv_from 4500 +tfv_200 5) (const (n2d 40)))))
(assert-true "and it stays there" (< (tfv_from 4500 +tfv_200 40) +double_1))
(assert-eq "one too far off is not" 500 (n2i (tfv_from 300 (const (n2d 500)) 5)))
