(report-header "GPU: fires left burning, what they burn on, and their light")

(import "lib/gpu/fires.inc")

;burning as long as they are to, as hot as it has caught, dying at the end
(assert-list-eq "not caught yet, burning, dying down, and out" (list 0d 1d :t 0d) (list
	(fire-heat 0d 1d 10d 2d)
	(fire-heat 1d 0d 10d 4d)
	(< 0d (fire-heat 1d 0d 10d 9d) 1d)
	(fire-heat 1d 0d 10d 11d)))

(defq +tf_far 100d tf_fires (Fires 1 3) tf_at (doubles 0d 10d 0d) tf_dt 0.05d tf_now 0d tf_thing tf_at tf_rests :nil
	tf_embers 0 tf_step (lambda (n)
		(times n
			(setq tf_now (+ tf_now tf_dt))
			(. tf_fires :step tf_now tf_dt (lambda (&) (if tf_thing (list tf_thing tf_rests)))
				(lambda (at) (if (<= (second at) 0d) (list (doubles (first at) 0d (third at)) :ground))))
			(setq tf_embers (+ tf_embers (length (. tf_fires :embers))))))
	tf_place (lambda () (elem-get (first (get :all tf_fires)) +fire_at)))
(assert-eq "none, no draw" 0 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(. tf_fires :add tf_at 2d 10d tf_now :thing)
(setq tf_thing (doubles 3d 9d 0d))
(tf_step 1)
(assert-true "it goes where what it is on goes" (eql (tf_place) tf_thing))
(tf_step 10)
(assert-list-eq "unseen as that moves, nor a light" '(0 0) (list
	(length (. tf_fires :draws tf_now :nil tf_at +fire_files))
	(length (. tf_fires :lights tf_now tf_at 1d +tf_far))))
(setq tf_rests :t)
(tf_step 10)
(assert-eq "caught as it comes to rest" 1 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(setq tf_thing :nil)
(tf_step 8)
(assert-eq "that gone, out" 0 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(assert-true "as it falls" (< 0d (second (tf_place)) 9d))
(tf_step 50)
(assert-eq "to what is under it, and burns on there" 0d (second (tf_place)))
(assert-list-eq "one draw of them, an instance each, and a light, none from as far as it is seen" (list 6 :t 0d) (list
	(length (second (first (first (. tf_fires :draws tf_now :nil tf_at +fire_files)))))
	(> (third (first (. tf_fires :lights tf_now tf_at 1d +tf_far))) 0d)
	(abs (third (first (. tf_fires :lights tf_now (const (doubles 500d 0d 0d)) 1d +tf_far))))))
(assert-eq "burning, no embers" 0 (length (. tf_fires :embers)))
;a spark thrown, its embers behind it, a fire where it lands
(. tf_fires :add tf_at 2d 10d tf_now :nil (doubles 5d 2d 0d))
(setq tf_embers 0)
(tf_step 4)
;about 1.1 m flown in 4 steps, an ember each +ember_apart, 0.35 m, of it
(assert-list-eq "a spark leaves embers, so far apart along its way, and is no flame yet" (list :t 0d) (list
	(<= 2 tf_embers 4)
	(elem-get (last (get :all tf_fires)) +fire_lit)))
(tf_step 60)
(enum-bind +fire (last (get :all tf_fires)) at key lit)
(assert-list-eq "it lands where it was thrown, and sets a fire going there" (list :t (list :ground 1d)) (list
	(and (> (first at) 5d) (= (second at) 0d) :t)
	(list key lit)))
(assert-true "it smokes as it burns" (> (length (. tf_fires :smoke tf_now 1d 10d)) 0))
(tf_step 200)
(assert-list-eq "and burnt out does not, burnt out, it is gone" '(0 0) (list
	(length (. tf_fires :smoke tf_now 1d 10d))
	(. tf_fires :count)))
(times 5 (. tf_fires :add tf_at 2d 10d tf_now :ground))
(assert-eq "no more than asked" 3 (. tf_fires :count))
(. tf_fires :douse (const (doubles 0d 10d 20d)) 5d)
(assert-eq "none near, none stamped out" 3 (. tf_fires :count))
(. tf_fires :douse tf_at 5d (lambda (key) :t))
(assert-eq "none spared is stamped out" 3 (. tf_fires :count))
(. tf_fires :douse tf_at 5d (lambda (key) (eql key :other)))
(assert-eq "stamped out" 0 (. tf_fires :count))
(. tf_fires :add tf_at 2d 10d tf_now :ground)
(assert-eq "all put out" 0 (. (. tf_fires :clear) :count))
