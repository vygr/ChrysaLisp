(report-header "GPU: fires left burning, what they burn on, and their light")

(import "lib/gpu/fires.inc")

;burning as long as they are to, as hot as it has caught, dying at the end
(assert-list-eq "not caught yet, burning, dying down, and out" (list +double_0 +double_1 :t +double_0) (list
	(fire-heat +double_0 +double_1 +double_10 +double_2)
	(fire-heat +double_1 +double_0 +double_10 +double_4)
	(< +double_0 (fire-heat +double_1 +double_0 +double_10 +double_9) +double_1)
	(fire-heat +double_1 +double_0 +double_10 (const (n2d 11)))))

(defq +tf_far (n2d 100) tf_fires (Fires 1 3) tf_at (doubles +double_0 +double_10 +double_0) tf_dt +double_1/20 tf_now +double_0 tf_thing tf_at tf_rests :nil
	tf_embers 0 tf_step (lambda (n)
		(times n
			(setq tf_now (+ tf_now tf_dt))
			(. tf_fires :step tf_now tf_dt (lambda (&) (if tf_thing (list tf_thing tf_rests)))
				(lambda (at) (if (<= (second at) +double_0) (list (doubles (first at) +double_0 (third at)) :ground))))
			(setq tf_embers (+ tf_embers (length (. tf_fires :embers))))))
	tf_place (lambda () (elem-get (first (get :all tf_fires)) +fire_at)))
(assert-eq "none, no draw" 0 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(. tf_fires :add tf_at +double_2 +double_10 tf_now :thing)
(setq tf_thing (doubles +double_3 +double_9 +double_0))
(tf_step 1)
(assert-true "it goes where what it is on goes" (eql (tf_place) tf_thing))
(tf_step 10)
(assert-list-eq "unseen as that moves, nor a light" '(0 0) (list
	(length (. tf_fires :draws tf_now :nil tf_at +fire_files))
	(length (. tf_fires :lights tf_now tf_at +double_1 +tf_far))))
(setq tf_rests :t)
(tf_step 10)
(assert-eq "caught as it comes to rest" 1 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(setq tf_thing :nil)
(tf_step 8)
(assert-eq "that gone, out" 0 (length (. tf_fires :draws tf_now :nil tf_at +fire_files)))
(assert-true "as it falls" (< +double_0 (second (tf_place)) +double_9))
(tf_step 50)
(assert-eq "to what is under it, and burns on there" +double_0 (second (tf_place)))
(assert-list-eq "one draw of them, an instance each, and a light, none from as far as it is seen" (list 6 :t +double_0) (list
	(length (second (first (first (. tf_fires :draws tf_now :nil tf_at +fire_files)))))
	(> (third (first (. tf_fires :lights tf_now tf_at +double_1 +tf_far))) +double_0)
	(abs (third (first (. tf_fires :lights tf_now (const (doubles (n2d 500) +double_0 +double_0)) +double_1 +tf_far))))))
(assert-eq "burning, no embers" 0 (length (. tf_fires :embers)))
;a spark thrown, its embers behind it, a fire where it lands
(. tf_fires :add tf_at +double_2 +double_10 tf_now :nil (doubles +double_5 +double_2 +double_0))
(setq tf_embers 0)
(tf_step 4)
;about 1.1 m flown in 4 steps, an ember each +ember_apart, 0.35 m, of it
(assert-list-eq "a spark leaves embers, so far apart along its way, and is no flame yet" (list :t +double_0) (list
	(<= 2 tf_embers 4)
	(elem-get (last (get :all tf_fires)) +fire_lit)))
(tf_step 60)
(enum-bind +fire (last (get :all tf_fires)) at key lit)
(assert-list-eq "it lands where it was thrown, and sets a fire going there" (list :t (list :ground +double_1)) (list
	(and (> (first at) +double_5) (= (second at) +double_0) :t)
	(list key lit)))
(assert-true "it smokes as it burns" (> (length (. tf_fires :smoke tf_now +double_1 +double_10)) 0))
(tf_step 200)
(assert-list-eq "and burnt out does not, burnt out, it is gone" '(0 0) (list
	(length (. tf_fires :smoke tf_now +double_1 +double_10))
	(. tf_fires :count)))
(times 5 (. tf_fires :add tf_at +double_2 +double_10 tf_now :ground))
(assert-eq "no more than asked" 3 (. tf_fires :count))
(. tf_fires :douse (const (doubles +double_0 +double_10 (n2d 20))) +double_5)
(assert-eq "none near, none stamped out" 3 (. tf_fires :count))
(. tf_fires :douse tf_at +double_5 (lambda (key) :t))
(assert-eq "none spared is stamped out" 3 (. tf_fires :count))
(. tf_fires :douse tf_at +double_5 (lambda (key) (eql key :other)))
(assert-eq "stamped out" 0 (. tf_fires :count))
(. tf_fires :add tf_at +double_2 +double_10 tf_now :ground)
(assert-eq "all put out" 0 (. (. tf_fires :clear) :count))
