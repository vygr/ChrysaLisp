;assures apps/demos/voxel/works apps/demos/voxel/stander
(report-header "Voxel's marbles: they go round, and the dominoes fall, stay down and stand up again")
(import "apps/demos/voxel/works.inc")
(import "./set_kit.inc")

(defq vw_tumble (sk-tumble *works_shapes*) vw_works (Works vw_tumble) vw_curl (first (get :sets vw_works)) vw_wall (second (get :sets vw_works))
	vw_tiles (first vw_curl) vw_high (map (# (second (elem-get %0 +tumbled_at))) vw_tiles) vw_most +double_0 vw_fell 0)
(def vw_works :down_for +double_4)
(assert-true "a curl of a hundred dominoes, asleep where they stand" (and (> (length vw_tiles) 100) (every (# (. vw_tumble :resting? %0)) vw_tiles)))
(assert-true "and no domino or block is in another" (sk-apart? vw_tumble))
(defun vw-look ()
	;the most any domino has gone up over where it stood, but as it is put back
	(when (/= (elem-get vw_curl +stood_at) +set_rising)
		(setq vw_fell (max vw_fell (elem-get vw_curl +stood_moved))
			vw_most (reduce (const max) (map (# (- (second (elem-get %0 +tumbled_at)) %1)) vw_tiles vw_high) vw_most))))
;the last goes down in the 28th second
(sk-on vw_works vw_tumble 1800 vw-look)
(assert-eq "a ball starts them, and every one comes down" (length vw_tiles) vw_fell)
(assert-true "and none goes up on the others" (< vw_most +double_4))
(assert-true "some of the marbles are in the wheel's cups" (some (const identity) (get :carried vw_works)))
(assert-true "and all go down the pipes, none over their sides" (every (lambda (thing)
	(bind '(x y z) (nums-sub (elem-get thing +tumbled_at) (works-at 0 0 0)))
	(and (< (abs (- z (n2d +pipes_back))) +double_9) (> y +double_2))) (get :balls vw_works)))
(assert-list-eq "a while after they stand again, each in its place" '(:t :t) (sk-back? vw_works vw_tumble 0 900))
(assert-eq "the wall of blocks still stands" 0 (sk-out vw_wall))
(times 6 (. vw_tumble :fire +works_steel (nums-add (elem-get (first (first vw_wall)) +tumbled_at) (sk-at 0 6 60)) (sk-at 0 0 -480)) (sk-on vw_works vw_tumble 12))
(assert-list-eq "till balls are thrown at it, and then goes back up" '(:t :t) (sk-back? vw_works vw_tumble 1 1200))

;one of its balls off the edge, far under it, is back at its pipe
(defq vw_ball (last (get :balls vw_works)))
(stand-put (elem-get vw_ball +tumbled_at) (sk-at 390 -108 390))
(. vw_works :step +sk_dt)
(assert-true "a ball that fell off the edge is put back" (< (vec-dist (elem-get vw_ball +tumbled_at) (. vw_works :ball_home (dec +marbles))) +double_1))
