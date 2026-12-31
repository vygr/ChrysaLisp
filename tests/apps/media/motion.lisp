(report-header "Motion app: the sizes of the picture, what is kept, seeks, and each film to its end")

;from the size it is, the next of the steps of its shape, in quarters of its
;width: 160 is 640 by 480, 200 is 800 by 600, 256 is 1024 by 768. The most
;is what the screen has room for, the least 640 by 480. A size between steps,
;as a window sized by hand is, goes to the next step that way
(defq mp_out (split (test-output (cat
		"(catch (import {apps/media/motion/app.lisp}) :t)"
		" (print (list (picture-next 160 400 1) (picture-next 200 400 1) (picture-next 210 400 1) (picture-next 320 400 1) (picture-next 400 400 1)))"
		" (print (list (picture-next 400 400 -1) (picture-next 210 400 -1) (picture-next 200 400 -1) (picture-next 160 400 -1) (picture-next 100 400 -1)))"
		" (print (list (picture-next 160 300 1) (picture-next 256 300 1) (picture-next 300 300 1) (picture-next 400 300 -1)))")) "\n"))
(assert-list-eq "up, down, and with room for less: a step at a time, from between steps to the next, no more than the room and no less than 640 by 480"
	'("(200 256 256 400 400)" "(320 200 160 160 160)" "(200 300 300 300)") (slice mp_out 0 3))

;what it was showing when closed is what it opens on: the film, its seed, the
;step it was at, playing or not, where the window was and the picture's size.
;Into a file of the test's own, not the user's
(defq mp_cfg (split (test-output (cat
		"(catch (import {apps/media/motion/app.lisp}) :t)"
		" (setq *config_file* {tests/scratch/test_motion_app.tre}) (config-load)"
		" (film-open {apps/media/motion/films/build.mtn}) (scene-new 12345) (setq playing :nil target 300)"
		" (. *window* :change 40 50 700 600) (. *picture* :change 0 0 800 600)"
		" (config-save) (setq *config* :nil) (config-load)"
		" (print (gather *config* :film :seed :step :playing :x :y :width :height))"
		" (pii-remove *config_file*)")) "\n"))
(assert-eq "saved and loaded, it is as it was" "(\qapps/media/motion/films/build.mtn\q 12345 300 :nil 40 50 800 600)" (first mp_cfg))

;the scene is its child's, ./child.lisp, its film read into it, and the
;child's is a cache: a seek
;forward from where it is, and one back from an I-frame, give the scene that
;plain steps from its seed give, every figure where it is
(defq mc_out (split (test-output (cat
		"(catch (import {apps/media/motion/child.lisp}) :t)"
		" (defun mc-sum () (defq s 0) (. stage :each_node (lambda (n)"
		" (setq s (+ s (n2i (* 100.0 (ifn (get :fig_x n) 0.0))) (n2i (* 100.0 (ifn (get :fig_y n) 0.0)))))))"
		" (list (get :ros_ticks stage) s (length (. stage :children))))"
		" (defq mbox (mail-mbox))"
		" (film-load {apps/media/motion/films/build.mtn}) (scene-have 12345) (seek-to 900 mbox) (defq ahead (mc-sum) copies (length iframes))"
		" (seek-to 450 mbox) (defq back (mc-sum))"
		" (scene-make 12345) (times 450 (. stage :tick +ros_step)) (defq plain_back (mc-sum))"
		" (times 450 (. stage :tick +ros_step))"
		" (print ahead) (print (mc-sum)) (print back) (print plain_back) (print copies)")) "\n"))
(assert-list-eq "a seek forward is the scene its steps make, and so is one back, from an I-frame the first kept" '(:t :t :t)
	(list (eql (first mc_out) (second mc_out)) (eql (third mc_out) (elem-get mc_out 3)) (> (str-to-num (elem-get mc_out 4)) 1)))

;how long each film was last found to be is kept with the config, by its
;path, what the bar of the next scan of it is of: a film of the app's with
;none kept has about what it was, and the bar shows the steps run of that,
;no more than all; a film of the user's never scanned has none
(defq mp_len (split (test-output (cat
		"(catch (import {apps/media/motion/app.lisp}) :t)"
		" (setq *config_file* {tests/scratch/test_motion_len.tre}) (config-load)"
		" (. lengths :insert {apps/media/motion/films/build.mtn} 777) (config-save) (setq *config* :nil lengths :nil) (config-load)"
		" (print (. lengths :find {apps/media/motion/films/build.mtn}))"
		" (setq film {apps/media/motion/films/build.mtn}) (scan-show 300) (print (list (get :value *scan*) (get :maximum *scan*)))"
		" (scan-show 5000) (print (list (get :value *scan*) (get :maximum *scan*)))"
		" (setq lengths (Fmap 11)) (config-save) (setq *config* :nil lengths :nil) (config-load)"
		" (print (list (. lengths :find {apps/media/motion/films/physics.mtn}) (. lengths :find {usr/Test/films/mine.mtn})))"
		" (pii-remove *config_file*)")) "\n"))
(assert-list-eq "a length found is kept, and the scan's bar is the steps run of it, no more than all of it" '("777" "(300 777)" "(777 777)")
	(slice mp_len 0 3))
(assert-eq "a film of the app's with none kept has about what it was, one of the user's none" "(7965 :nil)" (elem-get mp_len 3))

;a scout's I-frames, sent to the child that draws: the scene written at
;two steps, mailed the later first. Mail comes in any order, and the later
;may speak of outlines the earlier brought, so it is sought from only when
;the earlier is here. A seek from it is the scene plain steps give
(defq ms_out (split (test-output (cat
		"(catch (import {apps/media/motion/child.lisp}) :t)"
		" (defun mc-sum () (defq s 0) (. stage :each_node (lambda (n)"
		" (setq s (+ s (n2i (* 100.0 (ifn (get :fig_x n) 0.0))) (n2i (* 100.0 (ifn (get :fig_y n) 0.0)))))))"
		" (list (get :ros_ticks stage) s (length (. stage :children))))"
		" (defq mbox (mail-mbox) got (mail-mbox) sent (iframe-sent) msgs (list))"
		" (film-load {apps/media/motion/films/build.mtn}) (scene-make 12345)"
		" (each (lambda (which) (times 300 (. stage :tick +ros_step))"
		" (scout-send got 12345 which sent) (push msgs (mail-read got))) '(0 1))"
		" (times 50 (. stage :tick +ros_step)) (defq plain (mc-sum))"
		" (setq have :nil) (scene-have 12345)"
		" (mail-send ibox (second msgs)) (sent-take) (print sent_whole)"
		" (mail-send ibox (first msgs)) (sent-take) (print sent_whole)"
		" (mail-send ibox (cat (char 999 8) (char 2 8) (char 900 8))) (sent-take) (print sent_whole)"
		" (seek-to 650 mbox) (print (mc-sum)) (print plain)"
		" (print (list (length iframes) (first (first iframes))))")) "\n"))
(assert-list-eq "the later I-frame alone is not sought from, with the earlier here both are, one of another seed is left" '("0" "2" "2") (slice ms_out 0 3))
;it went on from step 600: the one copy of its own it kept on the way is of 601
(assert-list-eq "a seek from a scout's I-frame is the scene its steps make, and was from it, not from the scene's start"
	(list (elem-get ms_out 4) "(1 601)") (list (elem-get ms_out 3) (elem-get ms_out 5)))

;the films, each all of it from its seed, in simulated time, a picture in
;every so many on a canvas no one sees: any fault in one stops the test
(import "gui/canvas/lisp.inc")
(import "lib/motion/rostrum.inc")
(defq stage (Rostrum 640 480 700.0 4321) restart :nil
	mv_canvas (. (Canvas 320 240) :set_canvas_flags +canvas_flag_antialias) mv_view (fixeds 0.5 0.0 0.0 0.0 0.5 0.0))
(import "apps/media/motion/scene.inc")
(defun mv-play (film dt every look)
	; (mv-play film dt every look) -> secs
	;to where it says to begin again, or ten minutes of its own time.
	;one tick in every is drawn, and (look) called
	(setq stage (Rostrum 640 480 700.0 4321) restart :nil)
	(film)
	(defq ticks 0)
	(while (and (not restart) (< (* dt (n2q ticks)) 600.0))
		(. stage :tick dt)
		(when (= 0 (% (setq ticks (inc ticks)) every))
			(. stage :draw mv_canvas mv_view)
			(look))
		(task-slice))
	(* dt (n2q ticks)))

;in the story, in a group of chips, nothing that came later is drawn over the
;mail
(import "apps/media/motion/films/story.mtn")
(defq mv_letters 0 mv_buried 0)
(defun mv-mail ()
	(defq seen :nil)
	(each (lambda (node)
			(defq name (. node :get_name))
			(cond
				((eql name "letter") (setq seen :t mv_letters (inc mv_letters)))
				((or (eql name "row") (eql name "net")) (setq seen :nil))
				((and seen (or (eql name "chip") (eql name "tile") (eql name "link")))
					(setq mv_buried (inc mv_buried)))))
		(get :ros_order stage)))
(defq mv_secs (mv-play story-new 0.1 10 mv-mail))
(assert-list-eq "the story comes to its end, in a minute or two, with mail, all of it on top of what came later" '(:t :t :t 0)
	(list restart (< 60.0 mv_secs 180.0) (> mv_letters 0) mv_buried))
(import "apps/media/motion/films/build.mtn")
(defq mv_secs (mv-play build-new 0.1 10 (lambda ())))
(assert-list-eq "the build comes to its end, in a few minutes" '(:t :t) (list restart (< 60.0 mv_secs 300.0)))
(import "apps/media/motion/films/physics.mtn")
(defq mv_beats (list))
(mv-play physics-new +ros_step 30 (lambda () (unless (find (get :beat stage) mv_beats) (push mv_beats (get :beat stage)))))
(assert-list-eq "the Physics film comes to its end, through each of its beats"
	'(:t (:drift :grid :hit :shapes :narrow :kinds :pull :radar :cast :view :fixed :demos)) (list restart mv_beats))

;the balls, which have no end: kept in by the walls, no faster for meeting
;each other
(import "apps/media/motion/films/balls.mtn")
(setq stage (Rostrum 640 480 700.0) restart :nil)
(balls-new)
(times 600 (. stage :tick 0.033))
(defq mv_balls (. stage :find_nodes "ball"))
(assert-list-eq "there are balls, and of them out of the walls, or too fast" '(:t ()) (list (>= (length mv_balls) +min_balls) (map (lambda (b)
		(list (get :fig_x b) (get :fig_y b) (get 'rate (get :rate_x b)) (get 'rate (get :rate_y b)) (get :fig_sx b)))
	(filter (lambda (b)
		(defq vx (get 'rate (get :rate_x b)) vy (get 'rate (get :rate_y b)))
		(nand (< -100.0 (get :fig_x b) 740.0) (< -100.0 (get :fig_y b) 580.0) (< (sqrt (+ (* vx vx) (* vy vy))) 180.0))) mv_balls))))
;a ball sent back out while it is still in a wall is turned again
(setq stage (Rostrum 640 480))
(wall-new -40.0 -40.0 680.0 0.0 0.0 1.0)
(ball-new 320.0 100.0 20.0)
(times 20 (. stage :tick 0.033))
(defq mv_ball (first (. stage :find_nodes "ball")) mv_rate (get :rate_y mv_ball) mv_rates (list))
(. mv_ball :set_place :fig_y -5.0)
(def (get :rate_x mv_ball) 'rate 0.0)
(times 2
	(def mv_rate 'rate -50.0)
	(. stage :tick 0.033)
	(push mv_rates (get 'rate mv_rate)))
(assert-list-eq "a ball going up comes to the top wall and turns, and turns again still in it" '(50.0 50.0) mv_rates)
