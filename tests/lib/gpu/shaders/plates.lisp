(report-header "Shader plates: a rectangle's distance, a soft edge and a dome")

(import "./shade_kit.inc")

(defq pl_prog (shader-load (sk-file "plates")))
(bind '(pl_rect pl_inside pl_dome) (map (# (shader-vp-func pl_prog %0)) '(rect inside dome)))
;of a rectangle 4 by 2 about 10 20, and places in it and out
(assert-list-eq "in it the way to its nearest side, out the way to its nearest edge or corner, a shape's edge is soft over twice its width, half there on it, a dome is a half ball, flat past its foot" '(:t :t :t) (list
	(if (sk-near? '(-1.0 -0.5 0.0 2.0 3.0 5.0 5.0) (map (# (sk-call pl_rect %0 '(10.0 20.0) '(2.0 1.0)))
		'((10.0 20.0) (11.5 20.0) (12.0 20.5) (14.0 20.0) (10.0 16.0) (15.0 25.0) (5.0 15.0)))) :t)
	(if (sk-near? '(1.0 1.0 0.75 0.5 0.0 0.0)
	(map (# (sk-call pl_inside %0 0.2)) '(-9.0 -0.2 -0.1 0.0 0.2 9.0))) :t)
	(if (sk-near? '(1.0 0.8 0.6 0.0 0.0)
	(map (# (sk-call pl_dome %0 10.0)) '(0.0 6.0 8.0 10.0 30.0))) :t)))
