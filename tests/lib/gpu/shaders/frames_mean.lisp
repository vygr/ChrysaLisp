(report-header "Shader frames_mean: the mean of two to four sub-frames")

(import "./shade_kit.inc")

(defq mf_px (sk-pixel "frames_mean") mf_red (sk-picture 1 +argb_red) mf_blue (sk-picture 1 +argb_blue)
	mf_none (sk-picture 1 0) mf_four (sk-picture 2 +argb_red +argb_green +argb_blue +argb_white))
(defun mf-mean (third fourth pictures &optional at)
	(sk-lit mf_px (cat (list (list 'third third) (list 'fourth fourth) (list 'screen (ifn at '(0.0 0.0))))
		(map (# (list %0 (sk-pixmap %1))) '(frame_a frame_b frame_c frame_d) pictures))))

(assert-true "of two, those not counted left out" (sk-near? '(0.5 0.0 0.5 1.0) (mf-mean 0.0 0.0 (list mf_red mf_blue mf_four mf_four))))
(assert-true "of three" (sk-near? '(0.6667 0.0 0.3333 1.0) (mf-mean 1.0 0.0 (list mf_red mf_blue mf_red mf_blue))))
(assert-true "of four" (sk-near? '(0.75 0.0 0.25 1.0) (mf-mean 1.0 1.0 (list mf_red mf_blue mf_red mf_red))))
(assert-true "where one drew nothing the colour is the other's, and there is half as much of it"
	(sk-near? '(1.0 0.0 0.0 0.5) (mf-mean 0.0 0.0 (list mf_red mf_none mf_none mf_none))))
(assert-true "where none did there is nothing" (sk-near? '(0.0 0.0 0.0 0.0) (mf-mean 1.0 1.0 (list mf_none mf_none mf_none mf_none))))
(assert-true "each place of a frame is of that place of them, up the screen the top row" (every (lambda (at want)
		(sk-near? want (mf-mean 1.0 1.0 (list mf_four mf_four mf_four mf_four) at)))
	'((-0.5 0.5) (0.5 0.5) (-0.5 -0.5) (0.5 -0.5))
	'((1.0 0.0 0.0 1.0) (0.0 1.0 0.0 1.0) (0.0 0.0 1.0 1.0) (1.0 1.0 1.0 1.0))))
(assert-true "every GPU's language has it" (sk-langs "sky_vertex" "frames_mean"))
