(report-header "Colours: three parts of one made an argb")

(import "lib/consts/colors.inc")

(assert-eq "a colour, solid if not said" 0xffff7f00 (rgb-argb (list 1d 0.5d 0d)))
(assert-eq "how solid it is" 0x80000000 (logand 0xff000000 (rgb-argb (list 0d 0d 0d) 0.502d)))
(assert-eq "a part past its end is held there, and does not run into the next" 0xff00ff00
	(rgb-argb (list -0.5d 1.7d 0d)))
(assert-eq "nor does how solid" +argb_white (rgb-argb (list 1d 1d 1d) 3d))
