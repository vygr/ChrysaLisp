(report-header "Colours: three parts of one made an argb")

(import "lib/consts/colors.inc")
(import "lib/consts/numbers.inc")

(assert-eq "a colour, solid if not said" 0xffff7f00 (rgb-argb (list +double_1 +double_1/2 +double_0)))
(assert-eq "how solid it is" 0x80000000 (logand 0xff000000 (rgb-argb (list +double_0 +double_0 +double_0) (const (n2d 0.502)))))
(assert-eq "a part past its end is held there, and does not run into the next" 0xff00ff00
	(rgb-argb (list +double_-1/2 (const (n2d 1.7)) +double_0)))
(assert-eq "nor does how solid" +argb_white (rgb-argb (list +double_1 +double_1 +double_1) +double_3))
