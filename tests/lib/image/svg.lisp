(report-header "SVG: what draws nothing passed over, colors, lengths, opacity and visibility, nothing thrown")

(import "gui/lisp.inc")

(defun sv-pixels (svg &optional head)
	; (sv-pixels svg [head]) -> (data offset width)
	;an SVG of the body given drawn, 40 by 40 unless head is its <svg ...>,
	;its 32 bit pixels
	(defq canvas (SVG-load (string-stream (cat (ifn head "<svg width=\q40\q height=\q40\q>") svg "</svg>")))
		stream (memory-stream) pixmap (getf canvas +canvas_pixmap 0))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(defq d (read-blk stream 1000000) w (getf pixmap +pixmap_width 0))
	(list d (- (length d) (* w (getf pixmap +pixmap_height 0) +int_size)) w))

(defun ts-colour-at (svg x y &optional head)
	; (ts-colour-at svg x y [head]) -> argb
	(bind '(d off w) (sv-pixels svg head))
	(get-uint d (+ off (* +int_size (+ (* y w) x)))))

(defq sv_box "<rect x=\q10\q y=\q10\q width=\q20\q height=\q20\q")

(defun sv-colours (&rest asks)
	; (sv-colours (svg x y) ...) -> (argb ...)
	(map (lambda ((svg x y)) (ts-colour-at svg x y)) asks))

;what draws nothing, and all that is in it
(defun sv-hidden (outer)
	(list (cat "<" outer ">" sv_box " fill=\qred\q/></" (first (split outer " ")) ">") 20 20))
(assert-list-eq "nothing in a defs, a name with a prefix or a group whose style says none is drawn, and what is after a defs is"
	(list 0 0 0 +argb_red)
	(sv-colours (sv-hidden "defs") (sv-hidden "sodipodi:namedview") (sv-hidden "g style=\qdisplay: none\q")
		(list (cat "<defs><g><rect/></g></defs>" sv_box " fill=\qred\q/>") 20 20)))

;colors: the CSS names, #, rgb() of numbers and of %, currentColor
(assert-list-eq "a name, one of mixed case, # of 3 and of 6, rgb() of numbers, of % and in capitals"
	'(0xff663399 0xffff8c00 0xff00ff00 0xff123456 0xff0a141e 0xffff0000 0xff00ff00)
	(map (# (ts-colour-at (cat sv_box " fill=\q" %0 "\q/>") 20 20))
		'("rebeccapurple" "DarkOrange" "#0f0" "#123456" "rgb(10, 20, 30)" "rgb(100%, 0%, 0%)" "RGB(0, 255, 0)")))
(assert-list-eq "currentColor, of its parent or of its own element" (list +argb_green +argb_green)
	(sv-colours (list (cat "<g color=\q#00ff00\q>" sv_box " fill=\qcurrentColor\q/></g>") 20 20)
		(list (cat sv_box " fill=\qcurrentColor\q color=\qlime\q/>") 20 20)))
(assert-list-eq "the parent's: of inherit, a fill not known, and a # that is no color" (list +argb_blue +argb_blue +argb_blue)
	(map (# (ts-colour-at (cat "<g fill=\qblue\q>" sv_box " fill=\q" %0 "\q/></g>") 20 20)) '("inherit" "not-a-color" "#qqq")))
(assert-list-eq "white space of any kind about a value, in an attribute and in a style" (list +argb_green +argb_green)
	(sv-colours (list (cat sv_box " fill=\q\n\t lime \n\q/>") 20 20) (list (cat sv_box " style=\q fill : lime ; \q/>") 20 20)))
(assert-list-eq "a style over the attribute, whichever is first: a fill, a display, a rect's width" (list +argb_green +argb_red 0)
	(sv-colours (list (cat sv_box " style=\qfill:lime\q fill=\qred\q/>") 20 20)
		(list (cat sv_box " display=\qnone\q style=\qdisplay:inline\q fill=\qred\q/>") 20 20)
		(list "<rect x=\q10\q y=\q10\q width=\q20\q height=\q20\q style=\qwidth:5\q fill=\qred\q/>" 20 20)))
;opacity, of an element and of a color, premultiplied in the pixmap
(defun sv-alpha (svg) (>> (ts-colour-at svg 20 20) 24))
(assert-list-eq "half there by its opacity, its fill's and its color's" '(:t :t :t)
	(map (# (<= 126 (sv-alpha (cat sv_box %0 "/>")) 128))
		'(" fill=\qwhite\q opacity=\q0.5\q" " fill=\qwhite\q fill-opacity=\q50%\q" " fill=\qrgba(255, 255, 255, 0.5)\q")))
(assert-list-eq "an opacity of 0 is nothing, one with a unit is none given" '(0 255)
	(map (# (sv-alpha (cat sv_box " fill=\qwhite\q opacity=\q" %0 "\q/>"))) '("0" "0.1mm")))

;visibility: hidden is not drawn, and a child of it that is visible is
(assert-list-eq "hidden is not drawn, a visible child of a hidden group is" (list 0 +argb_red)
	(sv-colours (list (cat sv_box " fill=\qred\q visibility=\qhidden\q/>") 20 20)
		(list (cat "<g visibility=\qhidden\q>" sv_box " fill=\qred\q visibility=\qvisible\q/></g>") 20 20)))

;lengths with units, and numbers with an exponent
(defun sv-right (svg)
	;the first pixel of row 20 from the right that has anything, from x 0
	(bind '(d off w) (sv-pixels svg))
	(defq x 39)
	(while (and (>= x 0) (= 0 (get-uint d (+ off (* +int_size (+ (* 20 w) x)))))) (setq x (dec x)))
	x)
(assert-list-eq "a width in mm, 96 pixels to 25.4, in pt, 96 to 72, with an exponent, and of a unit not known, the default" '(37 31 19 -1)
	(map (# (sv-right (cat "<rect x=\q0\q y=\q0\q width=\q" %0 "\q height=\q40\q fill=\qred\q/>"))) '("10mm" "24pt" "2e1" "20furlongs")))

;use: what it names drawn again, moved by its x and y, its own attributes
;over it, a symbol as a group, whether what it names is in a defs or not
(defq sv_def "<defs><rect id=\qr\q width=\q10\q height=\q10\q fill=\qred\q/></defs>")
(assert-list-eq "use of what is in a defs, moved, and after its transform" (list 0 +argb_red +argb_red)
	(sv-colours (list (cat sv_def "<use href=\q#r\q x=\q20\q y=\q20\q/>") 5 5) (list (cat sv_def "<use href=\q#r\q x=\q20\q y=\q20\q/>") 25 25)
		(list (cat sv_def "<use href=\q#r\q transform=\qtranslate(20 0)\q y=\q20\q/>") 25 25)))
(assert-list-eq "by xlink:href, of what is drawn already, so it is twice" (list +argb_blue +argb_blue)
	(map (# (ts-colour-at (cat "<rect id=\qa\q width=\q10\q height=\q10\q fill=\qblue\q/><use xlink:href=\q#a\q x=\q20\q/>") %0 5)) '(5 25)))
(assert-list-eq "its own fill given what it uses, which has none, and nothing of an id that is not there" (list +argb_green 0)
	(sv-colours (list "<defs><rect id=\qb\q width=\q10\q height=\q10\q/></defs><use href=\q#b\q fill=\qlime\q x=\q20\q y=\q20\q/>" 25 25)
		(list "<use href=\q#none\q x=\q20\q y=\q20\q/>" 25 25)))
(assert-true "of itself, an end to it" (sv-pixels "<g id=\qg\q><use href=\q#g\q x=\q1\q/></g>"))

;dashes: on and off along a line, from an offset into the pattern
(defun sv-row (svg)
	;which of the pixels 0 to 39 of row 20 have anything, a str of 1 and 0
	(bind '(d off w) (sv-pixels svg))
	(apply (const cat) (map! (# (if (= 0 (get-uint d (+ off (* +int_size (+ (* 20 w) (!)))))) "0" "1")) '() 0 40)))
(defq sv_line "<line x1=\q0\q y1=\q20.5\q x2=\q40\q y2=\q20.5\q stroke=\qred\q stroke-width=\q2\q")
(assert-list-eq "dashes: from an offset of 5 into 10 on 10 off, and an odd number said twice, 5 is 5 5"
	'("1111100000000001111111111000000000011111" "1111100000111110000011111000001111100000")
	(list (sv-row (cat sv_line " stroke-dasharray=\q10,10\q stroke-dashoffset=\q5\q/>")) (sv-row (cat sv_line " stroke-dasharray=\q5\q/>"))))
(assert-list-eq "none, and one less than 0, is the line whole" '(40 40)
	(map (# (length (filter (# (eql %0 "1")) (sv-row (cat sv_line " stroke-dasharray=\q" %0 "\q/>"))))) '("none" "5 -1")))
;a viewBox fitted to the width and height, as preserveAspectRatio says
(defun sv-fitted (par)
	;a box of 10 filling a viewBox of 10 in an svg of 40 by 20, its row 10
	(bind '(d off w) (sv-pixels "<rect width=\q10\q height=\q10\q fill=\qred\q/>"
		(cat "<svg width=\q40\q height=\q20\q viewBox=\q0 0 10 10\q" (if par (cat " preserveAspectRatio=\q" par "\q") "") ">")))
	(apply (const cat) (map! (# (if (= 0 (get-uint d (+ off (* +int_size (+ (* 10 w) (!)))))) "0" "1")) '() 0 w)))
(assert-list-eq "fitted in and in the middle, the default, at the right, and stretched"
	'("0000000000111111111111111111110000000000" "0000000000000000000011111111111111111111" "1111111111111111111111111111111111111111")
	(map (const sv-fitted) '(:nil "xMaxYMax meet" "none")))

;gradients: of the shape's box by default, or of the user's space, with
;their transform, a radial, by href, stops and their opacity, the spread
(defun sv-grad (defs fill x y)
	; (sv-grad defs fill x y) -> blue
	;the blue of a pixel of a box 10 to 30 filled so, defs before it
	(logand 0xff (ts-colour-at (cat "<defs>" defs "</defs><rect x=\q10\q y=\q10\q width=\q20\q height=\q20\q fill=\q" fill "\q/>") x y)))
(defun sv-near (want got) (<= (abs (- want got)) 8))
(defq sv_bw "<stop offset=\q0\q stop-color=\qblack\q/><stop offset=\q1\q stop-color=\qwhite\q/>")
(assert-true "a linear gradient across the box, black at its left, white at its right, grey between"
	(every (const sv-near) '(6 128 249)
		(map (# (sv-grad (cat "<linearGradient id=\qg\q>" sv_bw "</linearGradient>") "url(#g)" %0 20)) '(10 20 29))))
(assert-true "turned by its transform, down the box"
	(every (const sv-near) '(6 128 249)
		(map (# (sv-grad (cat "<linearGradient id=\qg\q gradientTransform=\qrotate(90)\q>" sv_bw "</linearGradient>") "url(#g)" 20 %0)) '(10 20 29))))
;a pixel's centre is half a pixel on: of a radial of 10 about 20 20, the
;pixel 20 is 0.07 out, 15 0.45, 25 0.55, 10 0.95
(assert-true "a radial, black at its centre to white at its edge"
	(every (const sv-near) '(18 115 141 243)
		(map (# (sv-grad (cat "<radialGradient id=\qg\q>" sv_bw "</radialGradient>") "url(#g)" %0 20)) '(20 15 25 10))))
(assert-true "its stops by href from another"
	(sv-near 128 (sv-grad (cat "<linearGradient id=\qa\q>" sv_bw "</linearGradient><linearGradient id=\qg\q href=\q#a\q/>") "url(#g)" 20 20)))
;of a line half the box, pixels 14, 15 and 19 at t 0.45, 0.55 and 0.95,
;25 at 1.55, 0.45 reflected
(assert-true "reflected past a line half the box"
	(every (const sv-near) '(115 140 243 115)
		(map (# (sv-grad (cat "<linearGradient id=\qg\q x2=\q0.5\q spreadMethod=\qreflect\q>" sv_bw "</linearGradient>") "url(#g)" %0 20)) '(14 15 19 25))))
;a radial gradient's focus, fx fy: its first color there, not at its centre
(defq sv_focal "<defs><radialGradient id=\qg\q fx=\q75%\q><stop offset=\q0\q stop-color=\q#f00\q/><stop offset=\q1\q stop-color=\q#00f\q/></radialGradient></defs><rect width=\q40\q height=\q40\q fill=\qurl(#g)\q/>")
(assert-true "its first color is at the focus, and at its centre a third of the way to its last"
	(and (< (logand (ts-colour-at sv_focal 30 20) 0xff) 16) (<= 70 (logand (ts-colour-at sv_focal 20 20) 0xff) 100)))
(assert-eq "a stop's color in its style" +argb_red
	(ts-colour-at (cat "<defs><linearGradient id=\qg\q><stop offset=\q0\q style=\qstop-color: red\q/></linearGradient></defs>" sv_box " fill=\qurl(#g)\q/>") 20 20))
(assert-true "stop-opacity and fill-opacity, half and half, a quarter"
	(<= 60 (>> (ts-colour-at "<defs><linearGradient id=\qg\q><stop offset=\q0\q stop-color=\qwhite\q stop-opacity=\q0.5\q/><stop offset=\q1\q stop-color=\qwhite\q stop-opacity=\q0.5\q/></linearGradient></defs><rect x=\q10\q y=\q10\q width=\q20\q height=\q20\q fill=\qurl(#g)\q fill-opacity=\q0.5\q/>" 20 20) 24) 68))
(assert-list-eq "one not there, or of no stops, its fallback color, and with none to fall back on, nothing" (list +argb_red +argb_green 0)
	(sv-colours (list (cat sv_box " fill=\qurl(#none) red\q/>") 20 20)
		(list (cat "<linearGradient id=\qn\q/>" sv_box " fill=\qurl(#n) lime\q/>") 20 20) (list (cat sv_box " fill=\qurl(#none)\q/>") 20 20)))
(assert-true "a stroke of a gradient"
	(sv-near 128 (logand 0xff (ts-colour-at (cat "<defs><linearGradient id=\qg\q gradientUnits=\quserSpaceOnUse\q x1=\q0\q x2=\q40\q>" sv_bw "</linearGradient></defs><line x1=\q0\q y1=\q20.5\q x2=\q40\q y2=\q20.5\q stroke=\qurl(#g)\q stroke-width=\q4\q/>") 20 20))))
;a matrix a column at a time: x' = x + 2y, y' = y + 10, so the square's
;bottom half leans right, never down by its x
(defq sv_sheared "<rect x=\q0\q y=\q0\q width=\q10\q height=\q10\q fill=\qred\q transform=\qmatrix(1,0,2,1,0,10)\q/>")
(assert-list-eq "a matrix, its c the lean of x along y, and its b not of y along x" (list +argb_red 0)
	(sv-colours (list sv_sheared 15 15) (list sv_sheared 5 25)))
(assert-list-eq "a transform's numbers with an exponent, and one not known is no change" (list +argb_red +argb_red)
	(sv-colours (list "<rect x=\q10\q y=\q10\q width=\q10\q height=\q10\q fill=\qred\q transform=\qtranslate(1e1 0)\q/>" 25 15)
		(list (cat sv_box " fill=\qred\q transform=\qwobble(3)\q/>") 20 20)))
;clip-path: a clipPath's shapes the only place what it clips is drawn,
;in the user space of what it clips
(defq sv_disc "<defs><clipPath id=\qc\q><circle cx=\q20\q cy=\q20\q r=\q10\q/></clipPath></defs>")
(defq sv_clipped " fill=\qred\q clip-path=\qurl(#c)\q")
(assert-list-eq "a rect kept to a circle, drawn in it and not in the box's corner" (list +argb_red 0)
	(sv-colours (list (cat sv_disc sv_box sv_clipped "/>") 20 20) (list (cat sv_disc sv_box sv_clipped "/>") 11 11)))
(assert-list-eq "a group's clip is of all in it, and not of what is after it" (list 0 +argb_red)
	(sv-colours (list (cat sv_disc "<g clip-path=\qurl(#c)\q>" sv_box " fill=\qred\q/></g>") 11 11)
		(list (cat sv_disc "<g clip-path=\qurl(#c)\q/>" sv_box " fill=\qred\q/>") 11 11)))
(assert-list-eq "the clip moved by the transform of what it clips, one for two, each in its own space" (list +argb_red 0)
	(sv-colours (list (cat sv_disc sv_box sv_clipped " transform=\qtranslate(5 5)\q/>") 30 30)
		(list (cat sv_disc sv_box sv_clipped "/>" "<rect x=\q0\q y=\q0\q width=\q10\q height=\q10\q" sv_clipped " transform=\qtranslate(10 10)\q/>") 11 11)))
(defq sv_two "<defs><clipPath id=\qc\q><rect x=\q0\q y=\q0\q width=\q20\q height=\q40\q/></clipPath><clipPath id=\qd\q><rect x=\q0\q y=\q0\q width=\q40\q height=\q20\q/></clipPath></defs>")
(assert-list-eq "a clip in a clip, where both are, and not where only the inner is, or the outer" (list +argb_red 0 0)
	(map (lambda ((x y)) (ts-colour-at (cat sv_two "<g clip-path=\qurl(#c)\q>" sv_box " fill=\qred\q clip-path=\qurl(#d)\q/></g>") x y)) '((15 15) (25 15) (15 25))))
(defq sv_ring "<defs><clipPath id=\qc\q><path clip-rule=\qevenodd\q d=\qM0 0H40V40H0z M15 15H25V25H15z\q/></clipPath></defs>")
(assert-list-eq "clip-rule evenodd, a hole, and round it drawn" (list 0 +argb_red)
	(map (# (ts-colour-at (cat sv_ring sv_box sv_clipped "/>") %0 %0)) '(20 12)))
(assert-list-eq "a clipPath's shapes by a use, and its own fill is not drawn" (list +argb_red 0)
	(sv-colours (list (cat sv_two "<defs><clipPath id=\qe\q><use href=\q#c\q/></clipPath></defs>" sv_box " fill=\qred\q clip-path=\qurl(#e)\q/>") 15 25)
		(list "<defs><clipPath id=\qc\q><rect x=\q0\q y=\q0\q width=\q40\q height=\q40\q fill=\qred\q/></clipPath></defs>" 20 20)))
(assert-list-eq "a gradient kept to a clip" '(255 0)
	(map (# (>> (ts-colour-at (cat "<defs><linearGradient id=\qg\q>" sv_bw "</linearGradient></defs>"
		sv_disc sv_box " fill=\qurl(#g)\q clip-path=\qurl(#c)\q/>") %0 %0) 24)) '(20 11)))
(assert-list-eq "a clip-path to nothing is no clip, one of itself is drawn, nothing thrown" (list +argb_red +argb_red)
	(sv-colours (list (cat sv_box sv_clipped "/>") 11 11)
		(list (cat "<defs><clipPath id=\qc\q clip-path=\qurl(#c)\q><rect x=\q0\q y=\q0\q width=\q40\q height=\q40\q/></clipPath></defs>" sv_box sv_clipped "/>") 20 20)))
;filter: a feGaussianBlur, its deviation in the user space of what it is on
(defq sv_blur "<defs><filter id=\qf\q><feGaussianBlur stdDeviation=\q2\q/></filter></defs>")
(defun sv-alpha-at (svg x y) (>> (ts-colour-at svg x y) 24))
(assert-list-eq "a blurred box is its colour in its middle, about half there at its edge, and some outside it" '(0xffff0000 :t :t)
	(progn (defq sv_soft (cat sv_blur sv_box " fill=\qred\q filter=\qurl(#f)\q/>"))
		(list (ts-colour-at sv_soft 20 20) (<= 96 (sv-alpha-at sv_soft 10 20) 160) (< 0 (sv-alpha-at sv_soft 7 20) 64))))
(assert-true "a deviation by the scale of what it is on, twice as wide"
	(> (sv-alpha-at (cat sv_blur "<rect x=\q5\q y=\q5\q width=\q10\q height=\q10\q fill=\qred\q filter=\qurl(#f)\q transform=\qscale(2)\q/>") 6 20)
		(sv-alpha-at sv_soft 6 20)))
(assert-list-eq "in a style, and a group's on what is in it" '(:t :t)
	(map (# (< 0 (sv-alpha-at %0 7 20) 64)) (list (cat sv_blur sv_box " style=\qfill:red;filter:url(#f)\q/>")
		(cat sv_blur "<g filter=\qurl(#f)\q>" sv_box " fill=\qred\q/></g>"))))
(assert-list-eq "one kept to a clip, and no blur of a filter to nothing, or of one with none" '(0 0 0)
	(list (sv-alpha-at (cat sv_blur sv_two sv_box " fill=\qred\q filter=\qurl(#f)\q clip-path=\qurl(#c)\q/>") 25 20)
		(sv-alpha-at (cat sv_box " fill=\qred\q filter=\qurl(#none)\q/>") 7 20)
		(sv-alpha-at (cat "<defs><filter id=\qf\q><feOffset dx=\q1\q/></filter></defs>" sv_box " fill=\qred\q filter=\qurl(#f)\q/>") 7 20)))

;what took a node down, or threw, found by resvg's tests, 2026-11-23: each
;drawn, the rest of the picture with it
(defq sv_red (cat sv_box " fill=\qred\q/>"))
(assert-list-eq "a circle or an ellipse of a radius less than 0, and a rect of no height or a width less than 0, draw nothing, the rest is drawn"
	(list 0 +argb_red 0 0 0)
	(cat (map (# (ts-colour-at (cat sv_red "<circle cx=\q5\q cy=\q5\q r=\q-4\q fill=\qblue\q/>") %0 %0)) '(4 20))
		(map (# (ts-colour-at %0 4 4)) (list "<ellipse cx=\q5\q cy=\q5\q rx=\q-4\q ry=\q3\q/>"
			"<rect width=\q10\q/>" "<rect width=\q-10\q height=\q10\q/>"))))
(assert-list-eq "an svg with a viewBox and no height is the size of the viewBox" '(10 20)
	(. (SVG-load (string-stream "<svg width=\q40\q viewBox=\q0 0 10 20\q></svg>")) :pref_size))
(assert-true "an svg of a size less than 0, the default size"
	(SVG-load (string-stream "<svg width=\q-50\q height=\q-100\q><rect width=\q10\q height=\q10\q/></svg>")))
(assert-list-eq "a polygon of an odd number of numbers, the last left out, a path that can not be read, the rest drawn, and what is in a shape is not"
	(list +argb_green +argb_red +argb_green)
	(sv-colours (list "<polygon points=\q0 0 40 0 0 40 99\q fill=\qlime\q/>" 5 5)
		(list (cat "<path d=\qM 0 0 L 40 0 L\q fill=\qblue\q/><path d=\qA 5 5 0 0 1 50 50\q/>" sv_red) 20 20)
		(list (cat sv_box " fill=\qlime\q><rect width=\q40\q height=\q40\q fill=\qred\q/></rect>") 20 20)))
(assert-true "of the user's space, x2 100% of the viewport by default"
	(every (const sv-near) '(67 188)
		(map (# (sv-grad (cat "<linearGradient id=\qg\q gradientUnits=\quserSpaceOnUse\q>" sv_bw "</linearGradient>") "url(#g)" %0 20)) '(10 29))))

;an svg in another: a viewport of its own, its viewBox fitted in it, what
;is in it kept to it unless overflow is visible
(defun sv-along (svg &rest ats) (map (# (ts-colour-at svg %0 %0)) ats))
(assert-list-eq "a nested svg, its viewBox of 10 fitted to its 20 at 10 10" (list 0 +argb_green +argb_green 0)
	(sv-along "<svg x=\q10\q y=\q10\q width=\q20\q height=\q20\q viewBox=\q0 0 10 10\q><rect width=\q10\q height=\q10\q fill=\qlime\q/></svg>" 5 15 29 35))
(assert-list-eq "what is in it kept to it, unless its overflow is visible, and the clip it was in back after it" (list +argb_green 0 +argb_green +argb_blue)
	(cat (sv-along "<svg x=\q10\q y=\q10\q width=\q10\q height=\q10\q><rect width=\q40\q height=\q40\q fill=\qlime\q/></svg>" 15 25)
		(sv-along "<svg x=\q10\q y=\q10\q width=\q10\q height=\q10\q overflow=\qvisible\q><rect width=\q40\q height=\q40\q fill=\qlime\q/></svg><rect x=\q34\q y=\q34\q width=\q6\q height=\q6\q fill=\qblue\q/>" 25 37)))
(assert-list-eq "a symbol by a use, the use's size its viewport" (list 0 +argb_green 0)
	(sv-along "<symbol id=\qs\q viewBox=\q0 0 10 10\q><rect width=\q10\q height=\q10\q fill=\qlime\q/></symbol><use href=\q#s\q x=\q10\q y=\q10\q width=\q20\q height=\q20\q/>" 5 25 35))

;a switch: the first child that may be drawn, and one not shown is chosen
(assert-list-eq "a switch draws the first that passes, one of English does, and a first not shown is chosen" (list +argb_green +argb_green 0)
	(map (# (ts-colour-at (cat "<switch>" %0 "<rect width=\q40\q height=\q40\q fill=\qred\q/></switch>") 20 20))
		'("<rect systemLanguage=\qru\q width=\q40\q height=\q40\q fill=\qred\q/><rect width=\q40\q height=\q40\q fill=\qlime\q/>"
			"<rect systemLanguage=\qru, en-GB\q width=\q40\q height=\q40\q fill=\qlime\q/>"
			"<rect display=\qnone\q width=\q40\q height=\q40\q fill=\qred\q/>")))

;a use of what is open, or of a use being drawn, is not drawn
(assert-eq "a use round to itself through another, drawn the once" 0xff00ff00
	(ts-colour-at (cat "<g id=\qa\q><rect width=\q40\q height=\q40\q fill=\qlime\q/><use href=\q#b\q/></g>"
		"<g id=\qb\q><use href=\q#a\q/></g>") 20 20))

;text, 2026-11-23: of its size, as much as a browser draws it, where its
;glyphs were twice that; runs one after another, a chunk placed by its
;anchor whole; faces of the .ctf fonts there are
(defq sv_head "<svg width=\q200\q height=\q200\q>")
(defun sv-ink (svg &optional head)
	; (sv-ink svg [head]) -> (x y x1 y1) | :nil
	;the box of what is drawn more than half covered
	(bind '(d off w) (sv-pixels svg (ifn head sv_head)))
	(defq x0 w y0 w x1 -1 y1 -1 i 0 n (/ (- (length d) off) +int_size))
	(while (< i n)
		(when (> (get-uint d (+ off (* i +int_size))) 0x80ffffff)
			(defq x (% i w) y (/ i w))
			(setq x0 (min x0 x) y0 (min y0 y) x1 (max x1 x) y1 (max y1 y)))
		(++ i))
	(if (>= x1 0) (list x0 y0 x1 y1)))
(defun sv-close (a b most) (<= (abs (- a b)) most))
(defun sv-text (body &optional attrs)
	(cat "<text x=\q20\q y=\q150\q font-size=\q100\q " (ifn attrs "") ">" body "</text>"))
(bind '(& hy & hy1) (sv-ink (sv-text "H")))
(bind '(& sy & sy1) (sv-ink "<text x=\q0.2\q y=\q1.5\q font-size=\q1\q>H</text>"
	"<svg width=\q200\q height=\q200\q viewBox=\q0 0 2 2\q>"))
(assert-list-eq "an H of size 100 is 71 tall, its cap height, and of size 1 in a viewBox of 2 drawn at 200, the same" '(:t :t)
	(list (sv-close (- hy1 hy) 71 2) (sv-close (- sy1 sy) 71 2)))
(defun ts-same (a b &optional most)
	;the same within a pixel for each place runs meet, a run's width a
	;whole number of the font's pixels
	(every (# (sv-close %0 %1 (ifn most 1))) a b))
(assert-true "a tspan goes on from where the run before it ends, within a pixel"
	(ts-same (sv-ink "<text x=\q10\q y=\q150\q font-size=\q40\q>Hello</text>")
		(sv-ink "<text x=\q10\q y=\q150\q font-size=\q40\q>He<tspan>llo</tspan></text>")))
(bind '(mx & mx1 &ignore) (sv-ink "<text x=\q100\q y=\q150\q font-size=\q40\q text-anchor=\qmiddle\q>He<tspan>llo</tspan></text>"))
(assert-true "a chunk of runs placed by its anchor whole" (sv-close (+ mx mx1) 200 4))
(assert-true "a space between runs is kept, once, and as it is where xml:space is preserve"
	(and (ts-same (sv-ink "<text x=\q10\q y=\q150\q font-size=\q20\q>Hello wide world</text>")
			(sv-ink "<text x=\q10\q y=\q150\q font-size=\q20\q>Hello <tspan> wide </tspan> world</text>") 2)
		(> (third (sv-ink "<text x=\q10\q y=\q150\q font-size=\q20\q xml:space=\qpreserve\q>A     B</text>"))
			(third (sv-ink "<text x=\q10\q y=\q150\q font-size=\q20\q>A     B</text>")))))
(bind '(tx & & ty1) (sv-ink "<text x=\q10\q y=\q100\q font-size=\q40\q><tspan x=\q100\q y=\q180\q>H</tspan></text>"))
(assert-true "a tspan's own x and y begin a chunk there, after the font's gap"
	(and (<= 100 tx 106) (= (inc ty1) 180)))
(bind '(& & lx1 ly1) (sv-ink "<text x=\q20 120\q y=\q150\q font-size=\q40\q>HH</text>"))
(assert-true "a list of x, one for each character, and a dy of a list moves the second down" (and (>= lx1 140)
	(= 30 (- (elem-get (sv-ink "<text x=\q20 120\q y=\q150\q dy=\q0 30\q font-size=\q40\q>HH</text>") 3) ly1))))
(bind '(sv_plain sv_italic sv_bold sv_700) (map (# (str (sv-pixels (sv-text "H" %0) sv_head))) '("" "font-style=\qitalic\q" "font-weight=\qbold\q" "font-weight=\q700\q")))
(assert-list-eq "italic and bold are faces of their own, and a weight of 700 is bold" '(:t :t :t)
	(list (nql sv_plain sv_italic) (nql sv_plain sv_bold) (eql sv_bold sv_700)))
(assert-true "a mono family is Hack, its i as wide as its m"
	(> (third (sv-ink (sv-text "iiii" "font-family=\qmonospace\q font-size=\q20\q")))
		(third (sv-ink (sv-text "iiii" "font-family=\qsans-serif\q font-size=\q20\q")))))
(assert-list-eq "a font-size of 2em, of 200% and of xx-large, 32" '(:t :t :t)
	(map (lambda ((size tall))
			(bind '(& y & y1) (sv-ink (cat "<g font-size=\q50\q><text x=\q20\q y=\q150\q font-size=\q" size "\q>H</text></g>")))
			(sv-close (- y1 y) tall 2))
		'(("2em" 71) ("200%" 71) ("xx-large" 23))))
(assert-eq "a text in a text is not drawn" :nil (sv-ink "<text x=\q10\q y=\q150\q><text>H</text></text>"))
(bind '(& cy & cy1) (sv-ink (sv-text "H" "dominant-baseline=\qcentral\q")))
(assert-true "a central baseline lowers it" (> cy (+ hy 20)))

;decorations, of the element that names them, and letter and word spacing
(defun sv-deco (deco &optional inner)
	(sv-ink (cat "<text x=\q20\q y=\q100\q font-size=\q40\q " deco ">H" (ifn inner "") "</text>")))
(assert-true "an underline is below the baseline, an overline just over the H, whose top is at 71"
	(and (> (elem-get (sv-deco "text-decoration=\qunderline\q") 3) 102) (<= 65 (second (sv-deco "text-decoration=\qoverline\q")) 69)))
(defun sv-gaps (svg y)
	; (sv-gaps svg y) -> (x ...)
	;the empty pixels of row y between its first and last that are not
	(bind '(d off w) (sv-pixels svg sv_head))
	(defq row (map! (# (>> (get-uint d (+ off (* +int_size (+ (* y w) (!))))) 24)) '() 0 w)
		inked (filter (# (> (elem-get row %0) 0)) (map! (const !) '() 0 w)))
	(filter (# (= (elem-get row %0) 0)) (map! (const !) '() (first inked) (last inked))))
(defq sv_gaps (sv-gaps "<text x=\q20\q y=\q100\q font-size=\q40\q>HH</text>" 90))
(assert-true "two H's have a gap between them, and a line-through fills it" (and (nempty? sv_gaps)
	(every (# (= (ts-colour-at "<text x=\q20\q y=\q100\q font-size=\q40\q text-decoration=\qline-through\q>HH</text>" %0 90 sv_head) +argb_black)) sv_gaps)))
(assert-eq "an underline of a group is of the group's paint and size, under a tspan of its own" 0xff00ff00
	(ts-colour-at "<g text-decoration=\qunderline\q fill=\qlime\q font-size=\q40\q><text x=\q20\q y=\q100\q><tspan fill=\qred\q>HH</tspan></text></g>" 40 104 sv_head))
(defq sv_hhhh (sv-ink "<text x=\q20\q y=\q100\q font-size=\q20\q>HHHH</text>"))
(assert-list-eq "letter-spacing of 10 widens four letters by 30, word-spacing of 20 widens a space by 20" '(:t :t)
	(list (sv-close (- (third (sv-ink "<text x=\q20\q y=\q100\q font-size=\q20\q letter-spacing=\q10\q>HHHH</text>")) (third sv_hhhh)) 30 4)
		(sv-close (- (third (sv-ink "<text x=\q20\q y=\q100\q font-size=\q20\q word-spacing=\q20\q>H H</text>"))
			(third (sv-ink "<text x=\q20\q y=\q100\q font-size=\q20\q>H H</text>"))) 20 2)))

;rotate, a character turned about its place, the last angle going on
(bind '(lx ly lx1 ly1) (sv-ink "<text x=\q60\q y=\q100\q font-size=\q60\q>l</text>"))
(bind '(rx ry rx1 ry1) (sv-ink "<text x=\q60\q y=\q100\q font-size=\q60\q rotate=\q90\q>l</text>"))
(assert-true "an l is tall, turned by 90 it lies on its side, its top to the right of its place, along the baseline"
	(and (> (- ly1 ly) (* 4 (- lx1 lx))) (> (- rx1 rx) (* 4 (- ry1 ry))) (>= rx 60) (> rx1 100) (> ry 100)))
(defun sv-turned (by text) (sv-ink (cat "<text x=\q20\q y=\q100\q font-size=\q40\q" by ">" text "</text>")))
(assert-list-eq "the last angle goes on, all three turned as each one is, and a rotate with a unit is none"
	(list (sv-turned " rotate=\q90 90 90\q" "lll") (sv-turned "" "Text")) (list (sv-turned " rotate=\q90\q" "lll") (sv-turned " rotate=\q5mm\q" "Text")))

;textPath: each character's middle at its distance along the path, its
;baseline on it and turned to it, off either end not drawn
(defun sv-tp (d text &optional attrs)
	(sv-ink (cat "<defs><path id=\qp\q d=\q" d "\q/></defs><text font-size=\q40\q><textPath href=\q#p\q "
		(ifn attrs "") ">" text "</textPath></text>")))
(assert-true "along a level path as it would be on that baseline, within a pixel for each letter"
	(ts-same (sv-tp "M 20 100 L 190 100" "HHH") (sv-ink "<text x=\q20\q y=\q100\q font-size=\q40\q>HHH</text>") 3))
(bind '(vx vy vx1 vy1) (sv-tp "M 100 20 L 100 190" "HHH"))
(bind '(cx & cx1 &ignore) (sv-tp "M 20 100 L 180 100" "HHH" "startOffset=\q50%\q text-anchor=\qmiddle\q"))
(assert-true "down a path the letters go down it, on their sides, and a startOffset of 50% and an anchor of middle centre them"
	(and (> (- vy1 vy) (* 2 (- vx1 vx))) (sv-close (+ cx cx1) 200 4)))
(assert-true "a letter whose middle is past the end is not drawn: two H's of six on 40"
	(<= 65 (third (sv-tp "M 20 100 L 60 100" "HHHHHH")) 76))
;baseline-shift, of a tspan, up by its length, sub and super by the font's
(bind '(& sv_at &ignore) (sv-ink "<text x=\q20\q y=\q100\q font-size=\q40\q>H</text>"))
(defq sv_shifts (map (# (second (sv-ink (cat "<text x=\q20\q y=\q100\q font-size=\q40\q" %0 "H</tspan></text>"))))
	'("><tspan baseline-shift=\qsuper\q>" "><tspan baseline-shift=\qsub\q>" "><tspan baseline-shift=\q10\q>" " baseline-shift=\qsuper\q><tspan>")))
(assert-list-eq "a super raises it by 0.48 of its size, a sub lowers it by 0.14, a length raises it by that, and on a text it is nothing" '(:t :t :t :t)
	(map (# (sv-close (- sv_at %0) %1 (if (= %1 0) 0 1))) sv_shifts '(19 -6 10 0)))

;textArea, SVG Tiny's: words in lines no wider than it, a tbreak a line,
;placed across and down, what is below its height not drawn
(defun sv-ta (attrs text)
	(sv-ink (cat "<textArea x=\q20\q y=\q20\q font-size=\q20\q " attrs ">" text "</textArea>")))
(defq sv_words "one two three four five six seven eight nine ten")
(bind '(wx wy wx1 wy1) (sv-ta "width=\q100\q" sv_words))
(bind '(& oy & oy1) (sv-ta "" sv_words))
(bind '(& by & by1) (sv-ta "width=\q160\q" "one<tbreak/>two"))
(assert-true "it wraps, no wider than its width, in lines, of no width it is one, and a tbreak begins one"
	(and (<= wx1 120) (> (- wy1 wy) 60) (< (- oy1 oy) 30) (> (- by1 by) 30)))
(assert-true "text-align end is against its right, display-align after against its foot, and what is below its height is not drawn"
	(and (sv-close (third (sv-ta "width=\q160\q text-align=\qend\q" "end")) 180 2)
		(sv-close (elem-get (sv-ta "width=\q160\q height=\q100\q display-align=\qafter\q" "foot") 3) 115 6)
		(<= (elem-get (sv-ta "width=\q100\q height=\q50\q" sv_words) 3) 70)))
(assert-true "a word in two elements with no space between is one word"
	(ts-same (sv-ta "width=\q160\q" "abc") (sv-ta "width=\q160\q" "ab<tspan>c</tspan>") 2))

;the SVGs of the Images app, those of the odd paths
(assert-list-eq "a picture of gradients and one of text are drawn" '(:t :t)
	(map (# (if (SVG-load (file-stream (cat "media/images/" %0 ".svg"))) :t)) '("gradients" "text")))
