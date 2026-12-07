;the colours of Telemetry's pictures, and its charts, each a Chart of
;lib/motion/chart.inc alone in a scene of its size: a line a candidate,
;eased to its new shape as each value comes, every line eased together
;as the range of them all changes

(import "lib/nn/view.inc")
(import "lib/motion/chart.inc")

;the colours: the back, the frame, the words, the zero line; each
;candidate's line by its number
(defq +chart_back 0xff12161c +chart_grid 0xff4a5464 +chart_text 0xffc8d0dc +chart_zero 0xff8a94a4
	;the colours of a run that says none, its candidates' cars'
	+chart_colours ''(0xffffb040 0xff40c060 0xff60a0ff 0xffff6464 0xffc878ff 0xff40d0d0 0xfff0e060 0xffff80b0)
	;how bright a colour must look, of 255000, to be read as a line or
	;words on the dark back, and how dark and grey one is to be black;
	;what black is drawn as, a line or words, and the rim round it as a
	;shape, Drive's; a dropped one's alpha
	+colour_legible 120000 +colour_black 70000 +colour_grey 40
	+colour_light 0xffc8d0dc +colour_rim 0xfff4f4f4 +colour_faded 0x90000000)

(defun colour-bright (argb)
	; (colour-bright argb) -> num
	;how bright a colour looks, 0 to 255000
	(+ (* 299 (logand (>> argb 16) 0xff)) (* 587 (logand (>> argb 8) 0xff)) (* 114 (logand argb 0xff))))

(defun colour-black? (argb)
	; (colour-black? argb) -> :t | :nil
	;black, or near it: dark, and as grey as can be, no hue to keep
	(defq r (logand (>> argb 16) 0xff) g (logand (>> argb 8) 0xff) b (logand argb 0xff))
	(and (< (colour-bright argb) +colour_black) (< (- (max r g b) (min r g b)) +colour_grey)))

(defun colour-line (argb)
	; (colour-line argb) -> argb
	;a car's colour as a line or words on the dark back: black light grey,
	;any other too dark lifted toward white, its hue kept, till it reads
	(cond
		((colour-black? argb) +colour_light)
		(:t (while (< (colour-bright argb) +colour_legible)
				(defq out 0xff000000)
				(each (lambda (shift)
						(defq c (logand (>> argb shift) 0xff))
						(setq out (logior out (<< (+ c (/ (- 255 c) 8)) shift))))
					'(16 8 0))
				(setq argb out))
			argb)))

(defun colour-faded (argb)
	; (colour-faded argb) -> argb
	;a car's colour as the line or words of one dropped: the same, fainter
	(logior (logand (colour-line argb) 0xffffff) +colour_faded))

(defun chart-colour (id)
	; (chart-colour id) -> argb
	;a colour for a candidate of a run that says none
	(elem-get +chart_colours (% id (length +chart_colours))))

(defun stage-draw (stage canvas dt force)
	; (stage-draw stage canvas dt force) -> :t | :nil
	;a scene gone on by dt and drawn, if force or anything of it is still
	;moving: :t if it drew
	(when (or force (some (# (nempty? (get :fig_comps %0))) (rostrum-walk stage)))
		(. stage :tick dt)
		;cleared to clear, the back's lines seen behind
		(. canvas :fill 0)
		(. stage :draw canvas)
		:t))

(defun chart-words (fig text)
	; (chart-words fig text)
	;a figure of words made to say other words
	(. fig :set_outline (outline-text text +nn_view_font 12)))

(defun chart-draw (chart canvas dt)
	; (chart-draw chart canvas dt) -> :t | :nil
	;a chart, lib/motion/chart.inc, gone on by dt and drawn if anything is
	;new or still easing: :t if it drew
	(. chart :draw canvas dt))
