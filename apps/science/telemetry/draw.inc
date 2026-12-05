;the charts of Telemetry, each a scene of lib/motion: a line a candidate,
;eased to its new shape as each value comes, every line eased together
;when the range of them all grows; a step's races dots as they land

(import "lib/nn/view.inc")

;the colours: the back, the frame, the words, the zero line; each
;candidate's line by its number; how far in the plot is from the edges,
;the left the room for its numbers; how long a line takes to ease
(defq +chart_back 0xff12161c +chart_grid 0xff4a5464 +chart_text 0xffc8d0dc +chart_zero 0xff8a94a4
	;the colours of a run that says none, its candidates' cars'
	+chart_colours ''(0xffffb040 0xff40c060 0xff60a0ff 0xffff6464 0xffc878ff 0xff40d0d0 0xfff0e060 0xffff80b0)
	;how bright a colour must look, of 255000, to be read as a line or
	;words on the dark back, and how dark and grey one is to be black;
	;what black is drawn as, a line or words, and the rim round it as a
	;shape, Drive's; a dropped one's alpha
	+colour_legible 120000 +colour_black 70000 +colour_grey 40
	+colour_light 0xffc8d0dc +colour_rim 0xfff4f4f4 +colour_faded 0x90000000
	+chart_left 58 +chart_right 14 +chart_top 30 +chart_foot 26 +chart_ease 0.4
	;how much room past the lines' range, how many steps are marked along
	;the bottom at most, and an outlier's mark at the edge
	+chart_room 0.08 +chart_ticks 6 +chart_edge 1.0
	;a dot of a race: its half size, how long it takes to come in, how
	;bright once in, and how far apart the candidates' dots of a step are
	+dot_half 1.5 +dot_ease 0.3 +dot_alpha 0xa0000000 +dot_apart 2.0
	;the keys of a candidate's dots past its id, those in and those coming
	+dot_olds 100000 +dot_news 200000)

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

(defun chart-make (width height title &optional invert fmt)
	; (chart-make width height title [invert fmt]) -> chart
	;a chart, (stage width height top bottom right zero lines dirty invert
	;fmt ticks): its words of the range figures, the zero line a figure,
	;the lines by id; invert the lower values at the top, fmt a value as
	;words; the words of the places marked along the bottom
	(defq stage (Rostrum width height))
	;no back of its own: the ruled lines of the back behind it seen
	(defq frame (Figure))
	(. frame :set_outline (list (list :t (path (n2q +chart_left) (n2q +chart_top)
		(n2q (- width +chart_right)) (n2q +chart_top) (n2q (- width +chart_right)) (n2q (- height +chart_foot))
		(n2q +chart_left) (n2q (- height +chart_foot))))))
	(def frame :fig_stroke +chart_grid)
	(. frame :set_width 1.0)
	(. stage :add_node frame)
	(defq zero (Figure))
	(def zero :fig_stroke 0)
	(. zero :set_width 1.0)
	(. stage :add_node zero)
	(nn-view-words stage title 10 18 8 +chart_text)
	(list stage width height
		(nn-view-words stage "" 4 (+ +chart_top 8) 6 +chart_text)
		(nn-view-words stage "" 4 (- height +chart_foot) 6 +chart_text)
		(nn-view-words stage "" 4 (- height 8) 6 +chart_text)
		zero (Fmap 11) :t invert (ifn fmt (const str))
		(map! (lambda () (nn-view-words stage "" 0 (- height 8) 6 +chart_text)) '() 0 +chart_ticks)))

(defun chart-words (fig text)
	; (chart-words fig text)
	;a figure of words made to say other words
	(. fig :set_outline (outline-text text +nn_view_font 12)))

(defun chart-ease (fig outline)
	; (chart-ease fig outline)
	;a figure eased to a new outline, from where it is now, what it was
	;going to let go of
	(def fig :fig_comps (list))
	(. fig :add (Tween :fig_outline outline +chart_ease (const ease-out))))

(defun chart-key (fig key)
	; (chart-key fig key) -> :t | :nil
	;whether a figure is to change, its key not what it was; the key kept
	(unless (eql (get :chart_key fig) key)
		(def fig :chart_key key)
		:t))

(defun chart-figure (stage lines key)
	; (chart-figure stage lines key) -> figure
	;the figure of a key, a number, made the first time
	(unless (defq fig (. lines :find key))
		(setq fig (Figure))
		(. fig :set_width 3.0)
		(. stage :add_node fig)
		(. lines :insert key fig))
	fig)

(defun chart-dots (fig at scores ya yb lo hi span colour fade)
	; (chart-dots fig at scores ya yb lo hi span colour fade)
	;a figure of dots, each a score at the place at, from ya at lo to yb at
	;lo and span, in the colour, eased in from none if fade; one out of lo
	;to hi a flat mark on the edge
	(defq out (list))
	(each (lambda (v)
			(defq y (+ ya (* (/ (n2q (- (max lo (min hi v)) lo)) span) (- yb ya)))
				edge (or (< v lo) (> v hi)))
			;one out of the range a flat mark on its edge
			(defq hy (if edge +chart_edge +dot_half))
			(push out (list :t (path (- at +dot_half) (- y hy) (+ at +dot_half) (- y hy)
				(+ at +dot_half) (+ y hy) (- at +dot_half) (+ y hy)))))
		scores)
	(. fig :set_outline out)
	(def fig :fig_stroke 0 :fig_comps (list))
	(defq to (logior (logand (colour-line colour) 0xffffff) +dot_alpha))
	(cond
		(fade (def fig :fig_fill (logand colour 0xffffff))
			(. fig :add (Tween :fig_fill to +dot_ease)))
		((def fig :fig_fill to))))

(defun chart-set (chart series xs xbase xname)
	; (chart-set chart series xs xbase xname)
	;the lines of a chart, series each (id colour points dim dots), points
	;((x v) ...), so many places along of xs, all of them scaled to the
	;range of the lines, and a little more, each eased to its new shape, a
	;line of one point a dot; dots :nil or (x olds news), scores at place
	;x, those new eased in, those out of the range a mark at its edge; the
	;places along marked as xbase and on, the last xname too
	(bind '(stage width height top_fig bot_fig right_fig zero lines & invert fmt ticks) chart)
	(elem-set chart 8 :t)
	(defq lo :nil hi :nil)
	(each (lambda ((& & points &ignore))
			(each (# (setq lo (if lo (min lo %0) %0) hi (if hi (max hi %0) %0))) (map (const second) points)))
		series)
	;no lines yet, the range of the dots
	(unless lo
		(each (lambda ((& & & & dots))
				(if dots (each (# (setq lo (if lo (min lo %0) %0) hi (if hi (max hi %0) %0))) (cat (second dots) (third dots)))))
			series))
	(unless lo (setq lo 0 hi 1))
	(if (= lo hi) (setq lo (dec lo) hi (inc hi)))
	(defq room (max 1 (n2i (* (n2q (- hi lo)) +chart_room))) lo (- lo room) hi (+ hi room))
	(defq x0 (n2q +chart_left) x1 (n2q (- width +chart_right)) y0 (n2q (+ +chart_top 6)) y1 (n2q (- height +chart_foot 4))
		span (n2q (- hi lo)) along (/ (- x1 x0) (n2q (max 1 (dec xs))))
		;where lo is and where hi is, up the chart or down it
		ya (if invert y0 y1) yb (if invert y1 y0))
	(chart-words top_fig (fmt (if invert lo hi)))
	(chart-words bot_fig (fmt (if invert hi lo)))
	(chart-words right_fig xname)
	;the places along marked, evenly, the last the last
	(defq every (max 1 (/ (+ (dec xs) (- +chart_ticks 2)) (dec +chart_ticks))))
	(each (lambda (fig)
			(defq x (* (!) every))
			(cond
				((< x xs)
					(chart-words fig (str (+ xbase x)))
					(def fig :fig_x (- (+ x0 (* (n2q x) along)) 6.0) :fig_local :nil))
				((chart-words fig ""))))
		ticks)
	;the zero line, if zero is in the range
	(cond
		((<= lo 0 hi)
			(defq zy (+ ya (* (/ (n2q (- 0 lo)) span) (- yb ya))))
			(. zero :set_outline (list (list :nil (path x0 zy x1 zy))))
			(def zero :fig_stroke +chart_zero))
		((def zero :fig_stroke 0)))
	(each (lambda ((id colour points dim dots))
			;the races' dots, a little apart for each candidate, the new
			;eased in, under the line
			(when dots
				(bind '(x olds news) dots)
				(defq at (+ x0 (* (n2q x) along) (* (n2q (- (% id 8) 4)) +dot_apart)))
				(if (chart-key (defq old_fig (chart-figure stage lines (+ id +dot_olds))) (str (list x lo hi xs olds)))
					(chart-dots old_fig at olds ya yb lo hi span colour :nil))
				(if (chart-key (defq new_fig (chart-figure stage lines (+ id +dot_news))) (str (list x lo hi xs news)))
					(chart-dots new_fig at news ya yb lo hi span colour :t)))
			(defq fig (chart-figure stage lines id))
			(def fig :fig_stroke (if dim (colour-faded colour) (colour-line colour)))
			;eased again only if its shape is to change
			(when (and (nempty? points) (chart-key fig (str (list lo hi xs points))))
				(defq p (path))
				(each (lambda ((x v))
						(push p (+ x0 (* (n2q x) along)) (+ ya (* (/ (n2q (- v lo)) span) (- yb ya)))))
					points)
				;a dot of one place
				(if (= (length points) 1) (push p (+ (first p) 2.0) (second p)))
				(chart-ease fig (list (list :nil p)))))
		series))

(defun chart-draw (chart canvas dt)
	; (chart-draw chart canvas dt) -> :t | :nil
	;the chart gone on by dt and drawn, if anything is new or still
	;easing: :t if it drew
	(when (stage-draw (first chart) canvas dt (elem-get chart 8))
		(elem-set chart 8 :nil)
		:t))
