;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; lib/motion/chart.inc - a line chart, a figure of lib/motion
;
; A Chart is a figure that holds a chart: a frame, a title, the range's words
; at its top and foot, the steps along its bottom, a zero line when nought is
; in the range, and a line each of the series it is given. Given new ones,
; (:set), each line goes to its new shape point by point, (Points), a new
; step growing out of its last; the range fits what is shown, and as it
; changes every line eases with it. It shows at most its window of steps,
; the newest last, the older going off its left. A series it is given no
; more is let go of.
;
; It goes in any scene. Alone in a Rostrum of its size it is a picture of its
; own, drawn when there is something to draw, (:draw).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./rostrum.inc")

;the room round the plot, the left for the range's words; how long a line
;takes to ease; how much room past the range, as a part of it; how far in
;from the frame the first and last steps are; the most steps shown; the
;colours of the frame, the words and the zero line, and a dim series'
;alpha; the words' font, the title's size and the rest's
(defq +chart_left 58 +chart_right 14 +chart_top 30 +chart_foot 26 +chart_ease 0.4
	+chart_room 0.08 +chart_inset 14.0 +chart_window 16
	+chart_frame_ink 0xff4a5464 +chart_words_ink 0xffc8d0dc +chart_zero_ink 0xff8a94a4
	+chart_dim_alpha 0x90000000
	+chart_font "fonts/OpenSans-Regular.ctf" +chart_title_size 16 +chart_words_size 12)

(defun chart-range (series &optional first)
	; (chart-range series [first]) -> :nil | (lo hi)
	;the least and most of the values of series, (id colour points [dim]),
	;points ((step value) ...), of the steps from first on: what a chart
	;fits, given to charts side by side so they read alike
	(defq lo :nil hi :nil)
	(each (lambda ((& & points &ignore))
			(each (lambda ((step v))
					(when (or (not first) (>= step first))
						(setq lo (if lo (min lo v) v) hi (if hi (max hi v) v))))
				points))
		series)
	(if lo (list lo hi)))

(defun chart-label (chart text x y size)
	; (chart-label chart text x y size) -> figure
	;words with their left at x and their foot at y, of the chart
	(defq fig (Figure))
	(. fig :set_outline (outline-text text +chart_font size))
	(def fig :fig_fill +chart_words_ink :fig_x (n2q x) :fig_y (n2q y))
	(. chart :add_node fig)
	fig)

(defun chart-say (fig text)
	; (chart-say fig text)
	;a chart's words made to say other words, only if they do
	(unless (eql (get :chart_text fig) text)
		(def fig :chart_text text)
		(. fig :set_outline (outline-text text +chart_font +chart_words_size))))

(defclass Chart (width height title &optional invert fmt window step_fmt) (Figure "chart")
	; (Chart width height title [invert fmt window step_fmt]) -> chart
	;a chart of that size, its top left at 0 0, titled: invert the lower
	;values at the top, fmt a value as words, (str) if none, window the most
	;steps shown, +chart_window if none, step_fmt a step as words, (str) if
	;none, a round said by the step it ended at say
	(defq frame (Figure) zero (Figure)
		r (n2q (- width +chart_right)) b (n2q (- height +chart_foot)))
	(. frame :set_outline (list (list :t (path (n2q +chart_left) (n2q +chart_top) r (n2q +chart_top) r b (n2q +chart_left) b))))
	(def frame :fig_stroke +chart_frame_ink)
	(. frame :set_width 1.0)
	(def zero :fig_stroke 0)
	(. zero :set_width 1.0)
	(. this :add_node frame)
	(. this :add_node zero)
	(chart-label this title 10 18 +chart_title_size)
	(setd window +chart_window)
	(def this :chart_width width :chart_height height :chart_invert invert :chart_fmt (ifn fmt (const str))
		:chart_step_fmt (ifn step_fmt (const str))
		:chart_window window :chart_zero zero :chart_lines (Fmap 11) :chart_dirty :t
		:chart_top (chart-label this "" 4 (+ +chart_top 8) +chart_words_size)
		:chart_bottom (chart-label this "" 4 (- height +chart_foot) +chart_words_size)
		:chart_name (chart-label this "" 4 (- height 8) +chart_words_size)
		:chart_steps (map! (lambda () (chart-label this "" 0 (- height 8) +chart_words_size)) '() 0 window))

	(defmethod :set (series &optional span range name)
		; (. chart :set series [span range name]) -> chart
		;its lines, series each (id colour points [dim]), points ((step value)
		;...), dim drawn faint, anything more passed over; of the steps of
		;span (first last), or of all
		;the points, at most its window of them, the last last; to range (lo
		;hi), or that of what is shown, (chart-range), and a little more;
		;name what the steps are, said at its foot
		(raise :chart_width :chart_height :chart_invert :chart_fmt :chart_step_fmt :chart_window :chart_zero
			:chart_lines :chart_top :chart_bottom :chart_name :chart_steps)
		(def this :chart_dirty :t)
		(defq first_step :nil last_step :nil)
		(cond
			(span (bind '(first_step last_step) span))
			(:t (each (lambda ((& & points &ignore))
					(each (lambda ((step &ignore))
							(setq first_step (if first_step (min first_step step) step)
								last_step (if last_step (max last_step step) step)))
						points))
				series)))
		(unless first_step (setq first_step 0 last_step 0))
		(setq first_step (max first_step (- last_step (dec chart_window))))
		;nothing to show: its frame and title, no range, steps or nought
		(defq xs (inc (- last_step first_step)) shown (chart-range series first_step))
		(bind '(lo hi) (ifn range (ifn shown '(0 1))))
		(if (= lo hi) (setq lo (dec lo) hi (inc hi)))
		(defq room (max 1 (n2i (* (n2q (- hi lo)) +chart_room))) lo (- lo room) hi (+ hi room)
			x0 (n2q +chart_left) x1 (n2q (- chart_width +chart_right))
			y0 (n2q (+ +chart_top 6)) y1 (n2q (- chart_height +chart_foot 4))
			height_of (n2q (- hi lo)) edge x0
			;the first and last steps a little in from the frame, the rest
			;evenly between; one step alone in the middle
			along (if (> xs 1) (/ (- x1 x0 (* +chart_inset 2.0)) (n2q (dec xs))) 0.0)
			x0 (if (> xs 1) (+ x0 +chart_inset) (/ (+ x0 x1) 2.0))
			;where lo is and where hi is, up the chart or down it
			ya (if chart_invert y0 y1) yb (if chart_invert y1 y0))
		(chart-say chart_top (if shown (chart_fmt (if chart_invert lo hi)) ""))
		(chart-say chart_bottom (if shown (chart_fmt (if chart_invert hi lo)) ""))
		(chart-say chart_name (if shown (ifn name "") ""))
		;the steps marked along the bottom, every one it has room for
		(defq every (max 1 (/ (+ (dec xs) (- (length chart_steps) 2)) (max 1 (dec (length chart_steps))))))
		(each (lambda (fig)
				(defq x (* (!) every))
				(cond
					((and shown (< x xs))
						(chart-say fig (chart_step_fmt (+ first_step x)))
						(def fig :fig_x (- (+ x0 (* (n2q x) along)) 6.0) :fig_local :nil))
					((chart-say fig ""))))
			chart_steps)
		;the zero line, if nought is in the range
		(cond
			((and shown (<= lo 0 hi))
				(defq zy (+ ya (* (/ (n2q (- 0 lo)) height_of) (- yb ya))))
				(. chart_zero :set_outline (list (list :nil (path edge zy x1 zy))))
				(def chart_zero :fig_stroke +chart_zero_ink))
			((def chart_zero :fig_stroke 0)))
		;each line, made the first time, eased to its new shape only if it
		;is to change; one of a single step a dot
		(defq ids (list))
		;more past dim, the app's own, passed over
		(each (lambda (one)
				(bind '(id colour points &ignore) one)
				(defq dim (if (> (length one) 3) (elem-get one 3)))
				(push ids id)
				(unless (defq fig (. chart_lines :find id))
					(. (setq fig (Figure)) :set_width 3.0)
					(. this :add_node fig)
					(. chart_lines :insert id fig))
				(def fig :fig_stroke (if dim (logior (logand colour 0xffffff) +chart_dim_alpha) colour))
				(setq points (filter (lambda ((step &ignore)) (<= first_step step last_step)) points))
				(defq key (str (list lo hi first_step xs points)))
				;a line with nothing in sight now drawn as nothing
				(when (and (empty? points) (get :chart_key fig))
					(def fig :chart_key :nil :fig_comps (list))
					(. fig :set_outline (list)))
				(when (and (nempty? points) (not (eql (get :chart_key fig) key)))
					(def fig :chart_key key)
					(defq p (path))
					(each (lambda ((step v))
							(push p (+ x0 (* (n2q (- step first_step)) along)) (+ ya (* (/ (n2q (- v lo)) height_of) (- yb ya)))))
						points)
					(if (= (length points) 1) (push p (+ (first p) 2.0) (second p)))
					(def fig :fig_comps (list))
					(. fig :add (Points (list (list :nil p)) +chart_ease (const ease-out)))))
			series)
		;those it was not given let go of
		(each (lambda ((id fig))
				(unless (find id ids)
					(. fig :sub_node)
					(. chart_lines :erase id)))
			(. chart_lines :tolist))
		this)

	(defmethod :draw (canvas dt)
		; (. chart :draw canvas dt) -> :t | :nil
		;the scene it is in gone on by dt and drawn on the canvas, cleared, if
		;it was given new lines or any of the scene is moving: :t if it drew.
		;A dt past its easing draws it as it will be
		(defq stage (. this :root))
		(when (or (get :chart_dirty this) (some (# (nempty? (get :fig_comps %0))) (rostrum-walk stage)))
			(def this :chart_dirty :nil)
			(. stage :tick dt)
			(. canvas :fill 0)
			(. stage :draw canvas)
			:t))
	)
