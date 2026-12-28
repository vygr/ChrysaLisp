;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a picture of a network, made from its model, lib/motion
;
; A column for each layer: the input, a picture of it if its count is a
; square, else a column of dots, each hidden dense layer a grid of its
; units, each conv or pool layer its planes, a tile each, and the outputs
; as bars with their numbers. (nn-view-show) eases each unit to how
; strongly it fires for a sample, makes each plane's tile a picture of
; it, a grey each number, scaled to the plane's own least and most, and
; each bar to its chance, the one the network takes it for green if that
; is right, red if not, and (nn-view-weights) draws each output's
; strongest weights from the layer before it.
;
; Made with the option :columns, each dense layer is a column of its units,
; the input too, so the network reads as it runs, left to right, and
; (nn-view-links) draws the strongest weights into every unit of every
; layer, blue if they add, red if they take away, brighter the stronger:
; a network seen whole, as Drive's drivers are, the Telemetry app; the
; outputs named, :out_names.
;
; The picture stands still but for a moment after each of those, so
; (nn-view-draw) draws it only if one has been called since it last did,
; or a figure is still easing, and says if it drew.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././motion/rostrum.inc")
(import "./model.inc")

(defq +nn_view_font "fonts/OpenSans-Regular.ctf" +nn_view_strong 4
	+nn_view_back 0xff12161c +nn_view_off 0xff262c36 +nn_view_on 0xffffb040
	+nn_view_bar 0xff4a6890 +nn_view_right 0xff40c060 +nn_view_wrong 0xffe04848
	+nn_view_text 0xffc8d0dc +nn_view_link 0xff60a0ff)

;a view: (rostrum input_box units bars links model maps in_units strokes),
;input_box (x y side cell) or :nil, units a list a hidden layer of their
;figures, :nil for one of planes, bars the output figures, links the
;figures of the strongest weights, maps a list a layer of planes of (layer
;places h w cell greys), places the (x y) of each tile, greys a nums of a
;byte each number, or :nil till shown; in_units the input's dots if it is
;not a square, strokes a list a layer of its links' figures, a sign and a
;strength each, if made with :columns

;the least a link is seen, of 255, a weak one not lost on the dark back; a
;weight's brightness, the least top of a map, the most of a grey, and the
;least span a map is scaled by
(defq +nn_view_faintest 80 +nn_view_bright (n2d 200) +nn_view_top_least (n2d 0.001) +nn_view_grey_most (n2d 255)
	+nn_view_span_least (n2d 0.0001))

;of :columns: the strongest weights drawn into each unit; how many
;strengths they are drawn in, each its brightness of 255; the colour of a
;weight that takes away; the least and most room a unit has in its column,
;the most of a short column, few units spread out, and the most a unit is
(defq +nn_view_into 3 +nn_view_levels ''(90 140 190 245) +nn_view_minus 0xffff6050
	+nn_view_cell_least 3 +nn_view_cell_most 12 +nn_view_spread_most 40 +nn_view_unit_most 10)

(defun nn-view-rect (w h)
	; (nn-view-rect w h) -> outline
	(list (list :t (path 0.0 0.0 (n2q w) 0.0 (n2q w) (n2q h) 0.0 (n2q h)))))

(defun nn-view-figure (stage outline fill x y)
	; (nn-view-figure stage outline fill x y) -> figure
	(defq fig (Figure))
	(. fig :set_outline outline)
	(def fig :fig_fill fill :fig_x (n2q x) :fig_y (n2q y))
	(. stage :add_node fig)
	fig)

(defun nn-view-words (stage text x y size &optional colour)
	; (nn-view-words stage text x y size [colour]) -> figure
	;words with their left at x and their foot at y
	(nn-view-figure stage (outline-text text +nn_view_font (* size 2)) (ifn colour +nn_view_text) x y))

(defun nn-view-width (text size)
	; (nn-view-width text size) -> pixels
	;how wide (nn-view-words) draws some words, the bounds of the font of
	;twice the size it makes its outlines of
	(first (font-glyph-bounds (create-font +nn_view_font (* size 2)) text)))

(defun nn-view-unit (figure)
	; (nn-view-unit figure) -> (x y)
	;the middle of a unit's figure
	(defq half (ifn (get :nn_half figure) 5))
	(list (+ (n2i (get :fig_x figure)) half) (+ (n2i (get :fig_y figure)) half)))

(defun nn-view-column (stage x n top bottom &optional most)
	; (nn-view-column stage x n top bottom [most]) -> (figure ...)
	;n units in a column at x, as much room each as there is, most at most,
	;+nn_view_cell_most if not given, in the middle between top and bottom,
	;each no bigger than +nn_view_unit_most, its half size kept, :nn_half
	(defq cell (max +nn_view_cell_least (min (ifn most +nn_view_cell_most) (/ (- bottom top) n)))
		y0 (+ top (/ (- (- bottom top) (* n cell)) 2)) size (max 2 (min +nn_view_unit_most (dec cell))))
	(map! (lambda ()
			(defq fig (nn-view-figure stage (nn-view-rect size size) +nn_view_off x (+ y0 (* (!) cell))))
			(def fig :nn_half (/ size 2))
			fig)
		'() 0 n))

(defun nn-view (model width height &optional opts)
	; (nn-view model width height [opts]) -> view
	;opts keys and values: :columns :t each dense layer a column, its links
	;all drawn, (nn-view-links); :out_names the outputs' names
	(setd opts '())
	(defq stage (Rostrum width height) layers (nn-layers model) columns (inc (length layers))
		top 40 bottom (- height 50) input_box :nil units (list) bars (list) links (list)
		maps (list) ins (nn-ins model) side (n2i (sqrt (n2d ins)))
		as_columns (nn-option opts :columns :nil)
		names (ifn (nn-option opts :out_names :nil) (map! (lambda () (str (!))) '() 0 (nn-outs model)))
		named (reduce (lambda (m name) (max m (nn-view-width name 11))) names 0)
		;of :columns, the columns spread evenly over what the outputs' names
		;leave, so the last is never pushed onto the one before it
		gap (if as_columns (/ (- width 36 named) (length layers)) (/ width columns))
		in_units :nil strokes (list))
	(nn-view-figure stage (nn-view-rect width height) +nn_view_back 0 0)
	;not drawn yet
	(def stage :nn_view_dirty :t)
	;the input, a square picture or a column of dots
	(cond
		((= (* side side) ins)
			;two a cell at least, if a narrow column has room
			(defq cell (max 1 (/ (min (- gap 30) (- bottom top)) side) (min 2 (/ (- gap 6) side)))
				x 16 y (/ (- height (* side cell)) 2))
			(setq input_box (list x y side cell))
			(nn-view-figure stage (nn-view-rect (+ (* side cell) 4) (+ (* side cell) 4)) +nn_view_off (- x 2) (- y 2)))
		;not a square, a column of dots
		(:t (setq input_box :nil in_units (nn-view-column stage 18 ins top bottom))))
	(nn-view-words stage (str ins) 16 (- top 22) 12)
	(nn-view-words stage "in" 16 (- top 3) 11)
	;each layer, the last as bars; of :columns a layer's activation said
	;only where it is not the one before's, so many layers fit
	(defq said_act :nil)
	(each (lambda ((kind lins outs act name w b shape))
			(defq x (+ 16 (* (inc (!)) gap)) final (= (!) (dec (length layers))) title :nil)
			(cond
				;of :columns the outputs a column of units too, each named after it,
				;its names on the picture, (gap)
				((and final as_columns)
					(setq bars (nn-view-column stage (+ x 2) outs top bottom +nn_view_spread_most))
					(each (lambda (fig name)
							(bind '(& uy) (nn-view-unit fig))
							(nn-view-words stage name (+ x 12) (+ uy 5) 11))
						bars names))
				(final
					(defq bar_h (min 24 (/ (- bottom top) outs)) y0 (+ top (/ (- (- bottom top) (* bar_h outs)) 2)))
					(each (lambda (name)
							(defq y (+ y0 (* (!) bar_h)))
							(nn-view-words stage name x (+ y (- bar_h 6)) 12)
							(push bars (nn-view-figure stage (nn-view-rect (- gap 50) (- bar_h 4)) +nn_view_bar (+ x 16) y))
							(def (last bars) :fig_sx 0.0))
						names))
				((find kind '(:conv :pool))
					;a tile each plane, as big as they all fit, in as few columns
					(bind '(planes h w) (if (eql kind :conv)
						(list (elem-get shape +nn_conv_f) (elem-get shape +nn_conv_oh) (elem-get shape +nn_conv_ow))
						(list (elem-get shape +nn_pool_c) (elem-get shape +nn_pool_oh) (elem-get shape +nn_pool_ow))))
					(defq cell (some! (lambda ()
							(defq c (!) per (max 1 (/ (- bottom top) (+ (* h c) 3))))
							(if (<= (* (/ (+ planes (dec per)) per) (+ (* w c) 3)) (- gap 14)) c))
						'() :nil 4 0)
						cell (ifn cell 1) per (max 1 (/ (- bottom top) (+ (* h cell) 3)))
						rows (min planes per) y0 (+ top (/ (- (- bottom top) (* rows (+ (* h cell) 3))) 2))
						places (map! (lambda ()
								(list (+ x (* (/ (!) rows) (+ (* w cell) 3))) (+ y0 (* (% (!) rows) (+ (* h cell) 3)))))
							'() 0 planes))
					(each (lambda ((tx ty))
							(nn-view-figure stage (nn-view-rect (+ (* w cell) 2) (+ (* h cell) 2)) +nn_view_off (dec tx) (dec ty)))
						places)
					(push maps (list (!) places h w cell :nil))
					(push units :nil)
					(setq title (cat (str planes) "@" (str w))))
				;a column of its units
				(as_columns (push units (nn-view-column stage (+ x 2) outs top bottom)))
				(:t ;a grid of units, as many rows as fit
					(defq rows (min outs (/ (- bottom top) 12)) cols (/ (+ outs (dec rows)) rows)
						cell (min 12 (/ (- gap 30) cols)) y0 (+ top (/ (- (- bottom top) (* rows 12)) 2)) layer (list))
					(each! (lambda ()
							(push layer (nn-view-figure stage (nn-view-rect (- cell 2) 10) +nn_view_off
								(+ x (* (/ (!) rows) cell)) (+ y0 (* (% (!) rows) 12)))))
						'() 0 outs)
					(push units layer)))
			;its size, and its activation under it, held off the right edge
			(defq title (ifn title (str outs))
				act (cond
					((or (eql act :none) (and as_columns (eql act said_act))) "")
					(:t (setq said_act act) (rest (str act))))
				tx (min x (- width 6 (max (nn-view-width title 12) (nn-view-width act 11)))))
			;pulled left, the activation a line lower, clear of the layer before
			(nn-view-words stage title tx (- top 22) 12)
			(nn-view-words stage act tx (if (< tx x) (+ top 12) (- top 3)) 11))
		layers)
	;the strongest weights into each output, strokes, placed by (nn-view-weights)
	(times (* (nn-outs model) +nn_view_strong)
		(defq fig (Figure))
		(def fig :fig_stroke 0 :fig_width 1.0)
		(. stage :add_node fig)
		(push links fig))
	;of :columns, each layer's links, a figure each sign and strength
	(when as_columns
		(each (lambda (&ignore)
				(push strokes (map! (lambda ()
						(defq fig (Figure))
						(def fig :fig_stroke 0 :fig_width 1.0)
						(. stage :add_node fig)
						fig)
					'() 0 (* 2 (length +nn_view_levels)))))
			layers))
	(nn-view-words stage (cat (str (nn-params model)) " parameters") 16 (- height 16) 13)
	(list stage input_box units bars links model maps in_units strokes))

(defun nn-view-links (view net)
	; (nn-view-links view net) -> view
	;of a view made with :columns: into each unit of each layer, its
	;strongest weights from the layer before, +nn_view_into of them, lines
	;from those units to it, blue if they add, red if they take away, as
	;bright as they are strong of the strongest of the layer
	(bind '(stage input_box units bars links model maps in_units strokes) view)
	(def stage :nn_view_dirty :t)
	(defq froms (cat (list in_units) units) tos (cat units (list bars)) n_levels (length +nn_view_levels))
	(each (lambda ((rows &ignore) from to figs)
			(task-slice)
			(defq paths (map (lambda (&ignore) (list)) figs)
				top (reduce (lambda (m row) (reduce (# (max %0 (abs (n2d %1)))) row m)) rows +double_0))
			(and from to (> top +double_0)
				(each (lambda (row dst)
						;the strongest few into this unit, a pass for each
						(defq best (list))
						(times +nn_view_into
							(defq i -1 w +double_0)
							(each (# (and (> (abs (n2d %0)) w) (not (find (!) best)) (setq i (!) w (abs (n2d %0))))) row)
							(if (>= i 0) (push best i)))
						(bind '(dx dy) (nn-view-unit dst))
						(each (lambda (i)
								(bind '(sx sy) (nn-view-unit (elem-get from i)))
								(defq v (n2d (elem-get row i))
									level (min (dec n_levels) (n2i (* (/ (abs v) top) (n2d n_levels))))
									k (+ level (if (< v +double_0) n_levels 0)))
								(push (elem-get paths k) (list :nil (path (n2q sx) (n2q sy) (n2q dx) (n2q dy)))))
							best))
					rows to))
			(each (lambda (fig lines)
					(defq k (!) level (% k n_levels) colour (if (< k n_levels) +nn_view_link +nn_view_minus))
					(. fig :set_outline lines)
					(def fig :fig_stroke (if (empty? lines) 0
						(+ (<< (elem-get +nn_view_levels level) 24) (logand colour 0xffffff)))))
				figs paths))
		net froms tos strokes)
	view)

(defun nn-view-weights (view net)
	; (nn-view-weights view net) -> view
	;each output's strongest weights from the layer before, lines from
	;those units to its bar, brighter the stronger
	(bind '(stage input_box units bars links model &ignore) view)
	(def stage :nn_view_dirty :t)
	(when (and (nempty? units) (last units))
		(defq from (last units) rows (first (last net)) at 0
			top (reduce (lambda (m row) (reduce (# (max %0 (n2d %1))) row m)) rows +double_0))
		(each (lambda (row bar)
				;an app's own task, on the node the GUI is on: it is let in
				(task-slice)
				(defq best (list))
				;the strongest few, a pass for each
				(times +nn_view_strong
					(defq i -1 w +double_0)
					(each (# (and (> (n2d %0) w) (not (find (!) best)) (setq i (!) w (n2d %0)))) row)
					(push best i))
				(each (lambda (i)
						(defq fig (elem-get links at))
						(setq at (inc at))
						(cond
							((>= i 0)
								(bind '(x y) (nn-view-unit (elem-get from i)))
								(. fig :set_outline (list (list :nil (path (n2q x) (n2q y)
									(get :fig_x bar) (+ (get :fig_y bar) 5.0)))))
								(defq a (max +nn_view_faintest (min 255 (n2i (* (/ (n2d (elem-get row i)) top) +nn_view_bright)))))
								(def fig :fig_stroke (+ (<< a 24) (logand +nn_view_link 0xffffff))))
							(:t (def fig :fig_stroke 0))))
					best))
			rows bars))
	view)

(defun nn-view-show (view acts label)
	; (nn-view-show view acts label) -> view
	;the units eased to how strongly each fired for a sample, acts each
	;layer's outputs as (nn-forward) left them, and the bars to the chance
	;of each, the taken one green if it is the label, red if not
	(bind '(stage input_box units bars links model maps &ignore) view)
	(def stage :nn_view_dirty :t)
	(each (lambda (layer a)
			(task-slice)
			(when layer
				(defq top (max (reduce (# (max %0 (n2d %1))) a +double_0) +nn_view_top_least))
				(each (lambda (fig v)
						(defq k (n2i (* (/ (max (n2d v) +double_0) top) +nn_view_grey_most)))
						(. fig :add (Tween :fig_fill (+ 0xff000000 (<< (+ 0x26 (/ (* k (- 0xff 0x26)) 255)) 16)
							(<< (+ 0x2c (/ (* k (- 0xb0 0x2c)) 255)) 8) (+ 0x36 (/ (* k (- 0x40 0x36)) 255))) 0.25)))
					layer a)))
		units (slice acts 0 -2))
	;each plane a grey each number, from its least to its most. Thousands
	;of numbers, on the node the GUI is on: it is let in at each plane
	(each (lambda (m)
			(bind '(l places h w &ignore) m)
			(defq a (elem-get acts l) n (* h w) greys (cap (length a) (nums)))
			(each! (lambda ()
					(task-slice)
					(defq lo (n2d (elem-get a (* (!) n))) hi lo)
					(each! (lambda (v) (setq v (n2d v) lo (min lo v) hi (max hi v))) (list a) (* (!) n) (* (inc (!)) n))
					(defq span (max (- hi lo) +nn_view_span_least))
					(each! (lambda (v) (push greys (n2i (* (/ (- (n2d v) lo) span) +nn_view_grey_most))))
						(list a) (* (!) n) (* (inc (!)) n)))
				'() 0 (length places))
			(elem-set m 5 greys))
		maps)
	(defq p (last acts) guess (nn-guess p))
	(each (lambda (bar v)
			(. bar :add (Tween :fig_sx (n2q v) 0.3 (const ease-out)))
			(. bar :add (Tween :fig_fill (cond ((/= (!) guess) +nn_view_bar)
					((= guess label) +nn_view_right) (+nn_view_wrong)) 0.3)))
		bars p)
	view)

(defun nn-view-draw (view canvas dt pixels)
	; (nn-view-draw view canvas dt pixels) -> :t | :nil
	;the scene gone on by dt seconds and drawn, and the input picture on it,
	;pixels a str of a byte each, if the input is a square. Only if there
	;is something new to see: a sample shown or the weights placed since it
	;was last drawn, or a figure still easing, which is drawn where it
	;ends too. :t if it drew, and the canvas is to be swapped. All of dt
	;is one step, whatever its length: an ease is by its time, and on a
	;slow machine a frame that is seconds after the last shows where each
	;has come to, most likely its end, for the one step's work
	(bind '(stage input_box units bars links model maps &ignore) view)
	(when (or (get :nn_view_dirty stage) (some (# (nempty? (get :fig_comps %0))) (rostrum-walk stage)))
		(def stage :nn_view_dirty :nil)
		(. stage :tick dt)
		(. stage :draw canvas)
		;each plane's tile its greys, the darkest left as the tile is. A box a
		;number, thousands a frame: the GUI is let in at each tile, and every
		;few rows of the input's picture
		(each (lambda ((l places h w cell greys))
				(when greys
					(defq n (* h w))
					(each (lambda ((tx ty))
							(task-slice)
							(defq at (* (!) n))
							(each! (lambda (k)
									(when (> k 16)
										(defq i (- (!) at))
										(.-> canvas (:set_color (+ 0xff000000 (* k 0x010101)))
											(:fbox (+ tx (* (% i w) cell)) (+ ty (* (/ i w) cell)) cell cell))))
								(list greys) at (+ at n)))
						places)))
			maps)
		(when (and input_box pixels)
			(bind '(x y side cell) input_box)
			(each! (lambda ()
					(if (= 0 (% (!) (* side 4))) (task-slice))
					(defq v (code pixels 1 (!)))
					(when (> v 0)
						(.-> canvas (:set_color (+ 0xff000000 (* v 0x010101)))
							(:fbox (+ x (* (% (!) side) cell)) (+ y (* (/ (!) side) cell)) cell cell))))
				'() 0 (* side side)))
		:t))
