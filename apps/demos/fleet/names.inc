;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the ships' names: each a word of the dictionary, of the seed of
; the battle, in white on the flat sloping sides of its prow, raised.
;
; The letters are one sheet for every ship, each drawn once in a cell of
; it, as the Canvas demo draws a word, its outline from the font filled,
; and blurred, (canvas-clip-blur), so the hull's pixel shader,
; ./station_lit.shader, finds a letter's edge where the sheet is half
; white, crisp however near, and its bevel by how the sheet slopes. A
; name is the letters' cells and where along it their middles are, each
; as wide as it is, (name-layout), given with its ship's draw.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/text/dictionary.inc")
(import "lib/math/random.inc")

;the sheet: its letters, in cells of so many pixels, so many across and
;down, the font and its size, how much a letter is blurred, pixels, and
;the space between two letters, pixels
(defq +name_letters "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-" +name_cell 128 +name_cols 8 +name_rows 5
	+name_font "fonts/OpenSans-Bold.ctf" +name_size 56 +name_blur 3.0 +name_gap 14
	;the words names are of, the least and most letters of one
	+name_words "lib/text/english.txt" +name_least 4 +name_most 10)

;the dictionary, loaded the once
(defq *name_dict* :nil)

(defun name-ink (paths)
	; (name-ink paths) -> (x0 y0 x1 y1)
	;the box a letter's outline covers, pixels
	(defq x0 1000.0 y0 1000.0 x1 -1000.0 y1 -1000.0)
	(each (lambda (p)
			(defq i 0)
			(while (< i (length p))
				(defq x (elem-get p i) y (elem-get p (inc i)))
				(setq x0 (min x0 x) x1 (max x1 x) y0 (min y0 y) y1 (max y1 y) i (+ i 2))))
		paths)
	(list x0 y0 x1 y1))

(defun name-sheet ()
	; (name-sheet) -> (canvas widths high)
	;the sheet of the letters, white on black, each blurred and in the
	;middle of its cell across, all on one line, an H's height; how wide
	;each is and that height, pixels
	(defq font (create-font +name_font +name_size)
		canvas (ifn (canvas-shared (* +name_cell +name_cols) (* +name_cell +name_rows) 1)
			(Canvas (* +name_cell +name_cols) (* +name_cell +name_rows) 1))
		half (/ (n2q +name_cell) 2.0) widths (list))
	(bind '(hx0 hy0 hx1 hy1) (name-ink (font-glyph-paths font "H")))
	(.-> canvas (:set_canvas_flags +canvas_flag_antialias) (:fill +argb_black) (:set_color +argb_white))
	(each (lambda (c)
			(defq paths (font-glyph-paths font c) rec (nums))
			(bind '(x0 y0 x1 y1) (name-ink paths))
			(push widths (n2i (- x1 x0)))
			(canvas-clip canvas 2 rec)
			(. canvas :fpoly (- (+ (n2q (* (% (!) +name_cols) +name_cell)) half) (/ (+ x0 x1) 2.0))
				(- (+ (n2q (* (/ (!) +name_cols) +name_cell)) half) (/ (+ hy0 hy1) 2.0)) +winding_none_zero paths)
			(canvas-clip canvas 0 :nil)
			(when (defq box (canvas-clip-bounds (defq runs (canvas-clip-blur (canvas-clip-runs rec) +name_blur +name_blur))))
				(bind '(bx by bx1 by1) box)
				(canvas-clip canvas 1 runs)
				(. canvas :fbox bx by (- bx1 bx) (- by1 by))
				(canvas-clip canvas 0 :nil)))
		+name_letters)
	(list canvas widths (n2i (- hy1 hy0))))

(defun ship-names (seed n)
	; (ship-names seed n) -> (str ...)
	;n ships' names of a seed, words of the dictionary, no two the same,
	;in capitals
	(unless *name_dict*
		(setq *name_dict* (. (Dictionary 1009) :load_words (file-stream +name_words) +name_least +name_most)))
	(defq out (list) state seed)
	(while (< (length out) n)
		(bind '(r s) (rnd-next state))
		(setq state s)
		(unless (find (defq word (to-upper (. *name_dict* :pick r))) out) (push out word)))
	out)

(defun name-layout (name widths high long most)
	; (name-layout name widths high long most) -> (cells middles cell long)
	;a name laid along a plate long metres, its letters as high as most
	;metres or less, so it fits: each letter's cell of the sheet, where
	;along the name its middle is, metres, how many metres a cell of the
	;sheet is, and how long the name is, metres; widths and high the
	;sheet's, (name-sheet)
	(defq cells (map (# (find %0 +name_letters)) name) at +double_0 middles (doubles))
	(each (lambda (k)
			(defq w (n2d (elem-get widths k)))
			(push middles (+ at (* w +double_1/2)))
			(setq at (+ at w (const (n2d +name_gap)))))
		cells)
	(defq px (- at (const (n2d +name_gap))) metre (min (/ most (n2d high)) (/ long px)))
	(list cells (nums-scale middles metre) (* (const (n2d +name_cell)) metre) (* px metre)))
