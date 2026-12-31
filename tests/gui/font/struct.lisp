(report-header "Font files: every byte of one is of a glyph its pages find, by the fields of the struct")
;nothing before it, so what it needs and does not import is an error here
(import "gui/font/struct.inc")
(import "gui/font/lisp.inc")

(defq fs_file "fonts/OpenSans-Regular.ctf" fs_data (load fs_file) fs_pixels 40
	fs_font (create-font fs_file fs_pixels) fs_pages (list) fs_glyphs (list)
	fs_at +font_data_size fs_end 1)
(bind '(fs_ascent fs_descent fs_xkern) (getf-> fs_data +font_data_ascent +font_data_descent +font_data_xkern))

(defun fs-size (type)
	; (fs-size type) -> num
	;the bytes of an element of a path
	(cond
		((find type (list +font_element_move +font_element_line)) +font_line_element_size)
		((= type +font_element_quad) +font_quad_element_size)
		((= type +font_element_curve) +font_curve_element_size)))

;the pages, each a run of characters and where the glyph of each is, till
;one that ends at 0
(while (/= fs_end 0)
	(bind '(end start) (getf-> (slice fs_data fs_at (+ fs_at +font_page_size)) +font_page_end +font_page_start))
	(setq fs_at (+ fs_at +font_page_size) fs_end end)
	(when (/= end 0)
		(push fs_pages start end)
		(each! (lambda ()
				(push fs_glyphs (list (!) (get-uint fs_data fs_at)))
				(setq fs_at (+ fs_at +int_size)))
			'() start (inc end))))
(assert-list-eq "its pages are the runs the font says it has" (font-glyph-ranges fs_font) fs_pages)
(assert-eq "after them is the first glyph" fs_at (second (first fs_glyphs)))

;each glyph: its record, its path, its kerns, and there the next one is
(defun fs-glyph (at)
	; (fs-glyph at) -> (code width plen klen)
	(getf-> (slice fs_data at (+ at +font_path_size))
		+font_path_code +font_path_width +font_path_plen +font_path_klen))
(defun fs-types (at)
	; (fs-types at) -> (type ...)
	;the kinds of the elements of the path of the glyph there, if they are
	;all of it and no more
	(bind '(& & plen &ignore) (fs-glyph at))
	(defq from (+ at +font_path_size) to (+ from plen) out (list))
	(while (< from to)
		(push out (defq type (get-ushort fs_data from)))
		(setq from (+ from (fs-size type))))
	(if (= from to) out))
(defun fs-kerns (at)
	; (fs-kerns at) -> ((code xkern) ...)
	(bind '(& & plen klen) (fs-glyph at))
	(defq from (+ at +font_path_size plen))
	(map! (lambda ()
			(defq kern (+ from (* (!) +font_kern_size)))
			(getf-> (slice fs_data kern (+ kern +font_kern_size)) +font_kern_code +font_kern_xkern))
		'() 0 klen))
(assert-true "each glyph is of the character that finds it"
	(every (lambda ((code at)) (= code (first (fs-glyph at)))) fs_glyphs))
(assert-list-eq "each ends where the next begins, on a whole int, and the last at the end of the file"
	(push (map! (const second) (list fs_glyphs) 1 -1) (length fs_data))
	(map (lambda ((code at))
			(bind '(& & plen klen) (fs-glyph at))
			(align (+ at +font_path_size plen (* klen +font_kern_size)) +int_size))
		fs_glyphs))
(assert-true "a path is whole elements, and begins with a move"
	(every (lambda ((code at)) (eql (first (fs-types at)) +font_element_move)) fs_glyphs))
(assert-true "a move is a path of its own, as the font gives them"
	(every (lambda ((code at))
			(= (length (filter (# (= %0 +font_element_move)) (fs-types at)))
				(length (font-glyph-paths fs_font (char code)))))
		fs_glyphs))
(assert-true "the kerns of each are in order of the character after it"
	(every (lambda ((code at)) (defq codes (map (const first) (fs-kerns at)))
			(every (const <) (most codes) (rest codes)))
		fs_glyphs))

;so many pixels of a size, 13 bits of fraction, and two more across
(defun fs-pixels (num) (>> (* num fs_pixels) 13))
(defun fs-of (letter) (second (some (# (if (= (first %0) (code letter)) %0)) fs_glyphs)))
(defun fs-width (letter) (second (fs-glyph (fs-of letter))))

(defq fs_kern (second (some (# (if (= (first %0) (code "V")) %0)) (fs-kerns (fs-of "A")))))
(assert-true "a V after an A is drawn in to it" (< fs_kern 0))
(assert-list-eq "a letter is as wide as it says, with the gap each side, and two by the kern of the one after the other"
	(list (list (+ (fs-pixels (+ fs_xkern (fs-width "A") fs_xkern)) 2) (fs-pixels (+ fs_ascent fs_descent)))
		(+ (fs-pixels (+ (* 3 fs_xkern) (fs-width "A") fs_kern (fs-width "V"))) 2))
	(list (font-glyph-bounds fs_font "A") (first (font-glyph-bounds fs_font "AV"))))
