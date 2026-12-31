(report-header "Font: one of a name and size a node, the outlines of a text, and the room it takes")
;nothing before it, so what it needs and does not import is an error here
(import "gui/font/lisp.inc")
(import "gui/texture/lisp.inc")

(defq fc_sans "fonts/OpenSans-Regular.ctf" fc_font (create-font fc_sans 20))
(assert-list-eq "the same name and size is the same font, another size is another, and another name, and a file that is not there is none" '(:t :nil :nil :nil)
	(list (eql fc_font (create-font fc_sans 20)) (eql fc_font (create-font fc_sans 21)) (eql fc_font (create-font "fonts/OpenSans-Bold.ctf" 20)) (create-font "fonts/no_such.ctf" 20)))

;the outlines a letter is drawn with, by its shape, and none of a space
(assert-list-eq "a stroke, one with a hole, with two, two strokes, a per cent, and nothing of a space, nor of no text" '(1 2 3 2 5 0 0)
	(map (# (length (font-glyph-paths fc_font %0))) '("l" "o" "B" "=" "%" " " "")))
(defun fc-box (path)
	; (fc-box path) -> (x y x1 y1)
	(defq xs (map! (# (elem-get path (* 2 (!)))) '() 0 (/ (length path) 2))
		ys (map! (# (elem-get path (inc (* 2 (!))))) '() 0 (/ (length path) 2)))
	(list (reduce (const min) xs) (reduce (const min) ys) (reduce (const max) xs) (reduce (const max) ys)))
(defq fc_two (map (const fc-box) (font-glyph-paths fc_font "ll")))
(assert-list-eq "the same letter again is the same height, further on, and stands on the line, up from it" '(:t :t :t 0.0 :t)
	(list (> (first (second fc_two)) (third (first fc_two))) (= (second (first fc_two)) (second (second fc_two)))
		(= (last (first fc_two)) (last (second fc_two))) (last (first fc_two)) (< (second (first fc_two)) 0.0)))
(assert-true "at twice the size it is twice as big" (every (# (< (abs (- (* %0 2.0) %1)) 0.001))
		(first (font-glyph-paths fc_font "l")) (first (font-glyph-paths (create-font fc_sans 40) "l"))))
(assert-true "a bold one is wider" (every (const <) (fc-box (first (font-glyph-paths fc_font "l")))
		(list 100.0 0.0 (third (fc-box (first (font-glyph-paths (create-font "fonts/OpenSans-Bold.ctf" 20) "l")))) 1.0)))

;the room a text takes
(defun fc-bounds (text) (font-glyph-bounds fc_font text))
(assert-list-eq "a tab is four spaces, and a character it has not is an underscore" (map (const fc-bounds) '("a    b" "a_b"))
	(map (const fc-bounds) (list "a\tb" (cat "a" (num-to-utf8 0x4e00) "b"))))
(assert-true "each letter more is wider, none the higher"
	(every (lambda ((w h) (w1 h1)) (and (< w w1) (= h h1)))
		(map (const fc-bounds) '("w" "wo" "wor")) (map (const fc-bounds) '("wo" "wor" "word"))))

;the texture of a text is the size of its room, and is kept
(defq fc_texture (font-sym-texture fc_font 'words))
(assert-list-eq "a text's texture is its size, asked for again it is the one that was made, and of another text another" (list (fc-bounds "words") :t :nil)
	(list (rest (texture-sized fc_texture)) (eql fc_texture (font-sym-texture fc_font 'words)) (eql fc_texture (font-sym-texture fc_font 'word))))
