(report-header "Symbols: the symbol font is made by the system, and what is in the repo is what it makes")

(import "gui/lisp.inc")
(import "lib/gui/symbol_set.inc")

(defq sy_names (map (const first) *symbols*))
(assert-eq "no two symbols have the one name" (length sy_names) (length (unique (sort (cat sy_names)))))
(assert-true "a name is lower case, digits and _" (every (# (eql %0 (to-lower %0))) sy_names))

;a stroke is an outline, and two that cross are two outlines, filled the once
(defq sy_cross (sym-paths (second (first *symbols*)) 1.15 +join_round +cap_round))
(assert-eq "the cross of close is the outlines of two strokes" 2 (length sy_cross))
(defq sy_canvas (Canvas 192 192))
(.-> sy_canvas (:set_color +argb_white) (:fpoly 0.0 0.0 +winding_none_zero sy_cross))
(defun sy-pixel (x y)
	(defq stream (memory-stream))
	(pixmap-write (getf sy_canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(defq d (read-blk stream 1000000))
	(logand (get-uint d (+ (- (length d) (* 192 192 4)) (* 4 (+ (* y 192) x)))) 0xff))
(assert-list-eq "where they cross is filled, by the rule a glyph is drawn with, an arm of it is, and between the arms is not" '(255 255 0)
	(map (const sy-pixel) '(96 60 96) '(96 60 50)))

;a disc and a stroke that overlap go round the one way, so there is no hole
(defq sy_canvas (Canvas 192 192))
(.-> sy_canvas (:set_color +argb_white) (:fpoly 0.0 0.0 +winding_none_zero
		(sym-paths (second (elem-get *symbols* (find "comment" sy_names))) 1.15 +join_round +cap_round)))
(assert-list-eq "where the tail of comment leaves its dot is filled, and its other dot is" '(255 255) (map (const sy-pixel) '(104 96) '(126 60)))

;what is in the repo is what the system makes now
(each (lambda ((file radius joint cap))
		(assert-true (cat file " is the font the symbols make")
			(eql (load file) (sym-font *symbols* radius joint cap))))
	*sym_themes*)
;a checkout on Windows may have a return before each end of line, the
;names are what is held to
(assert-true "lib/consts/symbols.inc is the names the symbols make"
	(eql (join (split (load "lib/consts/symbols.inc") "\r") "") (sym-names-text)))
