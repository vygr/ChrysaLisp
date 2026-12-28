(report-header "Font bindings: what each gives, and what each will not take")
;nothing before it, so what it needs and does not import is an error here
(import "gui/font/lisp.inc")

(defq fl_font (create-font "fonts/Hack-Regular.ctf" 12))
(assert-list-eq "a font says its file and its size" '("fonts/Hack-Regular.ctf" 12) (font-info fl_font))
(defq fl_ranges (font-glyph-ranges fl_font))
(assert-true "it says the runs of characters it has, a start and an end each, in order"
	(and (nums? fl_ranges) (nempty? fl_ranges) (even? (length fl_ranges))
		(every (const <=) (most fl_ranges) (rest fl_ranges))))
(assert-true "all that can be typed but the space are in them"
	(every (lambda (c) (some (# (and (even? (!)) (<= %0 c %1))) (most fl_ranges) (rest fl_ranges))) '(33 65 97 126)))
(assert-true "a path is fixeds, an x and a y each" (every (# (and (fixeds? %0) (even? (length %0))))
		(font-glyph-paths fl_font "ab")))

(assert-error "a name that is a number" (create-font 12 12) "(create-font name pixels) wrong_types")
(assert-error "a size that is not" (create-font "fonts/Hack-Regular.ctf" "12") "(create-font name pixels) wrong_types")
(assert-error "no size" (create-font "fonts/Hack-Regular.ctf") "(create-font name pixels) wrong_types")
(assert-error "the name of a font for one, asked of what it is" (font-info "fonts/Hack-Regular.ctf") "(font-info font) wrong_types")
(assert-error "of its runs" (font-glyph-ranges "Hack") "(font-glyph-ranges font) wrong_types")
(assert-error "of the room of a text" (font-glyph-bounds :nil "a") "(font-glyph-bounds font str) wrong_types")
(assert-error "a text that is a number" (font-glyph-bounds fl_font 65) "(font-glyph-bounds font str) wrong_types")
(assert-error "the paths of one" (font-glyph-paths fl_font 65) "(font-glyph-paths font str) wrong_types")
(assert-error "a texture is of a symbol, not a str" (font-sym-texture fl_font "a") "(font-sym-texture font sym) wrong_types")
