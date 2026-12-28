(report-header "Texture: its handle and its size, as a view is given it")
;nothing before it, so what it needs and does not import is an error here
(import "gui/texture/lisp.inc")
(import "gui/font/lisp.inc")

(defq tl_font (create-font "fonts/OpenSans-Regular.ctf" 23) tl_texture (font-sym-texture tl_font 'texture)
	tl_size (font-glyph-bounds tl_font "texture"))
(assert-list-eq "its size, after its handle" tl_size (rest (texture-metrics tl_texture)))
(assert-true "which is the host's, a number" (num? (first (texture-metrics tl_texture))))
(assert-list-eq "and after itself, for a blit" (cat (list tl_texture) tl_size) (texture-sized tl_texture))
(assert-eq "the very one, not its handle" tl_texture (first (texture-sized tl_texture)))
