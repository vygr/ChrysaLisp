(report-header "Texture: its handle and its size, as a view is given it")
;nothing before it, so what it needs and does not import is an error here
(import "gui/texture/lisp.inc")
(import "gui/font/lisp.inc")

(defq tl_font (create-font "fonts/OpenSans-Regular.ctf" 23) tl_texture (font-sym-texture tl_font 'texture)
	tl_size (font-glyph-bounds tl_font "texture"))
(bind '(tl_handle &rest tl_metrics) (texture-metrics tl_texture))
(assert-list-eq "its size, after its handle, the host's, a number, and after itself, for a blit" (list tl_size :t (cat (list tl_texture) tl_size))
	(list tl_metrics (/= tl_handle -1) (texture-sized tl_texture)))
