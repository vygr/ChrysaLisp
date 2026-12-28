(report-header "Texture fields: its handle and its size, where the struct says they are")
;nothing before it, so what it needs and does not import is an error here
(import "gui/texture/struct.inc")
(import "gui/texture/lisp.inc")
(import "gui/font/lisp.inc")

(defq te_font (create-font "fonts/Hack-Regular.ctf" 31) te_wide (font-sym-texture te_font 'wide-as-this)
	te_narrow (font-sym-texture te_font 'i))
(each (lambda (name texture text)
		(assert-list-eq (cat "the fields of a texture, " name) (font-glyph-bounds te_font text)
			(getf-> texture (+texture_width 0) (+texture_height 0)))
		(assert-eq (cat "and its handle, " name) (first (texture-metrics texture)) (getf texture +texture_handle 0)))
	'("a wide one" "a narrow one") (list te_wide te_narrow) '("wide-as-this" "i"))
