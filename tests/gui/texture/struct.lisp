(report-header "Texture fields: its handle and its size, where the struct says they are")
;nothing before it, so what it needs and does not import is an error here
(import "gui/texture/struct.inc")
(import "gui/texture/lisp.inc")
(import "gui/font/lisp.inc")

(defq te_font (create-font "fonts/Hack-Regular.ctf" 31) te_wide (font-sym-texture te_font 'wide-as-this))
(assert-list-eq "the fields of a texture, its handle, then its width and its height" (cat (texture-metrics te_wide)) (getf-> te_wide (+texture_handle 0) (+texture_width 0) (+texture_height 0)))
