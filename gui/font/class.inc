(include "class/obj/class.inc")
(include "./struct.inc")

(def-class :font :obj
	(dec-method :vtable gui/font/vtable)
	(dec-method :open gui/font/open :static (:r0 :r1) (:r0))
	(dec-method :create gui/font/create :static (:r0 :r1 :r2) (:r0))
	(dec-method :init gui/font/init :static (:r0 :r1 :r2 :r3 :r4) (:r0 :r1))
	(dec-method :flush gui/font/flush)
	(dec-method :sym_texture gui/font/sym_texture :static (:r0 :r1) (:r0 :r1))
	(dec-method :ascii_textures gui/font/ascii_textures :static (:r0) (:r0 :r1))
	(dec-method :get_metrics gui/font/get_metrics :static (:r0) (:r0 :r1 :r2 :r3))
	(dec-method :glyph_data gui/font/glyph_data :static (:r0 :r1) (:r0 :r1))
	(dec-method :glyph_ranges gui/font/glyph_ranges :static (:r0) (:r0 :r1))
	(dec-method :glyph_info gui/font/glyph_info :static (:r0 :r1) (:r0 :r1))
	(dec-method :glyph_paths gui/font/glyph_paths :static (:r0 :r1) (:r0 :r1 :r2 :r3))
	(dec-method :glyph_bounds gui/font/glyph_bounds :static (:r0 :r1) (:r0 :r1 :r2))
	(dec-method :deinit gui/font/deinit :final)
	(dec-method :lisp_create gui/font/lisp_create :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_info gui/font/lisp_info :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_glyph_ranges gui/font/lisp_glyph_ranges :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_glyph_paths gui/font/lisp_glyph_paths :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_glyph_bounds gui/font/lisp_glyph_bounds :static (:r0 :r1) (:r0 :r1))
	(dec-method :lisp_texture gui/font/lisp_texture :static (:r0 :r1) (:r0 :r1)))

;the most of the textures of text that are kept, in pixels, 4 bytes each: more
;than a screen of it. By how many there are a line of a game's status is no more
;than a letter, and 2048 of those are hundreds of MB
(defcvar 'font_max_cache (* 16 1024 1024))
