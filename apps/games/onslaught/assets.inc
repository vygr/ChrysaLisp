;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; onslaught graphical assets manager
; preloads, resizes, and caches all
; image canvases in global variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defq
	; non-directional image canvases
	*img_ascii* :nil *img_blocks1* :nil *img_blocks2* :nil *img_blocks3* :nil
	*img_buttons* :nil *img_campain* :nil *img_panel* :nil
	*img_frm_16x16* :nil *img_frm_16x32* :nil *img_frm_16x64* :nil
	*img_frm_32c32* :nil *img_frm_64x64* :nil
	; directional image canvases (_l and _r)
	*img_fanatic_l* :nil *img_fanatic_r* :nil
	*img_frm_16x16_l* :nil *img_frm_16x16_r* :nil
	*img_frm_32c32_l* :nil *img_frm_32c32_r* :nil
	*img_frm_32x16_l* :nil *img_frm_32x16_r* :nil
	*img_frm_32x32_l* :nil *img_frm_32x32_r* :nil
	*img_frm_64x32_l* :nil *img_frm_64x32_r* :nil
	*img_frm_64x64_l* :nil *img_frm_64x64_r* :nil
	; its recordings, of the app's sfx/, by what each is called
	*sounds* :nil +recordings ''((:boar "boar") (:clash1 "clash1") (:clash2 "clash2") (:death1 "death1") (:death2 "death2") (:drip "drip") (:explode "explode") (:hooves "hooves")
		(:horse "horse") (:out "out") (:roar "roar") (:spell "spell") (:throw "throw") (:twang1 "twang1") (:twang2 "twang2")))

(defun flip-canvas (c)
	; (flip-canvas canvas) -> canvas
	; creates a horizontally flipped right-facing copy of a left-facing canvas
	; the copy is only ever shown, so its pixmap is freed, and then that of
	; the canvas it was made from
	(when c
		(defq pix (getf c +canvas_pixmap 0)
			flipped (.-> (Canvas (getf pix +pixmap_width 0) (getf pix +pixmap_height 0))
				(:flip_x c) (:swap +swap_flag_free)))
		(. c :free)
		flipped))

(defun load-scaled-image (rel_path zoom &optional keep mode)
	; (load-scaled-image rel_path zoom [keep mode]) -> canvas
	; loads an image from disk and resizes to the specified zoom level
	; the image is only ever shown, so its pixmap is freed once it is a
	; texture, unless it is kept to make a flipped copy from
	; the mode is the +pixmap_mode of the texture, normal if not given
	(defq c (canvas-load (cat *app_root* rel_path) +load_flag_noswap)
		flags (+ (ifn mode +pixmap_mode_normal) (if keep 0 +swap_flag_free)))
	(ifn (and c (/= zoom 1)) (. c :swap flags)
		(defq pix (getf c +canvas_pixmap 0))
		(.-> (Canvas (* (getf pix +pixmap_width 0) zoom) (* (getf pix +pixmap_height 0) zoom))
			(:resize c) (:swap flags))))

(defun load-cpm-assets (zoom)
	; (load-cpm-assets zoom)
	; loads and caches all assets at the given zoom level, generating _r counterparts
	; each _r is made straight after its _l, so only one pair of pixmaps is held at a time
	; the ascii font is white on nothing, and is drawn in a color, so it is a
	; glyph texture, as the glyphs of a font are, its alpha alone, tinted by
	; every GUI driver. What is not a character is not drawn, there is no
	; black square behind each one
	(setq *img_ascii* (load-scaled-image "image/ascii.cpm" zoom :nil +pixmap_mode_glyph)
		*img_blocks1* (load-scaled-image "image/blocks1.cpm" zoom)
		*img_blocks2* (load-scaled-image "image/blocks2.cpm" zoom)
		*img_blocks3* (load-scaled-image "image/blocks3.cpm" zoom)
		*img_buttons* (load-scaled-image "image/buttons.cpm" zoom)
		*img_campain* (load-scaled-image "image/campain.cpm" zoom)
		*img_frm_16x16* (load-scaled-image "image/frm_16x16.cpm" zoom)
		*img_frm_16x32* (load-scaled-image "image/frm_16x32.cpm" zoom)
		*img_frm_16x64* (load-scaled-image "image/frm_16x64.cpm" zoom)
		*img_frm_32c32* (load-scaled-image "image/frm_32c32.cpm" zoom)
		*img_frm_64x64* (load-scaled-image "image/frm_64x64.cpm" zoom)
		*img_fanatic_l* (load-scaled-image "image/fanatic_l.cpm" zoom :t)
		*img_fanatic_r* (flip-canvas *img_fanatic_l*)
		*img_frm_16x16_l* (load-scaled-image "image/frm_16x16_l.cpm" zoom :t)
		*img_frm_16x16_r* (flip-canvas *img_frm_16x16_l*)
		*img_frm_32c32_l* (load-scaled-image "image/frm_32c32_l.cpm" zoom :t)
		*img_frm_32c32_r* (flip-canvas *img_frm_32c32_l*)
		*img_frm_32x16_l* (load-scaled-image "image/frm_32x16_l.cpm" zoom :t)
		*img_frm_32x16_r* (flip-canvas *img_frm_32x16_l*)
		*img_frm_32x32_l* (load-scaled-image "image/frm_32x32_l.cpm" zoom :t)
		*img_frm_32x32_r* (flip-canvas *img_frm_32x32_l*)
		*img_frm_64x32_l* (load-scaled-image "image/frm_64x32_l.cpm" zoom :t)
		*img_frm_64x32_r* (flip-canvas *img_frm_64x32_l*)
		*img_frm_64x64_l* (load-scaled-image "image/frm_64x64_l.cpm" zoom :t)
		*img_frm_64x64_r* (flip-canvas *img_frm_64x64_l*)
		*img_panel* (load-scaled-image "image/panel.cpm" zoom)))

(defun unload-wav-assets ()
	; (unload-wav-assets)
	; lets go of all the recordings
	(if *sounds* (. *sounds* :close))
	(setq *sounds* :nil))

(defun load-wav-assets ()
	; (load-wav-assets)
	; loads all the recordings
	(setq *sounds* (Sounds +recordings (cat *app_root* "sfx/"))))
