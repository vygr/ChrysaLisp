;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What the natives of lib/image, lib/image/lisp.vp, and the Lisp that
; calls them agree on, for VP and for Lisp, and the header a .cpm and a
; .flm both have
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;what a PNG says a pixel is, its colour, by the standard's numbers
(defq +png_grey 0 +png_rgb 2 +png_palette 3 +png_grey_alpha 4 +png_rgba 6)

;how a row of a PNG was filtered, the byte before it: not, by the pixel to
;the left, by the one above, by half of both, or by Paeth's guess
(enums +png_filter 0
	(enum none sub up average paeth))

;what a scan of a progressive JPEG has, (jpg-prog-mcus): the first bits of
;the DCs or the next bit of each, or of a band of the ACs the same
(enums +jpg_scan 0
	(enum dc_first dc_next ac_first ac_next))

;the header of a CPM, lib/image/cpm.inc, and of a film, lib/media/flm.inc,
;and what its flags say the pixels are packed by
(bits +cpm_flag 0
	(bit rle lz4))

(structure +cpm 0
	(uint ident)		;ident .CPM or .FLM
	(uint flags)		;flags
	(uint version)		;version number
	(int type)			;image type
	(uint width)		;image w
	(uint height)		;image h
	(uint reserved_1))	;reserved 1, of a film its rate, hundredths of a frame a second
