;;;;;;;;;;;;;;;;
; argb constants
;;;;;;;;;;;;;;;;

(defq
	+argb_black 0xff000000
	+argb_white 0xffffffff
	+argb_blue 0xff0000ff
	+argb_green 0xff00ff00
	+argb_red 0xffff0000
	+argb_cyan 0xff00ffff
	+argb_yellow 0xffffff00
	+argb_magenta 0xffff00ff

	+argb_grey1 0xff101010
	+argb_grey2 0xff202020
	+argb_grey3 0xff303030
	+argb_grey4 0xff404040
	+argb_grey5 0xff505050
	+argb_grey6 0xff606060
	+argb_grey7 0xff707070
	+argb_grey8 0xff808080
	+argb_grey9 0xff909090
	+argb_grey10 0xffa0a0a0
	+argb_grey11 0xffb0b0b0
	+argb_grey12 0xffc0c0c0
	+argb_grey13 0xffd0d0d0
	+argb_grey14 0xffe0e0e0
	+argb_grey15 0xfff0f0f0

	+argb_green6 0xff006000

	+argb_orange 0xffffa500
	+argb_steel 0xff66a2d4
	+argb_marker_yellow 0xfffffdaf)

(defun rgb-argb (rgb &optional a)
	; (rgb-argb (r g b) [a]) -> argb
	;a colour of three doubles, 0 to 1, a part past either end held there, and
	;how solid it is, all of it if not said
	(reduce (# (+ (<< %0 8) (max 0 (min 255 (n2i (* %1 (const (n2d 255)))))))) rgb
		(if a (max 0 (min 255 (n2i (* a (const (n2d 255)))))) 255)))
