(import "class/obj/struct.inc")

(structure +pixmap +obj_size
	(int type)
	(ptr texture)
	(uint width height stride)
	;the pixels. They follow the object, or they are the block of a buf,
	;shared memory that other nodes of this machine can draw on, and buf
	;is 0 if they are not
	(pubyte data)
	(ptr buf)
	(align)
	(offset pixels))

;the type of a pixmap: its pixels are 32 bits each, alpha, red, green and
;blue, and below 0 they are premultiplied, each by the alpha
(defq +pixmap_type_argb 32 +pixmap_type_premul -32)

;upload modes
(enums +pixmap_mode 0
	(enum normal glyph greyscale))
