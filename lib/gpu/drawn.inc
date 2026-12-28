;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; How a child drew its part of a frame, names only, what it answers with
; and ./render_farm.inc goes by: a strip's, ./tris.inc, and a tile's of
; the GPU, ./shade.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;none, the child could do neither of the others; on the app's pixels, to be
;shown by a (:swap); or by the GPU straight into the texture of the app's
;canvas, to be shown as that is
(enums +drawn 0
	(enum none pixels texture))
