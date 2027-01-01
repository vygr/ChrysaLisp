;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a map of the shade is, as lib/gpu/shadows.inc says it and the
; pixel shader, lib/gpu/shaders/shadow_slot.shader, is told it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how the edge of a shade is read off a map: soft over one of its pixels,
;of four reads; over three, of sixteen; or dithered over three, of four
;reads turned each pixel its own way, and turned on each sub-frame and
;each frame as well, so their mean is as soft as the sixteen
(enums +shadow_soft 0
	(enum one three dither))
