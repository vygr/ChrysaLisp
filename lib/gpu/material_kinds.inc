;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a thing may be made of, names only, that the palette of materials,
; ./materials.inc, and the shader that draws them, ./shaders/material.shader,
; both say.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the kinds a material is of: only its colour; wood, its rings and its fibres; stone with veins;
;stone in clouded bands; stone of grains; metal; metal that is brushed; metal beaten; what is clear,
;smooth and in facets; pearl; and what gives light
(enums +material 0
	(enum plain wood veined banded grained)
	(group metallic (enum metal brushed hammered))
	(group seen_through (enum clear cut))
	(enum pearl lit))

;what of a byte is 1: how slow light is in what is clear, and how big the grain is
(defq +material_slow_1 100 +material_grain_1 32)
