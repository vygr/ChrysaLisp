;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The kinds of planet and the maps of one, names only, for ./planet.inc,
; that says which, and ./shaders/planet_bake.shader, that makes it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(enums +planet 0
	(enum earth giant machine desert lava ice moon rocky ringed))

;what a planet's maps are: its colours, what it is and its clouds, the
;layers the shader makes; its three great storms, the longitude of what it
;has that is to be seen, or :nil, and how many pixels wide and high each is
(enums +planet_maps 0
	(enum colour info cloud storms facing pixels))
