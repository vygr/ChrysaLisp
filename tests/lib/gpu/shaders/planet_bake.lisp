(report-header "Shader planet_bake: a planet's maps, by the CPU")

(import "./shade_kit.inc")
(import "lib/gpu/kernel.inc")
(import "lib/gpu/planet_kinds.inc")

;tests/lib/gpu/planet.lisp bakes two of a name. A map 8 by 4, its rows 67 and
;22 degrees north and south, with a map of the moon that is all dark
(defq pb_w 8 pb_h 4 pb_prog (shader-pixel-kernel (sk-file "planet_bake")) pb_native (shader-vp-kernel pb_prog)
	pb_moon (str-alloc (* 512 256 +int_size)))
(defun pb-map (kind layer sea &optional tint)
	; (pb-map kind layer sea [tint]) -> ((red green blue) ...)
	(defq out (str-alloc (* pb_w pb_h +int_size)))
	(shader-vp-run pb_prog pb_native (shader-vp-frame pb_prog pb_native
			(cat (map (# (list %0 (ifn tint '(0.0 0.0 0.0)))) '(tint0 tint1 tint2 tint3))
				(list (list 'planet_kind (n2q kind)) (list 'layer (n2q layer)) (list 'sea_level sea)
					(list 'map_pixels (list (n2q pb_w) (n2q pb_h))) (list 'tile_w pb_w) (list 'tile_top pb_h))
				'((tile_x 0) (tile_y 0) (world_at (10.0 20.0 30.0)) (desert_red 0.0) (wild 1.0)
					(storm0 (0.0 0.6 0.8)) (storm1 (0.8 -0.6 0.0)) (storm2 (-0.8 0.0 -0.6)))))
		0 (* pb_w pb_h) (list pb_moon out))
	(map! (# (defq argb (get-uint out (* (!) +int_size)))
			(map (lambda (shift) (logand 0xff (>> argb shift))) '(16 8 0))) '() 0 (* pb_w pb_h)))
(defun pb-all? (pixels rgb)
	;is every pixel that colour, or one off it
	(every (# (every (# (<= (abs (- %0 %1)) 1)) %0 rgb)) pixels))

;a sea over the highest of its noise, and one under the least. What it is, is
;open water, a height of two parts, the sea's 127 and a half of 255
(defq pb_water (pb-map +planet_earth +planet_maps_info 2.0) pb_warm (slice pb_water pb_w (* 3 pb_w)))
(assert-list-eq "all sea, where it is warm open water, flat, and flat where it is ice, deep and blue" '(:t :t :t) (list
	(if (pb-all? pb_warm '(255 127 128)) :t)
	(if (every (# (<= 126 (second %0) 128)) pb_water) :t)
	(if (pb-all? (slice (pb-map +planet_earth +planet_maps_colour 2.0) pb_w (* 3 pb_w)) '(4 13 41)) :t)))
(assert-list-eq "all land has no open water, and is over the sea, a giant has no ground, nor water" '(:t :t) (list
	(if (every (lambda ((r g &ignore)) (and (= r 0) (> g 200)))
	(pb-map +planet_earth +planet_maps_info -1.0)) :t)
	(if (pb-all? (pb-map +planet_giant +planet_maps_info 0.5) '(0 127 128)) :t)))

;the worlds of four colours have no other
(defq pb_kinds (list +planet_machine +planet_desert +planet_lava +planet_ice +planet_moon +planet_rocky))
(assert-list-eq "a world of black tints is black, and of red ones red, no cloud where there is no air" '(:t :t :t) (list
	(if (every (# (pb-all? (pb-map %0 +planet_maps_colour 0.5) '(0 0 0))) pb_kinds) :t)
	(if (every (# (and (some (lambda ((r &ignore)) (> r 40)) %0) (every (lambda ((r g b)) (= 0 g b)) %0)))
	(map (# (pb-map %0 +planet_maps_colour 0.5 '(0.8 0.0 0.0))) pb_kinds)) :t)
	(if (every (# (every (lambda ((r g &ignore)) (= 0 r g)) (pb-map %0 +planet_maps_cloud 0.5)))
	(list +planet_giant +planet_machine +planet_moon)) :t)))
