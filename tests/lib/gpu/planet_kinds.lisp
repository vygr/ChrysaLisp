(report-header "GPU: the kinds of planet and its maps, the same to Lisp and to the shader that bakes them")

(import "lib/gpu/planet_kinds.inc")
(import "./shaders/shade_kit.inc")

(assert-list-eq "a shader has each by the number Lisp has"
	(list +planet_earth +planet_giant +planet_machine +planet_desert +planet_lava +planet_ice +planet_moon +planet_rocky +planet_ringed
		+planet_maps_colour +planet_maps_info +planet_maps_cloud)
	(sk-numbers "lib/gpu/planet_kinds.inc" '("+planet_earth" "+planet_giant" "+planet_machine" "+planet_desert" "+planet_lava"
		"+planet_ice" "+planet_moon" "+planet_rocky" "+planet_ringed" "+planet_maps_colour" "+planet_maps_info" "+planet_maps_cloud")
		"tests/scratch/gpu_planet_kinds.shader"))
;the shader asks for one from a giant on, an Earth is what is left; and for a
;layer from the clouds, then from what it is, its colours what is left
(assert-list-eq "an Earth is before the rest, a planet's maps are the layers the shader makes, in its order, then what else is kept of one" '(:t :t) (list
	(< +planet_earth +planet_giant)
	(< +planet_maps_colour +planet_maps_info +planet_maps_cloud +planet_maps_storms)))
