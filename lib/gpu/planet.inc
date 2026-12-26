;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Planets of a name: what a planet is, (planet-of name), one of nine
; kinds, an Earth, a gas giant, a ringed one, a machine, a desert, lava,
; ice, a bare moon or one of rock, the four colours that is made of, its
; air's two, and its rings if it has them; and its maps, (planet-maps),
; baked the once by shaders/planet_bake.shader and kept, cache/planets/,
; for shaders/planet.shader to draw it by, in an app's sky or on a globe,
; of the inputs (planet-look-vals) gives, its rings by
; shaders/planet_rings.shader, (planet-ring-vals). The same name is the
; same planet to every app, anywhere.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "././math/random.inc")
(import "././files/cache.inc")
(import "./kernel.inc")

;the kinds, shaders/planet_bake.shader's planet_kind; what a planet is; and
;its maps, its colours, what it is and its clouds, its three great storms,
;the longitude of what it has that is to be seen, or :nil, and how many
;pixels wide and high each map is
(enums +planet 0
	(enum earth giant machine desert lava ice moon rocky ringed))
(enums +globe 0
	(enum kind tints air_high air_low rings))
(enums +planet_maps 0
	(enum colour info cloud storms facing pixels))

;module
(env-push)

(import "gui/lisp.inc")

(defq +planet_hundred (n2d 100)
	planet_rgb (lambda (&rest rows) (map (# (apply (const doubles) (map (# (/ (n2d %0) +planet_hundred)) %0))) rows))
	;of each kind how many in a hundred planets are it, its air lit by a
	;high sun and a low one, and the sets of four colours it may be of,
	;hundredths red, green and blue
	*planet_kinds* (list
		(list 26 (planet_rgb '(30 55 100) '(100 42 12)) (list (planet_rgb '(0 0 0) '(0 0 0) '(0 0 0) '(0 0 0))))
		(list 24 (planet_rgb '(85 68 45) '(100 45 18)) (list
			;Jupiter's cream and rust, its red storms
			(planet_rgb '(84 72 55) '(56 29 15) '(95 91 84) '(76 20 9))
			(planet_rgb '(92 60 34) '(62 20 14) '(98 88 72) '(84 12 8))
			(planet_rgb '(22 44 78) '(10 17 52) '(78 90 97) '(88 34 22))
			(planet_rgb '(80 66 38) '(50 34 20) '(94 88 68) '(70 26 14))
			(planet_rgb '(56 30 60) '(27 12 44) '(94 76 82) '(94 48 20))
			(planet_rgb '(20 56 54) '(8 27 40) '(84 94 82) '(90 40 26))
			(planet_rgb '(88 52 48) '(48 18 38) '(98 84 78) '(80 14 26))))
		(list 14 (planet_rgb '(40 52 60) '(80 44 20)) (list
			(planet_rgb '(30 32 35) '(12 13 15) '(46 47 48) '(50 28 14))
			(planet_rgb '(36 31 25) '(15 12 9) '(54 47 36) '(20 34 38))))
		(list 12 (planet_rgb '(85 55 36) '(40 48 72)) (list
			(planet_rgb '(62 30 14) '(74 46 26) '(24 13 9) '(90 88 86))
			(planet_rgb '(74 60 36) '(84 74 54) '(38 27 17) '(92 91 88))))
		(list 8 (planet_rgb '(70 30 12) '(100 26 6)) (list
			(planet_rgb '(7 6 6) '(20 17 16) '(100 32 4) '(100 74 24))))
		(list 8 (planet_rgb '(45 68 92) '(90 55 48)) (list
			(planet_rgb '(80 86 91) '(46 63 76) '(46 26 17) '(26 44 60))
			(planet_rgb '(74 84 82) '(32 56 60) '(28 34 26) '(18 38 46))))
		(list 8 (planet_rgb '(0 0 0) '(0 0 0)) (list
			(planet_rgb '(62 61 58) '(25 25 27) '(88 87 84) '(46 44 41))))
		;none by itself: some of the deserts and the moons are it, (planet-of)
		(list 0 (planet_rgb '(34 22 16) '(22 26 36)) (list
			(planet_rgb '(56 33 21) '(72 49 32) '(27 17 13) '(90 88 86))
			(planet_rgb '(54 48 41) '(70 64 54) '(24 21 20) '(86 88 90))
			(planet_rgb '(44 38 40) '(64 52 46) '(20 17 21) '(84 86 90))))
		;nor is this: some of the giants are it, pale and calm, with rings
		(list 0 (planet_rgb '(84 74 56) '(96 54 24)) (list
			;Saturn's butter and straw
			(planet_rgb '(86 76 55) '(66 52 33) '(95 90 76) '(70 44 25))
			(planet_rgb '(62 80 86) '(40 60 74) '(86 95 96) '(84 88 92))
			(planet_rgb '(84 66 60) '(60 40 40) '(95 86 80) '(66 30 26))
			(planet_rgb '(74 78 60) '(50 56 40) '(92 94 80) '(76 62 34))
			(planet_rgb '(72 68 82) '(48 44 62) '(92 88 96) '(80 60 66))
			(planet_rgb '(88 66 38) '(64 42 24) '(96 86 64) '(72 32 16)))))
	;how many giants in a hundred are ringed, and how many deserts and moons
	;are of rock; the colours the rings may be, light and dark
	+planet_ringed_most (n2d 45) +planet_rocky_most (n2d 40)
	*planet_rings* (list (planet_rgb '(88 78 60) '(42 33 24)) (planet_rgb '(84 86 90) '(38 40 47)) (planet_rgb '(90 68 54) '(45 26 22))
		(planet_rgb '(80 80 70) '(34 38 32)) (planet_rgb '(94 90 82) '(52 40 34)))
	;the size of a map, pixels, if an app does not say, how many bytes of
	;them are kept, and what they are made by
	+planet_map_size ''(4096 2048) +planet_keep (* 256 1024 1024)
	+planet_bake "lib/gpu/shaders/planet_bake.shader" +moon_map "lib/gpu/data/moon.cpm"
	*planet_sources* (list +planet_bake "lib/gpu/shaders/noise.shader" "lib/gpu/planet.inc" +moon_map)
	;how far each of its three great storms goes from its middle, radians
	*storm_radii* (list (const (n2d 0.32)) (const (n2d 0.26)) +double_1/5)
	;no rings, as the shader has them
	*rings_none* (list (doubles +double_0 +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0) (doubles +double_0 +double_0 +double_0)))

;names that say what planet they are, three of the sun's own
(defq *planet_named* (list (list "jupiter" +planet_giant) (list "saturn" +planet_ringed) (list "mars" +planet_rocky)))

(defun planet-named (name)
	; (planet-named name) -> :nil | kind
	;the kind of planet a name says it is, *planet_named*
	(defq key (rnd-name-key name))
	(some (# (if (eql key (rnd-name-key (first %0))) (second %0))) *planet_named*))

(defun planet-rings (picks)
	; (planet-rings (from to look)) -> (ring light dark)
	;a planet's rings, by three picks, as the shader has them: from and to,
	;in its radii, where in the noise, and how thick, and their colours
	(bind '(from to look) picks)
	(cat (list (doubles (+ (const (n2d 1.22)) (* from +double_1/5)) (+ (const (n2d 1.95)) (* to (const (n2d 0.4)))) (* look +planet_hundred) (- +double_1 (* from (const (n2d 0.3))))))
		(elem-get *planet_rings* (n2i (* look (n2d (length *planet_rings*)))))))

(defun planet-row (kind &optional picks)
	; (planet-row kind [picks]) -> planet
	;a planet of a kind, by four picks, its colours and the rings of one
	;that has them; with none, as the first of its kind there was
	(setd picks (list +double_0 +double_1/10 +double_1/2 +double_1/10))
	(bind '(& (high low) tints) (elem-get *planet_kinds* kind))
	(list kind (elem-get tints (n2i (* (first picks) (n2d (length tints))))) high low
		(if (= kind +planet_ringed) (planet-rings (rest picks)))))

(defun planet-picks (name)
	; (planet-picks name) -> (pick ...)
	;the eight picks of a name its planet is by, two of them, the second
	;and the fourth, for an app to say by what else there is at it
	(rnd-picks (rnd-name-seed (cat name " world")) 8))

(defun planet-of (name)
	; (planet-of name) -> planet
	;the planet of a name, +globe, the same for anyone given it, but those
	;named for what they are, *planet_named*
	(cond
		((defq kind (planet-named name)) (planet-row kind))
		(:t (defq picks (planet-picks name) at (n2i (* (first picks) +planet_hundred)) kind 0)
			(while (>= at (first (elem-get *planet_kinds* kind)))
				(setq at (- at (first (elem-get *planet_kinds* kind))) kind (inc kind)))
			;some of a kind are one of another by one more pick
			(defq turned (* (last picks) +planet_hundred))
			(cond
				((and (= kind +planet_giant) (< turned +planet_ringed_most)) (setq kind +planet_ringed))
				((and (find kind (list +planet_desert +planet_moon)) (< turned +planet_rocky_most)) (setq kind +planet_rocky)))
			(planet-row kind (cat (slice picks 2 3) (slice picks 4 7))))))

(defun planet-bake (w h vals)
	; (planet-bake w h ((name val) ...)) -> str
	;a planet's map, w by h pixels, 4 bytes each, of its inputs: the bake
	;made a kernel and run over the map, on the GPU if this machine has one
	;and builds it in a while, else on the CPU
	;the CPU's made only if it is to be run
	(defq program (shader-pixel-kernel +planet_bake) out (str-alloc (* w h +int_size)) kernel (shader-gpu-kernel-tried program))
	(shader-run program (unless kernel (shader-vp-kernel program)) kernel
		(cat vals (list (list 'map_pixels (doubles (n2d w) (n2d h)))
			(list 'tile_x 0) (list 'tile_y 0) (list 'tile_w w) (list 'tile_top h)))
		0 (* w h) (list (third (shader-texture (getf (canvas-load +moon_map +load_flag_noswap) +canvas_pixmap 0))) out) w)
	out)

(defun planet-map (key layer vals size &optional say)
	; (planet-map key layer ((name val) ...) (w h) [say]) -> canvas
	;a planet's map of its key and its inputs, its colours, layer 0, what it
	;is, layer 1, or its clouds, layer 2, made the once and kept, (say)
	;called first if it is to be made; a picture for its texture, its pixels
	;in shared memory if the host has it, so the GPU's task and the nodes
	;that draw a strip each can read them
	(bind '(w h) size)
	(defq pixels (cache-made "planets" (cat "planet " (str layer) " " (str w) " " (str h) " " key) *planet_sources*
			(# (if say (say)) (planet-bake w h (cat vals (list (list 'layer (n2d layer)))))) +planet_keep)
		canvas (ifn (canvas-shared w h 1) (Canvas w h 1)))
	(pixmap-read (getf canvas +canvas_pixmap 0) (string-stream pixels) 32)
	(. canvas :swap +swap_write))

(defun planet-looks (name planet)
	; (planet-looks name planet) -> (vals storms facing)
	;what a name's planet is baked by, the bake's inputs: where in the
	;noise, its sea from 50 to 55 hundredths of it, how red its deserts, and
	;its three great storms, each 10 to 30 degrees north or south, a third
	;of the way round from the last, give or take, so none is in another;
	;the storms, a way out and a radius each; and the longitude of a giant's
	;greatest, or of the canyon of one of rock, which does not turn, so an
	;app can have it on the side that is seen. By 15 picks of the name, the
	;first four an app's own, for where it is seen from
	(bind '(& & & & wx wy wz sea red &rest picks) (rnd-picks (rnd-name-seed name) 15))
	(bind '(kind tints & & rings) planet)
	(defq storms (list) facing :nil
		vals (list (list 'world_at (nums-scale (doubles wx wy wz) (const (n2d 200))))
			(list 'sea_level (+ +double_1/2 (* sea +double_1/20))) (list 'desert_red red) (list 'planet_kind (n2d kind))
			;one with rings the calmer
			(list 'wild (if rings +double_1/5 +double_1))))
	(each (# (push vals (list %0 %1))) '(tint0 tint1 tint2 tint3) tints)
	(each (lambda (name radius)
			(defq at (* (!) 2) lat (* (+ (const (n2d 0.17)) (* (const (n2d 0.35)) (elem-get picks at)))
					(if (< (elem-get picks (inc at)) +double_1/2) +double_1 +double_-1))
				lon (* +double_2pi (+ (second picks) (* (n2d (!)) (const (/ +double_1 (n2d 3))))
					(* (const (n2d 0.15)) (elem-get picks (inc at))))))
			(defq way (doubles (* (cos lat) (sin lon)) (sin lat) (* +double_-1 (cos lat) (cos lon))))
			(and (= (!) 0) (find kind (list +planet_giant +planet_ringed +planet_rocky)) (setq facing lon))
			(push vals (list name way))
			(push storms (cat way (doubles radius))))
		'(storm0 storm1 storm2) *storm_radii*)
	(list vals storms facing))

(defun planet-maps (name planet &optional say size)
	; (planet-maps name planet [say (w h)]) -> maps
	;the maps of a name's planet, +planet_maps, kept, and by who asks for it
	;first, (say) called before each that is to be made; so big, twice as
	;wide as high, for one seen small or many of them, +planet_map_size if not said
	(setd size +planet_map_size)
	(bind '(vals storms facing) (planet-looks name planet))
	(defq key (cat (rnd-name-key name) " " (str (first planet)) " " (str (second planet))))
	(list (planet-map key 0 vals size say) (planet-map key 1 vals size say) (planet-map key 2 vals size say) storms facing size))

(defun planet-look-vals (planet maps)
	; (planet-look-vals planet maps) -> ((name val) ...)
	;the inputs of shaders/planet.shader that are the planet's own: its
	;storms, its air's colours and its maps' sizes. The rest are the app's:
	;its pole, its meridian, the time of its clouds, and the sun
	(defq pixels (apply (const doubles) (map (const n2d) (elem-get maps +planet_maps_pixels))))
	(cat (map (const list) '(storm0 storm1 storm2) (elem-get maps +planet_maps_storms))
		(list (list 'air_blue (elem-get planet +globe_air_high)) (list 'air_red (elem-get planet +globe_air_low))
			(list 'planet_pixels pixels) (list 'cloud_pixels pixels))))

(defun planet-ring-vals (planet)
	; (planet-ring-vals planet) -> ((name val) ...)
	;the inputs of shaders/planet_rings.shader that are the planet's own,
	;of one with no rings as well
	(map (const list) '(ring ring_light ring_dark) (ifn (elem-get planet +globe_rings) *rings_none*)))

;module
(export-symbols '(*planet_kinds* *planet_rings* *planet_named* *planet_sources* *storm_radii* *rings_none*
	planet-named planet-row planet-picks planet-of planet-bake planet-looks planet-maps planet-look-vals planet-ring-vals))
(env-pop)
