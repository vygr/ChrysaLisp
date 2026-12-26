;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A planet, functions for a sky shader to import: where a pixel's way
; from the eye meets a ball, how much of the sun is seen past it, and
; the ball's face where the way meets it, its map, lit by the sun. All of it is
; in the planet's radii, from the eye, so the numbers stay small
; however far off it is: its middle a few radii away, its radius 1. No
; mesh, so it is the same at any distance, and drawn with the sky,
; behind all else; and its air, glowing round its edge, hazing its face,
; and dimming and reddening the sun as it sets behind it. No inputs, no
; main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/sphere.shader")
(import "lib/gpu/shaders/noise.shader")

;the planet's maps, of all of its globe, as sphere.shader has a map: its
;colours; what it is, its open water red, its land's height and
;mountains green and the steps between blue, sixteen bits, the alpha of
;a kernel's pixels being full on; and its clouds, two weathers of them,
;red and green, and its cities' lights blue
(deftexture planet_map)
(deftexture planet_info)
(deftexture planet_cloud)

;how high its clouds are, in its radii, high as a film has them, so their
;shadows are seen to fall away from them; how far round the globe its
;winds take them as they go from one weather to the other; how steep its
;land is drawn for its slopes, many times as steep as it is
;how far a great storm turns at its eye as its weather goes from one to
;the other, radians; how steep its clouds are drawn, as thick as they are
(defconst cloud_high 0.012 cloud_drift 0.025 relief 30.0 storm_turn 0.7 cloud_relief 2.2)

;how far along a way of length 1 from the eye it meets the ball, whose
;middle is c from the eye, or -1 if it does not
(defun planet_meet :float (:vec3 d c)
	(defq b (dot d c) h (- (* b b) (- (dot c c) 1.0)))
	(if (< h 0.0) (return -1.0))
	(- b (sqrt h)))

;how much of the sun is seen, the way to it of length 1: 0 behind the
;ball, 1 clear of it, soft over about the sun's own width
(defun planet_sun_seen :float (:vec3 sun c)
	(defq cc (dot c c) edge (sqrt (- 1.0 (/ 1.0 cc))) toward (/ (dot sun c) (sqrt cc)))
	(- 1.0 (ease (- edge 0.008) (+ edge 0.008) toward)))

;a place on the maps, of so many pixels, read smooth: a texture is read
;the one pixel a place is in, so the four round it are read and mixed by
;how near it is to each, as a GPU's linear filter. Across it goes round,
;as the globe does, down it stops at the poles. The four, u0 v0 u1 v1,
;and how near, (fract) of the place in pixels less a half
(defun planet_corners :vec4 (:vec2 uv pixels)
	(defq a (* (+ (floor (- (* uv pixels) (vec2 0.5))) (vec2 0.5)) (/ (vec2 1.0) pixels))
		step (/ (vec2 1.0) pixels) edge (* 0.5 (:y step)))
	(vec4 (fract (:x a)) (clamp (:y a) edge (- 1.0 edge))
		(fract (+ (:x a) (:x step))) (clamp (+ (:y a) (:y step)) edge (- 1.0 edge))))

;the height of the land at a place of the map, of so many pixels, smooth,
;its green the height and its blue the steps between
(defun planet_height :float (:vec2 uv pixels)
	(defq c (planet_corners uv pixels) f (fract (- (* uv pixels) (vec2 0.5))))
	(defq lh (mix (mix (:yz (texture planet_info (:xy c))) (:yz (texture planet_info (:zy c))) (:x f))
		(mix (:yz (texture planet_info (:xw c))) (:yz (texture planet_info (:zw c))) (:x f)) (:y f)))
	(+ (:x lh) (/ (:y lh) 255.0)))

;the way out of the land where it is n, tilted by its slopes, of how its
;height goes a pixel east and west and north and south of it, the east
;steps the shorter toward the poles; the sea is flat, so it is n there
(defun planet_slope :vec3 (:vec3 n pole :vec2 uv pixels)
	(defq step (/ (vec2 1.0) pixels) across (max (cos (* (- 0.5 (:y uv)) "3.1415927")) 0.15)
		east (normalize (cross n pole)) north (cross east n)
		ge (/ (- (planet_height (+ uv (vec2 (:x step) 0.0)) pixels) (planet_height (- uv (vec2 (:x step) 0.0)) pixels)) across)
		gn (- (planet_height (- uv (vec2 0.0 (:y step))) pixels) (planet_height (+ uv (vec2 0.0 (:y step))) pixels)))
	(normalize (- n (* relief (+ (* east ge) (* north gn))))))

;the planet's map of its clouds at a place of it, of so many pixels,
;smooth, its two weathers, red and green
(defun planet_cloud_in :vec2 (:vec2 uv pixels)
	(defq c (planet_corners uv pixels) f (fract (- (* uv pixels) (vec2 0.5))))
	(mix (mix (:xy (texture planet_cloud (:xy c))) (:xy (texture planet_cloud (:zy c))) (:x f))
		(mix (:xy (texture planet_cloud (:xw c))) (:xy (texture planet_cloud (:zw c))) (:x f)) (:y f)))

;a place of the map turned back round a great storm, s its middle, a way
;out as a place of the map is, and its radius, so far as it has turned in
;time t: most at its eye, none at its edge, the way a storm in its half of
;the globe turns, so what is read there has turned with it
(defun planet_swirl :vec3 (:vec3 p :vec4 s :float t)
	(defq r (acos (clamp (dot p (:xyz s)) -1.0 1.0)))
	(if (>= r (:w s)) (return p))
	(defq k (- 1.0 (/ r (:w s)))
		a (* storm_turn t k k (if (> (:y s) 0.0) -1.0 1.0)) ca (cos a) sa (sin a))
	(+ (* p ca) (* (cross (:xyz s) p) sa) (* (:xyz s) (dot (:xyz s) p) (- 1.0 ca))))

;how far a place of the map is from the great storms, 0 in one, 1 clear
;of them all: a storm holds its place against the wind, so both weathers
;have it where it is and its eye is seen the once
(defun planet_calm :float (:vec3 p :vec4 s0 s1 s2)
	(* (ease (* 0.4 (:w s0)) (:w s0) (acos (clamp (dot p (:xyz s0)) -1.0 1.0)))
		(ease (* 0.4 (:w s1)) (:w s1) (acos (clamp (dot p (:xyz s1)) -1.0 1.0)))
		(ease (* 0.4 (:w s2)) (:w s2) (acos (clamp (dot p (:xyz s2)) -1.0 1.0)))))

;a place of the map as a way out
(defun planet_way_of :vec3 (:vec2 uv)
	(defq lon (* (- (:x uv) 0.5) "6.2831853") lat (* (- 0.5 (:y uv)) "3.1415927"))
	(vec3 (* (cos lat) (sin lon)) (sin lat) (- (* (cos lat) (cos lon)))))

;a place of the map, blown back along its band's wind, wind, but where a
;great storm holds it, and turned back round each great storm, so far as
;time t has taken them
(defun planet_blown :vec2 (:vec2 uv :float wind t :vec4 s0 s1 s2)
	(defq p (planet_way_of (- uv (vec2 (* wind t (planet_calm (planet_way_of uv) s0 s1 s2)) 0.0))))
	(sphere_uv (planet_swirl (planet_swirl (planet_swirl p s0 t) s1 t) s2 t)))

;how cloudy a place of the map is, as the weather moves on a clock that
;goes 0 to 1 and round again: each weather blown along by the wind of its
;latitude, the trades to the west, the westerlies to the east, the
;easterlies round the poles, and each brought back to where it was as
;the other is seen, half a turn of the clock apart, so neither is
;stretched far and the clouds go on changing; its great storms turning
;as they go, s0 s1 s2
(defun planet_clouds :float (:vec2 uv pixels :float clock :vec4 s0 s1 s2)
	(defq lat (* (- 0.5 (:y uv)) "3.1415927") wind (* cloud_drift (- (cos (* 4.0 (abs lat)))))
		t0 (fract clock) t1 (fract (+ clock 0.5)))
	(mix (:x (planet_cloud_in (planet_blown uv wind t0 s0 s1 s2) pixels))
		(:y (planet_cloud_in (planet_blown uv wind t1 s0 s1 s2) pixels))
		(abs (- (* 2.0 t0) 1.0))))

;the way out of the clouds' tops where they are over n, tilted as they
;thicken and thin two pixels of their map east and west and north and
;south, so a thick wall of cloud is lit on its side to the sun and
;shaded on the other, the eye of a storm a well in it
(defun planet_cloud_slope :vec3 (:vec3 n pole :vec2 uv pixels :float clock :vec4 s0 s1 s2)
	(defq step (/ (vec2 2.0) pixels) across (max (cos (* (- 0.5 (:y uv)) "3.1415927")) 0.15)
		east (normalize (cross n pole)) north (cross east n)
		ge (/ (- (planet_clouds (+ uv (vec2 (:x step) 0.0)) pixels clock s0 s1 s2)
			(planet_clouds (- uv (vec2 (:x step) 0.0)) pixels clock s0 s1 s2)) across)
		gn (- (planet_clouds (- uv (vec2 0.0 (:y step))) pixels clock s0 s1 s2)
			(planet_clouds (+ uv (vec2 0.0 (:y step))) pixels clock s0 s1 s2)))
	(normalize (- n (* cloud_relief (+ (* east ge) (* north gn))))))

;the ball's face where its way out is n, seen along d, lit by the sun:
;in its own frame, pole its north and meridian the way out where its
;longitude is 0, which turns as it spins, east a quarter of the way round
;from it. Its maps of so many pixels, its clouds' of so many; its night side all but black, the
;edge of its day soft, its land lit as its slopes face the sun, a low sun
;picking out its mountains and coasts; and the sun's glint off its open water, a hot spot
;and a sheen round it, white with the sun high, gold with it low. Its
;clouds over it all, on the clock of its weather, its great storms s0 s1 s2, white, pink and gold
;as the sun sets on them, lit a little past the edge of day, being high,
;and as their tops face it, the thick of them the brighter;
;and their shadows on the ground and the sea, where the way to the sun
;from it goes up through them, long as the sun is low, so a storm's wall
;shades its eye. On its night side its cities' lights, warm,
;dimmed by the clouds over them, gone as day comes
(defun planet_face :vec3 (:vec3 n d sun pole meridian :vec2 pixels cloud_pixels :float clock :vec4 s0 s1 s2)
	(defq east (cross meridian pole)
		uv (sphere_uv (vec3 (dot n east) (dot n pole) (- (dot n meridian))))
		up_sun (dot sun n)
		shaded (normalize (+ n (* (- sun (* n up_sun)) (/ cloud_high (max up_sun 0.2)))))
		cloud (planet_clouds uv cloud_pixels clock s0 s1 s2)
		shade (- 1.0 (* 0.65 (planet_clouds (sphere_uv (vec3 (dot shaded east) (dot shaded pole) (- (dot shaded meridian)))) cloud_pixels clock s0 s1 s2)))
		c (planet_corners uv pixels) f (fract (- (* uv pixels) (vec2 0.5)))
		colour (mix (mix (:xyz (texture planet_map (:xy c))) (:xyz (texture planet_map (:zy c))) (:x f))
			(mix (:xyz (texture planet_map (:xw c))) (:xyz (texture planet_map (:zw c))) (:x f)) (:y f))
		water (mix (mix (:x (texture planet_info (:xy c))) (:x (texture planet_info (:zy c))) (:x f))
			(mix (:x (texture planet_info (:xw c))) (:x (texture planet_info (:zw c))) (:x f)) (:y f))
		cc (planet_corners uv cloud_pixels) cf (fract (- (* uv cloud_pixels) (vec2 0.5)))
		town (mix (mix (:z (texture planet_cloud (:xy cc))) (:z (texture planet_cloud (:zy cc))) (:x cf))
			(mix (:z (texture planet_cloud (:xw cc))) (:z (texture planet_cloud (:zw cc))) (:x cf)) (:y cf))
		l (dot n sun) ls (dot (planet_slope n pole uv pixels) sun)
		sunlit (* (ease -0.05 0.15 l) (max ls 0.0))
		nh (max (dot n (normalize (- sun d))) 0.0)
		glint (* water (ease 0.0 0.2 l) (+ (* 0.7 (pow nh 250.0)) (* 0.3 (pow nh 40.0)) (* 0.07 (pow nh 8.0)))))
	(mix (+ (* colour (+ 0.015 (* sunlit shade))) (* (vec3 1.6 1.1 0.55) town (ease 0.06 -0.1 l)) (* glint shade (mix (vec3 1.0 0.55 0.25) (vec3 1.0 0.95 0.85) (ease 0.05 0.35 l))))
		(* (mix (vec3 1.0 0.5 0.35) (vec3 0.95 0.96 1.0) (ease 0.0 0.3 l)) (+ 0.7 (* 0.3 cloud))
			(+ 0.01 (* (ease -0.12 0.2 l) (+ 0.25 (* 0.75 (max (dot (planet_cloud_slope n pole uv cloud_pixels clock s0 s1 s2) sun) 0.0))))))
		(* 0.95 cloud)))

;the air: how high it reaches, in the planet's radii, as it thins by e;
;how much it glows lit from in front and from behind. Its colours, lit by a
;high sun and by a low one, are given: an Earth's 0.3 0.55 1.0, blue, and 1.0
;0.42 0.12, red, and black a world of none
(defconst air_high 0.03
	air_bright 1.4 air_behind 5.0)

;the air lit at a place of its normal n: its colour and how bright, the
;sun high blue, low red, past the edge of day none, and brighter as the
;way d looks toward the sun, so a ring blazes round the planet with the
;sun behind it: its edge then past the edge of day, lit all the same, as
;a film would have it
(defun planet_air_lit :vec3 (:vec3 n d sun air_blue air_red)
	(defq l (dot n sun)
		toward (max (dot d sun) 0.0))
	(* (mix air_red air_blue (ease 0.0 0.35 l))
		(ease (- -0.25 (* 0.6 (pow toward 4.0))) 0.2 l)
		(+ air_bright (* air_behind (pow toward 6.0)))))

;the air seen past the planet's edge, along a way that misses it: as
;thick as the way comes near it, lit where it comes nearest
(defun planet_rim :vec3 (:vec3 d c sun air_blue air_red)
	(defq b (dot d c))
	(if (<= b 0.0) (return (vec3 0.0)))
	(defq q (- (* d b) c) h (- (length q) 1.0))
	(if (> h (* 8.0 air_high)) (return (vec3 0.0)))
	(* (planet_air_lit (normalize q) d sun air_blue air_red) (exp (/ (- h) air_high))))

;the air seen over the planet's face, thicker toward its edge, n the
;face's normal: how much it hides the face, none if it has no air
(defun planet_haze :float (:vec3 n d air_blue)
	(defq mu (max (- (dot n d)) 0.0))
	(* 0.85 (min 1.0 (* 4.0 (max (:x air_blue) (max (:y air_blue) (:z air_blue))))) (pow (- 1.0 mu) 4.0)))

;the sun as the air leaves it, the way to it grazing the planet: dimmed
;and reddened as it nears the edge, hidden past it
(defun planet_sun_through :vec3 (:vec3 sun c)
	(defq b (dot sun c))
	(if (<= b 0.0) (return (vec3 1.0)))
	(defq h (- (length (- (* sun b) c)) 1.0) thin (clamp (/ h (* 3.0 air_high)) 0.0 1.0))
	(* (mix (vec3 1.0 0.35 0.08) (vec3 1.0) thin) (+ 0.25 (* 0.75 thin)) (planet_sun_seen sun c)))
