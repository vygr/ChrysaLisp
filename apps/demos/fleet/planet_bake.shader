;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the map of a planet of a seed, a pixel shader made a kernel,
; (shader-pixel-kernel), and run the once over the map, on the GPU if
; there is one, the map kept, cache/fleet/. A pixel of it is a place
; on the globe, across the way round, down from the north pole to the
; south, as sphere.shader has a map: x east, y its pole, minus z its
; longitude 0.
;
; An Earth-like world: its land of noise through the globe, its sea up
; to a level of the seed; mountains of ridged noise on the land; and a
; climate made of where a place is: cold toward the poles and up high,
; wet at the equator and round 55 degrees, dry round 25 and at the
; poles, wetter by the sea, with noise through it all. Of that its ice,
; tundra, forests, grass, savanna, rainforest, desert, rock and snow,
; and the sea deep blue, paler over its shelves, turquoise in its
; shallows, its ice toward the poles. And a second map of what it is,
; its open water, for the sun's glint off it, and its height; and a
; third of its clouds, of the same climate.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the map's size, pixels; where in the noise this world is; the level of
;its sea in its noise; how red its deserts are, 0 to 1
(definput :vec2 map_pixels)
(definput :vec3 world_at)
(definput :float sea_level desert_red)
;which map: 0 its colours, 1 what it is: open water red, 0 to 1, its
;land's height and mountains green, the sea flat at a half, and the
;steps between blue; 2 its clouds, two weathers of them, red and green,
;for the sky shader to go from one to the other as they move, and its
;cities' lights blue
(definput :float layer)
;the middles of its three great storms, ways out from its middle
(definput :vec3 storm0 storm1 storm2)

(defconst pi "3.1415927"
	deep (vec3 0.015 0.05 0.16) shelf (vec3 0.03 0.16 0.33) shallow (vec3 0.07 0.42 0.5)
	sea_ice (vec3 0.78 0.84 0.9) ice (vec3 0.9 0.93 0.96)
	tundra (vec3 0.36 0.35 0.3) boreal (vec3 0.08 0.17 0.1) forest (vec3 0.11 0.25 0.09)
	rainforest (vec3 0.04 0.2 0.05) grass (vec3 0.33 0.42 0.17) savanna (vec3 0.55 0.5 0.26)
	sand (vec3 0.8 0.68 0.46) red_sand (vec3 0.72 0.4 0.22) rock (vec3 0.38 0.33 0.29))

;noise of so many octaves, each twice as fine and half as strong, 0 to 1
(defun fbm4 :float (:vec3 p)
	(* (+ (noise3 p) (* 0.5 (noise3 (* p 2.03))) (* 0.25 (noise3 (* p 4.01))) (* 0.125 (noise3 (* p 7.97))))
		"0.53333333"))

(defun fbm6 :float (:vec3 p)
	(+ (* (fbm4 p) "0.9411765") (* (+ (* 0.0625 (noise3 (* p 16.1))) (* "0.03125" (noise3 (* p 31.7)))) "0.53333333")))

;a place turned about a slant axis, a turn that moves the lattice of
;the noise off its own, so layers of it turned so do not line up
(defun turn3 :vec3 (:vec3 p)
	(vec3 (+ (* 0.36 (:x p)) (* 0.48 (:y p)) (* -0.8 (:z p)))
		(+ (* -0.8 (:x p)) (* 0.6 (:y p)))
		(+ (* 0.48 (:x p)) (* 0.64 (:y p)) (* 0.6 (:z p)))))

;the slope of the noise at a corner of the lattice, of its number from the
;permute, 0 to 288: a way, near enough to any way
(defun slope3 :vec3 (:float h)
	(- (* 2.0 (fract (* (vec3 h (+ h 17.0) (+ h 43.0)) (vec3 "0.0346" "0.1235" "0.0719")))) (vec3 1.0)))

;gradient noise, Perlin's: a slope at each corner of the lattice, not a
;number, so where it crosses a level it curves as it likes, where value
;noise, (noise3), follows its lattice and is square; eased by the fifth
;power, smooth in its slope too; 0 to 1, a half on the lattice, spread
;as wide as value noise is
(defun gnoise3 :float (:vec3 p)
	(defq i (floor p) f (fract p)
		e (* f f f (+ (* f (- (* f 6.0) 15.0)) 10.0))
		x0 (permute (mod (:x i) 289.0)) x1 (permute (mod (+ (:x i) 1.0) 289.0))
		y0 (mod (:y i) 289.0) y1 (mod (+ (:y i) 1.0) 289.0)
		z0 (mod (:z i) 289.0) z1 (mod (+ (:z i) 1.0) 289.0)
		a00 (permute (+ x0 y0)) a10 (permute (+ x1 y0)) a01 (permute (+ x0 y1)) a11 (permute (+ x1 y1)))
	(clamp (* 0.5 (+ 1.0 (* 1.6 (mix
		(mix (mix (dot (slope3 (permute (+ a00 z0))) f) (dot (slope3 (permute (+ a10 z0))) (- f (vec3 1.0 0.0 0.0))) (:x e))
			(mix (dot (slope3 (permute (+ a01 z0))) (- f (vec3 0.0 1.0 0.0))) (dot (slope3 (permute (+ a11 z0))) (- f (vec3 1.0 1.0 0.0))) (:x e)) (:y e))
		(mix (mix (dot (slope3 (permute (+ a00 z1))) (- f (vec3 0.0 0.0 1.0))) (dot (slope3 (permute (+ a10 z1))) (- f (vec3 1.0 0.0 1.0))) (:x e))
			(mix (dot (slope3 (permute (+ a01 z1))) (- f (vec3 0.0 1.0 1.0))) (dot (slope3 (permute (+ a11 z1))) (- f (vec3 1.0 1.0 1.0))) (:x e)) (:y e))
		(:z e))))) 0.0 1.0))

;gradient noise of four octaves, each turned from the last, so no grain of
;its lattice shows; 0 to 1
(defun fbmt :float (:vec3 p)
	(defq b (turn3 (* p 2.03)) c (turn3 (* b 1.98)) d (turn3 (* c 1.97)))
	(* (+ (gnoise3 p) (* 0.5 (gnoise3 b)) (* 0.25 (gnoise3 c)) (* 0.125 (gnoise3 d))) "0.53333333"))

;a spiral storm round a middle s, a way out, of a radius, radians,
;turning the way a storm does in its half of the globe: a whole disc of
;cloud wound tight, fine lanes spiralling in through it, and three ragged
;arms trailing out from it; a clear eye, as a film has it, ringed by its
;wall, the thickest of its cloud, as much as eye has it, 1 a great storm,
;0 a pole's swirl, whose disc is thinner; 0 to 1
(defun spiral :float (:vec3 p s :float radius eye)
	(defq r (acos (clamp (dot p s) -1.0 1.0)))
	(if (> r radius) (return 0.0))
	(defq e1 (normalize (cross (vec3 0.0 1.0 0.0) s)) e2 (cross s e1)
		a (atan2 (dot p e2) (dot p e1)) wind (if (> (:y s) 0.0) 1.0 -1.0)
		spin (* wind (log (+ (/ r radius) 0.02)))
		lanes (+ 0.5 (* 0.5 (cos (+ (* 6.0 a) (* 18.0 spin) (* 6.0 (- (gnoise3 (* p 25.0)) 0.5))))))
		arms (ease 0.45 0.85 (+ 0.5 (* 0.5 (cos (+ (* 3.0 a) (* 5.0 spin) (* 4.0 (- (gnoise3 (* p 9.0)) 0.5)))))))
		core (ease (* 0.7 radius) (* 0.2 radius) r)
		wall (/ (- r (* 0.12 radius)) (* 0.035 radius)))
	(* (ease radius (* 0.5 radius) r) (mix 1.0 (ease (* 0.06 radius) (* 0.09 radius) r) eye)
		(+ (* core (mix 0.4 1.0 eye) (+ 0.6 (* 0.4 lanes))) (* (- 1.0 core) arms (+ 0.55 (* 0.45 lanes)))
			(* 0.9 eye (exp (- (* wall wall)))))))

;how clear of a great storm a place p is, 0 within it, 1 beyond it, so
;no other cloud crosses its arms or is in its eye, the storm's own clouds
;all there are, the other weather thinning in toward it
(defun storm_clear :float (:vec3 p s :float radius)
	(ease (* 0.6 radius) (* 1.05 radius) (acos (clamp (dot p s) -1.0 1.0))))

;the clouds of a place of the globe p, its noise q, where in the noise
;w, its latitude, rain and open water: the band of towering storms at the
;equator, the trade winds' cumulus in streets, the decks off the coasts,
;the long bands of the fronts, the great storms, the swirls round the
;poles, and few over the deserts; their edges eaten into by fine
;noise, broken and wispy, and their tops lumpy; all of it read at a place
;pulled about by noise, as the winds twist them; and highs, great slow
;swathes of clear sky, most over the seas of the subtropics, the clouds
;gathered into the systems round them; the great storms over it all,
;neither twisted nor cleared, so their spirals and eyes stay whole, and
;no other cloud over them; 0 to 1
(defun clouds :float (:vec3 o q w :float lat rain water)
	(defq p (+ o (* 0.22 (- (vec3 (fbmt (+ (* o 1.7) w)) (fbmt (+ (* o 1.7) (:yzx w) (vec3 5.2)))
				(fbmt (+ (* o 1.7) (:zxy w) (vec3 9.7)))) (vec3 0.5))))
		pq (+ (* p 1.6) w))
	(setq p (+ p (* 0.05 (- (vec3 (fbmt (* (turn3 p) 7.0)) (fbmt (+ (* (turn3 p) 7.0) (vec3 3.3)))
		(fbmt (+ (* (turn3 p) 7.0) (vec3 7.1)))) (vec3 0.5)))))
	(defq polar (/ (abs lat) (* 0.5 pi)) dry (ease 0.15 0.45 rain)
		;the equator's storms, in clumps
		equator (* (ease 0.16 0.03 polar) (ease 0.4 0.72 (fbmt (+ (* pq 6.0) w))))
		;the trades' streets, east to west
		trades (* (ease 0.05 0.12 polar) (ease 0.4 0.3 polar) (+ 0.4 (* 0.6 water))
			(ease 0.5 0.75 (gnoise3 (* (+ p (* 0.05 w)) (vec3 6.0 24.0 6.0)))))
		;the decks over cool seas
		decks (* water (ease 0.15 0.22 polar) (ease 0.42 0.32 polar) (ease 0.45 0.68 (fbmt (+ (* pq 4.0) (:yzx w)))))
		;the fronts, noise drawn out east and west and bent
		bend (* 0.6 (- (fbmt (+ (* p 2.0) (:zxy w))) 0.5))
		fronts (* (ease 0.3 0.45 polar) (ease 0.9 0.72 polar)
			(ease 0.45 0.7 (fbmt (+ (* (+ p bend) (vec3 2.2 7.0 2.2)) w))))
		;the poles' swirls and the great storms
		poles (+ (* 0.6 (spiral p (vec3 0.0 1.0 0.0) 0.55 0.0)) (* 0.6 (spiral p (vec3 0.0 -1.0 0.0) 0.55 0.0)))
		storms (+ (spiral o storm0 0.32 1.0) (spiral o storm1 0.26 1.0) (spiral o storm2 0.2 1.0))
		;broken cloud over the rest
		rest (* 0.5 (ease 0.5 0.8 (fbmt (+ (* pq 3.0) (:zyx w))))))
	(defq high (+ (fbmt (+ (* o 1.1) (:yxz w))) (* 0.22 water (ease 0.12 0.2 polar) (ease 0.45 0.32 polar)))
		all (* (clamp (+ (* dry (+ equator trades rest)) decks fronts poles) 0.0 1.0)
			(+ (* 0.75 (ease 0.6 0.47 high)) (* 0.25 (ease 0.62 0.53 high)))
			(+ 1.0 (* 0.5 (ease 0.45 0.3 high))))
		fine (fbmt (+ (* (turn3 p) 48.0) (:zxy w))) finer (gnoise3 (+ (* (turn3 (turn3 p)) 150.0) w)))
	(* (max (* (ease 0.05 0.6 (- (* all (+ 0.55 (* 0.9 fine))) (* 0.12 (- 1.0 finer))))
				(storm_clear o storm0 0.32) (storm_clear o storm1 0.26) (storm_clear o storm2 0.2))
			(* (ease 0.05 0.95 (* storms (+ 0.4 (* 0.6 water)) (+ 0.5 (* 1.0 fine)))) (+ 0.75 (* 0.25 finer))))
		(+ 0.8 (* 0.2 finer))))

;the lights of its cities at a place p, its noise q, where in the noise
;w, of how fit to live in it is: on land, neither cold nor dry, nor high
;up, and best by the coast and in the lowlands. Its great cities in
;sprawls, towns scattered round them, and the roads between, thin lines
;of light, all of them where people would be; 0 to 1
(defun lights :float (:vec3 p q w :float fit)
	(defq near (ease 0.3 0.7 fit)
		sprawl (* near (ease 0.6 0.78 (fbmt (+ (* (turn3 p) 45.0) (:zyx w)))))
		towns (* fit (ease 0.72 0.85 (gnoise3 (+ (* (turn3 (turn3 p)) 170.0) w))))
		road (- 1.0 (abs (- (* 2.0 (gnoise3 (+ (* p 30.0) (:yzx w)))) 1.0)))
		roads (* fit (ease 0.965 0.995 road) (+ 0.3 (* 0.7 (ease 0.4 0.7 (fbmt (+ (* p 6.0) w)))))))
	(clamp (+ (* sprawl (+ 0.7 (* 0.6 (gnoise3 (* p 200.0))))) (* 0.7 towns) (* 0.45 roads)) 0.0 1.0))

;crags, Musgrave's ridged noise: sharp crests of gradient noise, each
;octave finer, turned from the last, and as strong as the one before was
;high, so peaks and spurs rise from the crests and the valleys are left
;smooth; 0 to about 1, never cut off, so no top is flat
(defun crags :float (:vec3 p)
	(defq sum 0.0 amp 0.6 weight 1.0 at p)
	(for (i 0 6)
		(defq n (- 1.0 (abs (- (* 2.0 (gnoise3 at)) 1.0))))
		(setq n (* n n weight) weight (clamp (* n 2.0) 0.0 1.0) sum (+ sum (* n amp)) amp (* amp 0.5) at (turn3 (* at 2.1))))
	sum)

(defun main :vec4 (:vec2 frag)
	;the place on the globe of this pixel
	(defq uv (/ frag map_pixels)
		lon (* (- (:x uv) 0.5) 2.0 pi) lat (* (- (:y uv) 0.5) pi)
		p (vec3 (* (cos lat) (sin lon)) (sin lat) (- (* (cos lat) (cos lon))))
		q (+ (* p 1.6) world_at)
		;its land, as far over the sea as it is, a few hundredths, and its
		;mountains, in belts inland from the coast, craggy: how high they
		;rise, and as a measure for their colour and cold, 0 to 1; rock where
		;the crags rise, snow on their peaks, its line lower the colder and the
		;nearer the poles, ragged
		;down their gullies
		base (fbm6 q)
		h (- base sea_level)
		inland (ease 0.0 0.08 h)
		rise (* inland (ease 0.45 0.68 (fbmt (+ (* p 2.2) (:zxy world_at)))) (crags (+ (* p 5.0) (:yzx world_at))))
		high (ease 0.08 0.5 rise)
		;its climate, 0 to 1, of how far from the equator, how high, how
		;near the sea, and noise
		polar (/ (abs lat) (* 0.5 pi))
		temp (- (+ (- 1.0 (* 1.15 polar)) (* 0.3 (- (fbm4 (+ (* p 3.0) (:yzx world_at))) 0.5))) (* 0.4 high))
		rain (+ (* 0.28 (cos (* polar pi 3.2))) 0.52 (* 0.7 (- (fbm4 (+ (* p 2.5) (:zyx world_at))) 0.5))
			(* 0.25 (- 1.0 inland)) (* -0.25 (ease 0.85 1.0 polar)))
		;the land by its climate: dry, grass then forest, and tropical where
		;warm; desert red as the seed has it; tundra and ice where cold, and
		;snow over all the land toward the poles, its edge ragged
		hot (ease 0.55 0.8 temp)
		wet (mix (mix grass forest (ease 0.45 0.6 rain)) (mix savanna rainforest (ease 0.5 0.7 rain)) hot)
		dry (mix sand red_sand (clamp (+ desert_red (* 0.6 (- (noise3 (* q 5.0)) 0.5))) 0.0 1.0))
		land (mix dry wet (ease 0.22 0.36 rain)))
	(setq land (mix boreal land (ease 0.3 0.45 temp))
		land (mix tundra land (ease 0.15 0.27 temp))
		land (mix land (* rock (+ 0.8 (* 0.4 (noise3 (* q 14.0))))) (ease 0.12 0.4 rise)))
	(defq snow_line (- (+ 0.32 (* 0.3 (clamp temp 0.0 1.0))) (* 0.22 (ease 0.3 0.85 polar))))
	(setq land (mix land ice (ease snow_line (+ snow_line 0.1) (+ rise (* 0.15 (- (noise3 (* q 23.0)) 0.5)))))
		land (mix land ice (max (ease 0.2 0.06 temp) (ease 0.55 0.75 (+ polar (* 0.15 (- (noise3 (* q 7.0)) 0.5)))))))
	;the sea, deeper as it goes from the coast, its ice where cold
	(defq sea (mix shallow (mix shelf deep (ease 0.03 0.09 (- h))) (ease 0.0 0.025 (- h))))
	(defq frozen (ease 0.1 0.03 (+ temp (* 0.2 (noise3 (* q 9.0))))) water (- 1.0 (ease -0.002 0.002 h)))
	;how much of the sea is round a place, soft over its coast, for its clouds
	(defq seaish (- 1.0 (ease -0.05 0.05 h)))
	(if (> layer 1.5)
		(return (vec4 (clouds p q world_at lat rain seaish) (clouds p q (+ world_at (vec3 37.0 11.0 23.0)) lat rain seaish)
			(lights p q world_at (* (- 1.0 water) (ease 0.3 0.45 temp) (ease 0.95 0.8 temp) (ease 0.3 0.45 rain)
				(ease 0.35 0.1 high) (+ 0.4 (* 0.6 (ease 0.06 0.0 h)))))
			1.0)))
	(defq tall (* (clamp (+ 0.5 (* 1.5 (max h 0.0)) (* 0.3 rise)) 0.0 1.0) 255.0))
	(if (> layer 0.5)
		(return (vec4 (* water (- 1.0 frozen)) (/ (floor tall) 255.0) (fract tall) 1.0)))
	(vec4 (mix (mix sea sea_ice frozen) land (- 1.0 water)) 1.0))
