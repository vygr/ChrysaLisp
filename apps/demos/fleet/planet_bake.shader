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
;
; Or a world of another kind, ./world.inc, of four colours: a gas giant,
; bands of cloud blown round it and great ovals; a machine, plates on
; plates, trenches and its lights; a desert, its dunes, canyons and
; craters; one of lava, crust and what glows between; one of ice, its
; long cracks; and a bare moon.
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
;what kind of world, ./world.inc's +planet, and the colours it is of
(definput :float planet_kind)
(definput :vec3 tint0 tint1 tint2 tint3)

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

;a number of a cell of a lattice, 0 to 1, and another of that one
(defun cell_pick :float (:vec3 i)
	(/ (permute (+ (permute (+ (permute (mod (:x i) 289.0)) (mod (:y i) 289.0))) (mod (:z i) 289.0))) 289.0))

(defun cell_more :float (:float h)
	(fract (+ (* h "57.31") (* h h "13.7"))))

;craters round a place, one to a cell of the lattice at most: how high the
;ground is for them, a bowl and its rim, and how bright, what is thrown out
;of the newest
(defun craters :vec2 (:vec3 p)
	(defq i (floor p) high 0.0 bright 0.0 k 0.0)
	(for (j 0 27)
		(defq c (+ i (vec3 (- (mod k 3.0) 1.0) (- (mod (floor (/ k 3.0)) 3.0) 1.0) (- (floor (/ k 9.0)) 1.0)))
			h (cell_pick c) g (cell_more h) r (+ 0.08 (* 0.42 g g g))
			x (/ (length (- p (+ c (vec3 0.5) (* 0.3 (slope3 (* h 289.0)))))) r))
		(if (< x 1.0) (setq high (- high (* r (- 1.0 (* x x))))))
		(setq high (+ high (* 0.5 r (exp (- (* 30.0 (- x 1.0) (- x 1.0))))))
			bright (+ bright (* (ease 0.75 0.95 (cell_more g)) (ease 2.6 0.9 x))) k (+ k 1.0)))
	(vec2 high bright))

;lines of noise, sharp where it crosses its middle: 1 on one, 0 so far off
(defun veins :float (:vec3 p :float wide)
	(ease wide 0.0 (abs (- (* 2.0 (gnoise3 p)) 1.0))))

;what a map has of a place, of its colour, how it shines, 0 to 1, its
;height, and its clouds, its two weathers, and its lights
(defun world_out :vec4 (:vec3 colour :float shines high :vec2 cloudy :float lit)
	(if (> layer 1.5) (return (vec4 (clamp cloudy 0.0 1.0) (clamp lit 0.0 1.0) 1.0)))
	(defq tall (* (clamp high 0.0 1.0) 255.0))
	(if (> layer 0.5) (return (vec4 shines (/ (floor tall) 255.0) (fract tall) 1.0)))
	(vec4 (clamp colour 0.0 1.0) 1.0))

;how far into a great oval round s, a way out, a place is: 1 its edge, 0 its
;middle, twice as wide as it is high, and which way round in it
(defun oval :vec2 (:vec3 p s :float radius)
	(if (< (dot p s) 0.2) (return (vec2 9.0 0.0)))
	(defq e (normalize (cross (vec3 0.0 1.0 0.0) s)) n (cross s e) x (* 0.5 (dot p e)) y (dot p n))
	(vec2 (/ (sqrt (+ (* x x) (* y y))) radius) (atan2 y x)))

;a gas giant: bands of its latitude, pulled about more the finer, streaks
;drawn out along them, and three ovals wound round themselves, each band
;bent past them; darker at its poles; no ground, so flat
(defun giant :vec4 (:vec3 p)
	(defq w world_at o0 (oval p storm0 0.12) o1 (oval p storm1 0.075) o2 (oval p storm2 0.05)
		near (+ (exp (* -1.2 (:x o0) (:x o0))) (exp (* -1.2 (:x o1) (:x o1))) (exp (* -1.2 (:x o2) (:x o2))))
		pull (- (fbmt (+ (* p (vec3 3.0 8.0 3.0)) w)) 0.5) curl (- (fbmt (+ (* p (vec3 11.0 26.0 11.0)) (* 2.5 pull) (:zxy w))) 0.5)
		y (+ (:y p) (* 0.09 pull) (* (+ 0.035 (* 0.05 near)) curl))
		b1 (gnoise3 (vec3 (:x w) (* y 7.0) (:y w))) b2 (gnoise3 (vec3 (:y w) (* y 19.0) (:z w))) b3 (gnoise3 (vec3 (:z w) (* y 47.0) (:x w)))
		streak (fbmt (+ (* (vec3 (:x p) y (:z p)) (vec3 7.0 90.0 7.0)) (:yzx w)))
		colour (mix (mix tint0 tint1 (ease 0.4 0.6 b1)) tint2 (* 0.75 (ease 0.5 0.68 b2))))
	(setq colour (* colour (+ 0.62 (* 0.4 b3) (* 0.36 streak))))
	(setq colour (mix colour (* tint1 0.75) (* 0.7 (ease 0.72 0.98 (abs (:y p))))))
	(defq in0 (ease 1.0 0.8 (:x o0)) in1 (ease 1.0 0.8 (:x o1)) in2 (ease 1.0 0.8 (:x o2))
		wound (+ 0.8 (* 0.3 (sin (+ (* 16.0 (:x o0)) (:y o0) (* 6.0 curl))))) rings (+ 0.85 (* 0.2 (sin (+ (* 14.0 (:x o1)) (:y o1) (* 6.0 curl))))))
	(setq colour (mix colour (* tint3 wound) (* 0.9 in0)) colour (mix colour (* (mix tint3 tint2 0.5) rings) (* 0.85 in1))
		colour (mix colour tint2 (* 0.8 in2)))
	;a pale collar round each
	(setq colour (mix colour tint2 (* 0.45 (+ (exp (* -40.0 (- (:x o0) 1.08) (- (:x o0) 1.08))) (exp (* -40.0 (- (:x o1) 1.08) (- (:x o1) 1.08)))))))
	(world_out colour 0.0 0.5 (vec2 0.0) 0.0))

;how near a place is to the edge of its cell of a lattice, of the ways its
;sides face, 0 at one, in the lattice's own steps
(defun cell_edge :float (:vec3 p)
	(defq f (- (vec3 0.5) (abs (- (fract p) (vec3 0.5)))))
	(min (:x f) (min (:y f) (:z f))))

;a machine world: plates on plates on plates, each its own height and
;tone, some of rust; trenches between the greatest, one all the way round
;it; and its lights, thick where it is built up, and down the trenches
(defun machine :vec4 (:vec3 p)
	(defq w (floor world_at) a (+ (* p 5.0) (vec3 0.37)) b (* (turn3 p) 17.0) c (* p 61.0) d (* (turn3 p) 210.0)
		ha (cell_pick (+ (floor a) w)) hb (cell_pick (+ (floor b) w)) hc (cell_pick (+ (floor c) w)) hd (cell_pick (+ (floor d) w))
		trench (max (ease 0.03 0.018 (cell_edge a)) (ease 0.022 0.016 (abs (:y p))))
		gap (max (* 0.6 (ease 0.05 0.03 (cell_edge b))) (* 0.35 (ease 0.08 0.04 (cell_edge c))))
		tone (+ (* 0.4 ha) (* 0.3 hb) (* 0.3 hc))
		colour (mix (mix tint1 tint0 (ease 0.1 0.6 tone)) tint2 (ease 0.55 0.85 tone)))
	(setq colour (mix colour tint3 (* 0.6 (ease 0.8 0.9 hb) (ease 0.35 0.6 (fbmt (* p 9.0))))))
	(setq colour (* colour (- 1.0 (* 0.8 (max trench gap))) (+ 0.85 (* 0.3 hd))))
	(defq built (ease 0.42 0.62 (fbmt (+ (* p 4.0) world_at)))
		lit (+ (* (ease 0.62 0.8 hd) (+ 0.12 (* 0.88 built)) (ease 0.12 0.3 (cell_edge d))) (* 0.9 trench (ease 0.35 0.5 hd))
			(* 0.5 (ease 0.08 0.04 (cell_edge c)) built)))
	(world_out colour (* 0.18 (- 1.0 trench)) (+ 0.45 (* 0.05 ha) (* 0.03 hb) (* 0.012 hc) (* -0.08 trench)) (vec2 0.0) lit))

;a desert: two sands, and the dark rock the wind has bared, dunes, canyons
;and craters, a little ice at its poles, and dust blown over it
(defun desert :vec4 (:vec3 p)
	(defq w world_at q (+ (* p 1.7) w) base (fbm6 q) c0 (craters (+ (* p 9.0) w)) c1 (craters (+ (* p 26.0) w))
		canyon (* (veins (+ (* p 2.6) (* 0.5 (vec3 (- (fbmt (+ (* p 5.0) w)) 0.5))) w) 0.07) (ease 0.45 0.6 (fbmt (+ (* p 1.5) (:yzx w)))))
		dunes (gnoise3 (+ (* p (vec3 60.0 24.0 60.0)) (* 5.0 base)))
		colour (mix tint0 tint1 (ease 0.35 0.65 (fbmt (+ (* p 3.0) (:zxy w))))))
	(setq colour (mix colour tint2 (* 0.8 (ease 0.52 0.64 base))))
	(setq colour (* (mix colour (* tint2 0.8) (* 0.7 canyon)) (+ 0.8 (* 0.25 dunes) (* 0.15 (gnoise3 (* p 130.0)))) (+ 1.0 (* 0.12 (:y c0)))))
	(setq colour (mix colour tint3 (ease 0.9 0.94 (+ (abs (:y p)) (* 0.08 (- (fbmt (* p 8.0)) 0.5))))))
	(defq dust (* 0.55 (ease 0.58 0.78 (fbmt (+ (* p (vec3 2.0 5.0 2.0)) w)))) dust1 (* 0.55 (ease 0.58 0.78 (fbmt (+ (* p (vec3 2.0 5.0 2.0)) (:yzx w))))))
	(world_out colour 0.0 (+ 0.45 (* 0.25 (- base 0.5)) (* 0.1 (crags (+ (* p 4.0) w)) (ease 0.5 0.62 base)) (* 0.06 (:x c0)) (* 0.025 (:x c1)) (* -0.1 canyon))
		(vec2 dust dust1) 0.0))

;a world of lava: crust in plates, black and ash, what is under it seen
;down the cracks between them, brighter the hotter it is there, by night
;too, and in lakes; smoke over it
(defun lava :vec4 (:vec3 p)
	(defq w world_at bent (+ p (* 0.09 (- (vec3 (fbmt (+ (* p 4.0) w)) (fbmt (+ (* p 4.0) (:yzx w))) (fbmt (+ (* p 4.0) (:zxy w)))) (vec3 0.5))))
		heat (ease 0.35 0.7 (fbmt (+ (* p 1.8) w)))
		crack (max (veins (+ (* bent 5.0) w) (+ 0.02 (* 0.07 heat))) (max (* 0.8 (veins (+ (* bent 13.0) (:yzx w)) (+ 0.015 (* 0.07 heat)))) (* 0.6 heat (veins (+ (* bent 34.0) (:zxy w)) 0.09))))
		lake (ease 0.66 0.7 (fbmt (+ (* bent 3.3) (:zyx w)))) hot (clamp (+ (* crack (+ 0.35 (* 0.65 heat))) lake) 0.0 1.0)
		rough (fbmt (+ (* p 24.0) w))
		colour (* (mix tint0 tint1 (ease 0.4 0.65 (fbmt (+ (* p 6.0) (:zxy w))))) (+ 0.6 (* 0.8 rough))))
	(setq colour (mix colour (mix tint2 tint3 (ease 0.6 1.0 hot)) (ease 0.1 0.6 hot)))
	(world_out colour 0.0 (- (+ 0.45 (* 0.08 rough) (* 0.12 (crags (+ (* p 5.0) w)))) (* 0.1 hot))
		(* 0.4 (vec2 (ease 0.6 0.8 (fbmt (+ (* p (vec3 3.0 6.0 3.0)) w))) (ease 0.6 0.8 (fbmt (+ (* p (vec3 3.0 6.0 3.0)) (:yzx w)))))) hot))

;a world of ice: white and blue, long cracks across it stained by what
;came up them, and broken country between; it shines a little
(defun icy :vec4 (:vec3 p)
	(defq w world_at bent (+ p (* 0.05 (- (vec3 (fbmt (+ (* p 3.0) w)) (fbmt (+ (* p 3.0) (:yzx w))) (fbmt (+ (* p 3.0) (:zxy w)))) (vec3 0.5))))
		long0 (veins (+ (* bent (vec3 2.0 4.0 2.0)) w) 0.03) long1 (veins (+ (* (turn3 bent) (vec3 5.0 2.5 5.0)) (:yzx w)) 0.035)
		fine (veins (+ (* (turn3 (turn3 bent)) 14.0) (:zxy w)) 0.05) finer (veins (+ (* bent 37.0) w) 0.07)
		broken (ease 0.5 0.66 (fbmt (+ (* p 4.0) (:zyx w)))) stain (clamp (+ long0 long1 (* 0.5 fine) (* 0.4 finer broken)) 0.0 1.0)
		c (craters (+ (* p 11.0) w))
		colour (mix (mix tint0 tint1 (ease 0.35 0.7 (fbmt (+ (* p 2.4) w)))) tint3 (* 0.4 broken)))
	(setq colour (* (mix colour tint2 (* 0.75 stain)) (+ 0.88 (* 0.2 (gnoise3 (* p 90.0))) (* 0.08 (:y c)))))
	(defq veil (* 0.5 (ease 0.55 0.8 (fbmt (+ (* p (vec3 3.0 7.0 3.0)) w)))) veil1 (* 0.5 (ease 0.55 0.8 (fbmt (+ (* p (vec3 3.0 7.0 3.0)) (:yzx w))))))
	(world_out colour (* 0.3 (- 1.0 stain)) (+ 0.48 (* 0.03 stain) (* 0.02 broken (gnoise3 (* p 60.0))) (* 0.02 (:x c))) (vec2 veil veil1) 0.0))

;a bare moon: grey, its dark seas, and craters on craters, the newest
;bright; no air and no weather
(defun moonlike :vec4 (:vec3 p)
	(defq w world_at mare (ease 0.52 0.6 (fbm6 (+ (* p 1.5) w))) old (- 1.0 (* 0.7 mare))
		c0 (craters (+ (* p 6.0) w)) c1 (craters (+ (* p 15.0) (:yzx w))) c2 (craters (+ (* p 40.0) (:zxy w)))
		colour (mix (mix tint0 tint3 (ease 0.4 0.7 (fbmt (+ (* p 5.0) w)))) tint1 (* 0.85 mare)))
	(setq colour (mix colour tint2 (clamp (+ (* 0.45 (:y c0) (gnoise3 (* p 40.0))) (* 0.35 (:y c1))) 0.0 0.8)))
	(world_out (* colour (+ 0.82 (* 0.3 (fbmt (* p 50.0))))) 0.0
		(+ 0.5 (* 0.14 old (:x c0)) (* 0.09 old (:x c1)) (* 0.035 (:x c2)) (* 0.06 old (fbmt (+ (* p 9.0) w)))) (vec2 0.0) 0.0))

(defun main :vec4 (:vec2 frag)
	;the place on the globe of this pixel
	(defq uv (/ frag map_pixels)
		lon (* (- (:x uv) 0.5) 2.0 pi) lat (* (- (:y uv) 0.5) pi)
		p (vec3 (* (cos lat) (sin lon)) (sin lat) (- (* (cos lat) (cos lon)))))
	(if (> planet_kind 0.5) (return (cond
		((< planet_kind 1.5) (giant p))
		((< planet_kind 2.5) (machine p))
		((< planet_kind 3.5) (desert p))
		((< planet_kind 4.5) (lava p))
		((< planet_kind 5.5) (icy p))
		(:t (moonlike p)))))
	(defq q (+ (* p 1.6) world_at)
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
