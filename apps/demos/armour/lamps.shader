;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the street lamps' light, for a pixel shader to import: the
; city's map, the plan as a picture, each road's lanes and each block's
; ground, the ground's height, and where the lamps are by them, as
; trees.inc's (block-lamps) stands them: along each side of each
; block at the edge of its road, so many to a side as are nearest
; lamp_apart apart, each in the middle of its share of the side, its head
; lamp_out over the road and lamp_high up. A place is lit by the two
; lamps nearest it along each side of its own block and the side across
; each road from it, the four lines round its block all it needs, each
; lamp only while it stands, its texel of lamps_map white, (lamp-texel).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the city's map: its first row the lanes of each line across x, its
;second those across z, then a row of blocks a row, each its ground's
;kind; each 16 a step of its red
(deftexture city_map)

;which lamps stand: a texel each, white while it stands, across 4 sides
;of each block, west, east, north and south, down its side's 4 lamps
(deftexture lamps_map)

;how far apart the lamps are near, how high their heads and how far out
;over the road; how far a lamp's light reaches, how bright and its colour
(defconst lamp_apart 30.0 lamp_high 8.0 lamp_out 1.0 lamp_reach 30.0 lamp_bright 200.0
	lamp_colour (vec3 1.0 0.8 0.55))

;a value of the city's map, at texel i j, as it was put in
(defun map-at :float (:float i j)
	(floor (+ (/ (* (:x (texture city_map (vec2 (/ (+ i 0.5) 11.0) (/ (+ j 0.5) 12.0)))) 255.0) 16.0) 0.5)))

;1 if a is under b, else 0
(defun step-of :float (:float a b)
	(clamp (* (- b a) 1000000.0) 0.0 1.0))

;1 if lamp i of side s of block bx bz stands, else 0
(defun lamp-lit :float (:float bx bz s i)
	(:x (texture lamps_map (vec2 (/ (+ (* bx 4.0) s 0.5) 40.0) (/ (+ (* bz 4.0) i 0.5) 40.0)))))

;the ground's height at p, as city.inc has it: four waves, their phases
;waves, eased level over the last 320 m to the city's edge, level beyond
(defun ground-y :float (:vec2 p :vec4 waves)
	(defq in (clamp (/ (- 640.0 (max (abs (:x p)) (abs (:y p)))) 320.0) 0.0 1.0))
	(* 3.0 in in (- 3.0 (* 2.0 in))
		(+ (* 0.55 (sin (+ (* (:x p) "0.0069813") (:x waves))) (cos (+ (* (:y p) "0.005712") (:y waves))))
			(* 0.3 (sin (+ (* (+ (* (:x p) 0.8) (* (:y p) 0.6)) "0.012083") (:z waves))))
			(* 0.15 (cos (+ (* (- (* (:x p) 0.6) (* (:y p) 0.8)) "0.01904") (:w waves)))))))

;the light of a lamp at l on a place p facing n: falling with distance to
;none at its reach, more on a face turned to it, from a head that shines
;down, a little out sideways
(defun lamp-one :float (:vec3 p n l)
	(defq to (- l p) d (length to) w (/ to (max d 0.001))
		fall (clamp (- 1.0 (/ d lamp_reach)) 0.0 1.0))
	(* fall fall (/ lamp_bright (+ 4.0 (* d d))) (max (dot n w) 0.0) (clamp (* 1.5 (:y w)) 0.2 1.0)))

;the light on p facing n of a lamp at c along a side, its head at h
;across, y up; the side along x if ax is 1, else along z
(defun lamp-at :float (:vec3 p n :float c h y ax)
	(lamp-one p n (vec3 (mix h c ax) y (mix c h ax))))

;the light of the two lamps nearest a along a side from a0 to a1, its
;heads at h across, y up, on p facing n, those of side side of block bx bz
;that stand; none past the city's edge
(defun lamp-side :float (:vec3 p n :float a a0 a1 h y ax bx bz side)
	(if (< (* (step-of -0.5 bx) (step-of bx 9.5) (step-of -0.5 bz) (step-of bz 9.5)) 0.5) (return 0.0))
	(defq len (max 1.0 (- a1 a0)) k (max 1.0 (floor (+ (/ len lamp_apart) 0.5))) s (/ len k)
		t (/ (- a a0) s) i (clamp (floor t) 0.0 (- k 1.0))
		j (clamp (+ i (- (* 2.0 (step-of 0.5 (- t i))) 1.0)) 0.0 (- k 1.0)))
	(+ (* (lamp-lit bx bz side i) (lamp-at p n (+ a0 (* s (+ i 0.5))) h y ax))
		(* (step-of 0.5 (abs (- j i))) (lamp-lit bx bz side j) (lamp-at p n (+ a0 (* s (+ j 0.5))) h y ax))))

;the lamps' light on a place p facing n, its colour, the ground's waves
;waves: of the four sides of
;its block and the four across its roads, the lamps' heads all at the
;height of the ground under p; those past the city's edge none
(defun lamps :vec3 (:vec3 p n :vec4 waves)
	(defq bi (clamp (floor (/ (+ (:x p) 640.0) 128.0)) 0.0 9.0) bj (clamp (floor (/ (+ (:z p) 640.0) 128.0)) 0.0 9.0)
		x0 (- (* bi 128.0) 640.0) z0 (- (* bj 128.0) 640.0) x1 (+ x0 128.0) z1 (+ z0 128.0)
		lw (* 1.75 (map-at bi 0.0)) le (* 1.75 (map-at (+ bi 1.0) 0.0))
		ln (* 1.75 (map-at bj 1.0)) ls (* 1.75 (map-at (+ bj 1.0) 1.0))
		y (+ (ground-y (:xz p) waves) lamp_high) along_z (:z p) along_x (:x p)
		za (+ z0 ln) zb (- z1 ls) xa (+ x0 lw) xb (- x1 le))
	(* lamp_colour (+
		(lamp-side p n along_z za zb (- (+ x0 lw) lamp_out) y 0.0 bi bj 0.0)
		(lamp-side p n along_z za zb (+ (- x0 lw) lamp_out) y 0.0 (- bi 1.0) bj 1.0)
		(lamp-side p n along_z za zb (+ (- x1 le) lamp_out) y 0.0 bi bj 1.0)
		(lamp-side p n along_z za zb (- (+ x1 le) lamp_out) y 0.0 (+ bi 1.0) bj 0.0)
		(lamp-side p n along_x xa xb (- (+ z0 ln) lamp_out) y 1.0 bi bj 2.0)
		(lamp-side p n along_x xa xb (+ (- z0 ln) lamp_out) y 1.0 bi (- bj 1.0) 3.0)
		(lamp-side p n along_x xa xb (+ (- z1 ls) lamp_out) y 1.0 bi bj 3.0)
		(lamp-side p n along_x xa xb (- (+ z1 ls) lamp_out) y 1.0 bi (+ bj 1.0) 2.0))))
