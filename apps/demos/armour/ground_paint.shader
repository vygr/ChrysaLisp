;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground as it is painted, for ground_lit.shader and
; for what glass shows of it, building_lit.shader: each kind of ground,
; the roads' asphalt and their marks, the lanes, the line down the middle
; of a wide one, the edges, and near a junction its stop line and
; crossing; the junctions plain; the kerbs' stone; the pavement's flags,
; the squares' larger slabs, the yards' concrete, the grass and the dirt,
; and the badlands. A slab each its own shade of a hash of which it is.
; Every line and joint is drawn as much as it covers of the pixel, and
; fades to the mean of its ground as a pixel grows wider than it, so none
; shimmers far off. Its user imports lib/gpu/shaders/noise.shader first.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/kind.shader")
(import "apps/demos/armour/kinds.inc")

;a lane's width; the colours of each ground; the paint, white and yellow
(defconst lane 3.5
	asphalt (vec3 0.15 0.15 0.16) worn (vec3 0.17 0.17 0.17) kerb_stone (vec3 0.52 0.51 0.49)
	flags (vec3 0.44 0.43 0.41) stone (vec3 0.56 0.53 0.48) concrete (vec3 0.40 0.40 0.39)
	grass (vec3 0.16 0.27 0.09) dirt (vec3 0.30 0.25 0.19) waste (vec3 0.29 0.26 0.22)
	white (vec3 0.78 0.78 0.76) yellow (vec3 0.80 0.62 0.12) joint (vec3 0.6 0.6 0.6))

;how much of a pixel a line covers, d from its middle, so wide, the pixel
;foot wide, faded to how much of its period it covers as the pixel grows
(defun line :float (:float d wide foot period)
	(defq cover (clamp (+ (/ (- (* wide 0.5) (abs d)) foot) 0.5) 0.0 1.0))
	(mix cover (/ wide period) (clamp (- (/ foot wide) 1.0) 0.0 1.0)))

;the joints of slabs so many metres across, at place p, a pixel foot
;wide: how much of the pixel is a joint
(defun joints :float (:vec2 p :float size foot)
	(defq q (- (fract (/ p size)) (vec2 0.5)) d (* (- 0.5 (abs q)) size))
	(max (line (:x d) 0.05 foot size) (line (:y d) 0.05 foot size)))

;a slab's own shade, of a hash of which slab, from 1 less spread to 1
;more
(defun slab :float (:vec2 p :float size spread)
	(+ 1.0 (* spread (- (* 2.0 (lattice2 (floor (/ p size)))) 1.0))))

;the paint on a road: along it, across from its middle, how many lanes,
;how far from a junction, the pixel's foot
(defun road-paint :vec4 (:float along across lanes away foot)
	(defq half (* lanes lane 0.5) a (abs across) paint 0.0 tint white)
	;the line between the lanes, dashed, 3 m in 9
	(defq dash (line (- (fract (/ along 9.0)) 0.165) 0.33 (/ foot 9.0) 1.0)
		k (- (/ a lane) (floor (+ (/ a lane) 0.5))))
	(if (and (> a (* lane 0.5)) (< a (- half (* lane 0.5))))
		(setq paint (* dash (line (* k lane) 0.15 foot lane))))
	;the edge, solid
	(setq paint (max paint (line (- a (- half 0.35)) 0.15 foot half)))
	;the middle of a wide road, two yellow lines, else one white dashed
	(defq mid (* dash (line a 0.15 foot half)))
	(if (> lanes 2.5)
		(setq mid (line (- a 0.2) 0.12 foot half))
		(if (> mid paint) (setq tint yellow)))
	(setq paint (max paint mid))
	;near a junction: the stop line, then the crossing's stripes
	(if (< away 7.0)
		(setq paint (max paint (* (line (- away 1.3) 0.5 foot 7.0) (clamp (* 4.0 (- half 0.2 a)) 0.0 1.0)))
			paint (max paint (* (line (- away 4.2) 3.2 foot 7.0) (line (- (fract (/ across 1.2)) 0.5) 0.5 (/ foot 1.2) 1.0))))
		(if (< away 2.0) (setq tint white)))
	(vec4 tint paint))

;the colour of the ground of a kind at m, a road's along, across and
;lanes, else where it is, x and z, how far from a junction a road is, the
;pixel's foot
(defun ground-colour :vec3 (:float kind :vec3 m :float away foot)
	(defq at (:xy m) colour asphalt)
	(cond
		((kind-to kind +ground_road)
			;a road: its asphalt and its paint
			(defq paint (road-paint (:x m) (:y m) (:z m) away foot))
			(setq colour (mix (* asphalt (slab (vec2 (:x m) (floor (/ (:y m) lane))) 7.0 0.04)) (:xyz paint) (* (:w paint) 0.85))))
		((kind-to kind +ground_junction) (setq colour (* worn (slab at 9.0 0.04))))
		((kind-to kind +ground_kerb) (setq colour (* kerb_stone (- 1.0 (* 0.4 (joints (vec2 (+ (:x at) (:y at)) 0.0) 1.0 foot))))))
		((kind-to kind +ground_pave) (setq colour (* flags (slab at 1.2 0.06) (- 1.0 (* 0.35 (joints at 1.2 foot))))))
		((kind-to kind +ground_plaza) (setq colour (* stone (slab at 3.0 0.07) (- 1.0 (* 0.3 (joints at 3.0 foot))))))
		((kind-to kind +ground_grass) (setq colour (* grass (slab at 2.0 0.08))))
		((kind-to kind +ground_yard) (setq colour (* concrete (slab at 6.0 0.06) (- 1.0 (* 0.35 (joints at 6.0 foot))))))
		((kind-to kind +ground_dirt) (setq colour (* dirt (slab at 1.5 0.08))))
		(:t (setq colour (* waste (slab at 6.0 0.06)))))
	colour)
