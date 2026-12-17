;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Armour, the city's ground and the badlands round it, a pixel shader.
; It goes with ground_vertex.shader.
;
; Each kind of ground its own: the roads' asphalt and their marks, the
; lanes, the line down the middle of a wide one, the edges, and near a
; junction its stop line and crossing; the junctions plain; the kerbs'
; stone; the pavement's flags, the squares' larger slabs, the yards'
; concrete, the grass and the dirt, and the badlands. A slab each its own
; shade of a hash of which it is. Every line and joint is drawn as much as
; it covers of the pixel, and fades to the mean of its ground as a pixel
; grows wider than it, so none shimmers far off.
;
; Lit by the day, lib/gpu/day.inc: the light the land is lit by from its
; way, the sun's or the moon's, the sky's from above, and into the haze
; far off.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the way the light comes from and its colour, the sky above, the haze and
;the eye; how big a pixel is at a distance of 1
(definput :vec3 sun daylight above haze eye)
(definput :float pixel)

(defvarying :vec3 place facing)
(defvarying :vec4 marks)
(defvarying :float apart far)

;where the haze begins and is whole; a lane's width; the colours of each
;ground; the paint, white and yellow
(defconst haze_near 1500.0 haze_far 7500.0 lane 3.5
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

(defun main :vec4 (:vec2 frag)
	(defq kind (:x marks) at (:yz marks) foot (* pixel far) colour asphalt)
	(cond
		((< kind 0.5)
			;a road: its asphalt and its paint
			(defq paint (road-paint (:y marks) (:z marks) (:w marks) apart foot))
			(setq colour (mix (* asphalt (slab (vec2 (:y marks) (floor (/ (:z marks) lane))) 7.0 0.04)) (:xyz paint) (* (:w paint) 0.85))))
		((< kind 1.5) (setq colour (* worn (slab at 9.0 0.04))))
		((< kind 2.5) (setq colour (* kerb_stone (- 1.0 (* 0.4 (joints (vec2 (+ (:x at) (:y at)) 0.0) 1.0 foot))))))
		((< kind 3.5) (setq colour (* flags (slab at 1.2 0.06) (- 1.0 (* 0.35 (joints at 1.2 foot))))))
		((< kind 4.5) (setq colour (* stone (slab at 3.0 0.07) (- 1.0 (* 0.3 (joints at 3.0 foot))))))
		((< kind 5.5) (setq colour (* grass (slab at 2.0 0.08))))
		((< kind 6.5) (setq colour (* concrete (slab at 6.0 0.06) (- 1.0 (* 0.35 (joints at 6.0 foot))))))
		((< kind 7.5) (setq colour (* dirt (slab at 1.5 0.08))))
		(:t (setq colour (* waste (slab at 6.0 0.06)))))
	;lit by the day: the light from its way, the sky's from above, a little
	;thrown back off the ground, and into the haze
	(defq n (normalize facing) lit_by (max (dot n sun) 0.0)
		grey (mix (vec3 (dot above (vec3 0.3 0.59 0.11))) above 0.4)
		all (+ (* daylight (* 0.9 lit_by)) (* grey (* 0.7 (+ 0.55 (* 0.45 (:y n))))) (vec3 0.04)))
	(vec4 (mix (* colour all) haze (ease haze_near haze_far far)) 1.0))
