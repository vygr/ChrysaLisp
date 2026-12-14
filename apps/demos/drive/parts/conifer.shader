;a conifer's crown, a cone in tiers, each drawn in at its top: how many
;tiers, how wide at its foot, where its foot is, how much a tier is drawn
;in, a cone's distance less across its slope, and how high it reaches,
;well inside the cube its field is sampled a step short of the faces of
(defconst tiers 4.0 wide 0.5 foot -0.75 draw 0.3 slant 0.85 top 0.82)
(defun field :float (:vec3 p)
	(defq y (:y p) h (clamp (/ (- y foot) (- top foot)) 0.0 1.0)
		tier (fract (* h tiers))
		r (* wide (- 1.0 h) (- 1.0 (* draw tier))))
	(max (max (* (- (length (vec2 (:x p) (:z p))) r) slant) (- foot y)) (- y top)))
