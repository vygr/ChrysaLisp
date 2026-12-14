;a cow: a body, a head ahead of it, and four legs, run together, for a
;craft to take up in its beam
(import "apps/demos/flight/parts/craft.shader")
(defconst long 0.55 high 0.3 wide 0.27 head_at 0.62 head_up 0.16 head 0.15 head_blend 0.08
	leg_down -0.62 leg_thick 0.06)
(defun leg :float (:vec3 p :float lx lz)
	(- (segment p (vec3 lx -0.05 lz) (vec3 lx leg_down lz)) leg_thick))
(defun field :float (:vec3 p)
	(defq body (* (- (length (/ (- p (vec3 0.0 0.05 0.0)) (vec3 long high wide))) 1.0) wide)
		d (smin body (- (length (- p (vec3 head_at head_up 0.0))) head) head_blend))
	(setq d (smin d (leg p 0.32 0.15) 0.05)
		d (smin d (leg p 0.32 -0.15) 0.05)
		d (smin d (leg p -0.32 0.15) 0.05)
		d (smin d (leg p -0.32 -0.15) 0.05))
	d)
