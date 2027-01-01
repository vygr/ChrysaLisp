(report-header "The palette of materials: its names, and what the shader makes of a kind")

;assures lib/gpu/materials lib/gpu/material_kinds lib/gpu/shaders/material

(import "./shaders/shade_kit.inc")
(import "lib/gpu/materials.inc")

;a second of a name would never be found, and one that is not there is to be said
(assert-list-eq "the names that are there twice" '() (filter (lambda (name) (> (length (filter (# (eql name %0)) (material-names))) 1)) (material-names)))

(defq mt_funcs (shader-load "lib/gpu/shaders/material.shader") mt_facet (shader-vp-func mt_funcs 'material-facet) mt_at (shader-vp-func mt_funcs 'material-at))

;what is cut is flat: two places of the one facet face the one way, as long as any way is, and one a facet on another
(defq mt_ways (map (# (sk-call mt_facet (list (cos %0) 0.0 (sin %0)))) '(0.05 0.3 0.6)))
(assert-list-eq "the one facet, and the next" '(:t :nil) (map! (# (if (sk-near? (first mt_ways) %0) :t)) (list mt_ways) 1 -1))
(assert-true "a way out is as long as one" (every (# (sk-near? 1.0 (sqrt (reduce (const +) (map (# (* %0 %0)) %0) 0.0)) 0.01)) mt_ways))

;wood is somewhere between its two colours, and no two things have it alike
(defun mt-wood (own)
	(sk-call mt_at +material_wood '(1.0 1.0 1.0) '(0.0 0.0 0.0) '(1.5 2.0 0.5) 1.0 0.25 own))
(defq mt_woods (map (const mt-wood) '(1.0 2.0 7.0)))
(assert-list-eq "between its colours, and two things are not cut from the same of it" '(:t :nil)
	(list (every (# (and (<= 0.0 (first %0) 1.0) (= (first %0) (second %0)))) mt_woods) (sk-near? (first mt_woods) (second mt_woods))))
