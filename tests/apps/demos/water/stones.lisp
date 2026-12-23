(report-header "Mesh: Water's sandstone, the one closed piece of any numbers")
;makes the native code of the sandstone's field the first time a CPU meets it

(import "apps/demos/water/stones.inc")
(import "lib/mesh/field.inc")
(import "lib/mesh/surface.inc")

;the sandstone's field is how far it goes along each way out from its
;middle, apps/demos/water/sandstone.shader: slabs and pieces of any picks,
;made by the field alone, (field-corners), are the one island but specks
;of no more than two cubes of the grid, (mesh-islands), never a ledge or a
;flake
(defq st_field (field-load "apps/demos/water/sandstone.shader"))
(assert-true "sandstone of any numbers, the one island but specks"
	(every (lambda (seed)
			(bind '(vals bufs) (sandstone-form (iso-picks seed 80) (odd? seed)))
			(defq raw (field-corners st_field 44 vals bufs))
			(= (length (filter (lambda (isle) (> (length isle) (* 16 21))) (mesh-islands raw))) 1))
		;the seeds of Water's six kinds, stones.inc's, and four more
		'(7919 112648 217377 322106 426835 531564 1 2 3 4)))
(undef (env) 'st_field)
