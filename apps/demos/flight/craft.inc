;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The craft, the parts they are made of and the farm that makes them.
;
; A part is a field, a near distance to its surface in the cube -1 to
; 1, less than 0 inside, a file of the shader language of its own,
; parts/*.shader, made a mesh at 0 by lib/mesh/field.inc on the GPU of
; the node, its corners smooth, as the shaders want them,
; (part-corners). The app gives a child of its farm a part to make, its
; number and the form that makes it, and the child sends back its
; corners. Fields are joined by a smooth least, so a dome grows out of
; a hull and does not sit on it, smin of lib/gpu/shaders/sdf.shader.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/mesh/mesh.inc")
(import "lib/mesh/field.inc")
(import "lib/consts/numbers.inc")
(import "lib/math/scene.inc")
(import "lib/files/cache.inc")

;a part for a child to make, its number, whether its faces are lit flat,
;and the form that makes it
(structure +part +job_size
	(uint num flat)
	(offset command))

;its answer, the mesh as the shaders want it
(structure +part_reply +job_reply_size
	(uint num)
	(offset data))

(enums +craft 0
	(enum saucer ring lattice ball blob shard delta bell top cow))

;module
(env-push)

;a shard's corner, the parts' numbers are in their shaders
(defq +shard_corner (n2d 0.6) +shard_corner_neg (n2d -0.6))

(defun part-shader (name)
	; (part-shader name) -> path
	;the file of the field of a part of a craft, parts/name.shader
	(cat "apps/demos/flight/parts/" name ".shader"))

(defun part-corners (name size)
	; (part-corners name size) -> floats
	;a part of a craft, the field of parts/name.shader, its mesh at size
	;samples each way in the cube -1 to 1, its corners smooth, x y z 1 and
	;the normal, (field-corners)
	(field-corners (field-load (part-shader name)) size))

(defun part-sources (file command)
	; (part-sources file command) -> paths
	;the files whose code makes a part a child file makes by the form
	;command: the file and all it imports, lib/files/cache.inc, and the
	;field of the part, (part-corners), which is named in the form, not
	;written in a file
	(defq form (first (read (string-stream command))) files (cache-imports file))
	(if (eql (first form) 'part-corners) (cat files (list (part-shader (second form)))) files))

(defclass Mesh-shard () (Mesh)
	; (Mesh-shard) -> mesh
	;a tetrahedron, four faces and no more, not of a field: what makes it is
	;its shader. Its corners a cube's every other one, each face's in the
	;order that has its normal point out
	(defq k (n2f +shard_corner) n (n2f +shard_corner_neg))
	(def this :verts (floats k k k +float_1 k n n +float_1 n k n +float_1 n n k +float_1)
		:tris (nums 1 3 2 0 0 2 3 0 0 3 1 0 0 1 2 0))
	(. this :normals))

;the parts, each the form that makes its corners and whether its faces
;are lit flat, a shard's, or smooth
(defq craft_parts '(
	("(part-corners {saucer} 24)" :nil)
	("(part-corners {ring} 32)" :nil)
	("(part-corners {lattice} 28)" :nil)
	("(part-corners {ball} 8)" :nil)
	("(part-corners {blob} 20)" :nil)
	("(mesh-corners (Mesh-shard))" :t)
	("(part-corners {delta} 32)" :nil)
	("(part-corners {bell} 22)" :nil)
	("(part-corners {top} 20)" :nil)
	("(part-corners {cow} 24)" :nil)))

;module, the parts and their classes, which the children make by name,
;and what the classes read as they run: their numbers, prebound, go with
;it
;the scout and the triangle, craft of more than one demo, each a node of
;parts: how the scout spins, how much film their parts have, how many
;panels, how their rings spin, their sizes and where they and their lamps
;are
(defq +scout_spin (n2d 0.6) +scout_film +double_1/2 +scout_panels +double_4 +scout_ring_film (n2d 0.9)
	+scout_ring_panels +double_6 +scout_ring_spin (n2d 1.5) +scout_ring_scale (n2d 1.25)
	+scout_lamp_scale (n2d 0.09) +scout_lamp_drop (n2d -0.12) +scout_lamp_out (n2d 0.6)
	+scout_lamp_out_neg (n2d -0.6)
	+tri_film +double_1 +tri_panels +double_7 +tri_ring_film (n2d 0.6)
	+tri_ring_spin (n2d -2.5) +tri_ring_scale (n2d 0.32) +tri_ring_height +double_1/2
	+tri_ring_drop (n2d -0.06) +tri_lamp_scale (n2d 0.08) +tri_lamp_rise (n2d 0.02)
	+tri_nose (n2d 0.8) +tri_wing_x (n2d 0.7) +tri_wing_x_neg (n2d -0.7) +tri_wing_z (n2d -0.4))

(defun rgb (r g b)
	; (rgb r g b) -> doubles
	(doubles (n2d r) (n2d g) (n2d b)))

(defun part-node (part tint glow film &optional panels lamps)
	; (part-node part tint glow film [panels lamps]) -> scene_node
	;a part of a craft: the farm's mesh of it, the colour of its metal,
	;the light it gives, how much of the film it has, how many panels
	;across, and the colour of the lamps round its rim
	(def (defq node (Scene-node)) :part part :tint tint :glow glow :film film
		:panels (ifn panels +double_0) :lamps (ifn lamps (rgb 0 0 0)))
	node)

(defun craft-scout (scout)
	; (craft-scout node) -> node
	;the scout's parts on a node of the app's: a saucer, a ring of blobs
	;that turns round it, and four lights under it
	(defq dark (rgb 0 0 0))
	(. scout :add_node (part-node +craft_saucer (rgb 0.55 0.58 0.62) dark +scout_film
		+scout_panels (rgb 1.0 0.55 0.2)))
	(def (defq ring (part-node +craft_ring (rgb 0.3 0.32 0.36) (rgb 0.05 0.15 0.2) +scout_ring_film
		+scout_ring_panels (rgb 1.0 0.55 0.2))) :spin +scout_ring_spin)
	(. scout :add_node (. ring :set_scale +scout_ring_scale +scout_ring_scale +scout_ring_scale))
	(each (lambda ((x z))
			(. scout :add_node (.-> (part-node +craft_ball (rgb 0.2 0.2 0.2) (rgb 0.45 1.0 0.8) +double_0)
				(:set_scale +scout_lamp_scale +scout_lamp_scale +scout_lamp_scale)
				(:set_translation x +scout_lamp_drop z))))
		(list (list +scout_lamp_out +double_0) (list +scout_lamp_out_neg +double_0)
			(list +double_0 +scout_lamp_out) (list +double_0 +scout_lamp_out_neg)))
	scout)

(defun craft-triangle (tri)
	; (craft-triangle node) -> node
	;the triangle's parts on a node of the app's: a triangle of gunmetal,
	;its nose ahead, ridged, a ring of light that turns under its middle
	;and a ball of light at each corner
	(. tri :add_node (part-node +craft_delta (rgb 0.34 0.36 0.4) (rgb 0 0 0) +tri_film
		+tri_panels (rgb 0.3 0.9 1.4)))
	(def (defq ring (part-node +craft_ring (rgb 0.1 0.1 0.12) (rgb 0.2 0.9 1.3) +tri_ring_film))
		:spin +tri_ring_spin)
	(. tri :add_node (.-> ring (:set_scale +tri_ring_scale +tri_ring_height +tri_ring_scale)
		(:set_translation +double_0 +tri_ring_drop +double_0)))
	(each (lambda ((x z))
			(. tri :add_node (.-> (part-node +craft_ball (rgb 0.3 0.3 0.3) (rgb 1.8 1.8 1.6) +double_0)
				(:set_scale +tri_lamp_scale +tri_lamp_scale +tri_lamp_scale)
				(:set_translation x +tri_lamp_rise z))))
		(list (list +double_0 +tri_nose) (list +tri_wing_x +tri_wing_z) (list +tri_wing_x_neg +tri_wing_z)))
	tri)

(export-symbols '(craft_parts part-corners part-sources
	rgb part-node craft-scout craft-triangle +scout_spin))
(export-classes '(Mesh-shard))
(env-pop)
