;the looks of Worlds: each one's shaders, that of its level and that of the
;room round it, are ones that every GPU there is takes, and no line of the
;table wants for a sound, a floor or a picture
(report-header "Worlds: the looks, each made for every kind of GPU")

(import "apps/demos/worlds/look.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/spirv.inc")

(defun wl-made (vertex pixel)
	; (wl-made vertex pixel) -> :t | :nil | error
	;a pair of shaders as Metal, OpenGL and Vulkan have them
	(catch (progn
			(defq v (shader-load vertex) p (shader-load pixel))
			(every (# (every (const nempty?) (%0 v p))) (list shader-msl-pair shader-glsl-pair shader-spirv-pair)))
		%0))

(each (lambda (theme)
		(task-slice)
		(bind '(vertex pixel) (look-files theme))
		(assert-eq (cat pixel " is made") :t (wl-made vertex pixel))
		(assert-eq (cat (elem-get theme +theme_room) " is made") :t (wl-made "lib/gpu/shaders/sky_vertex.shader" (elem-get theme +theme_room))))
	*themes*)
(assert-eq "a sign that rides on a wall that shakes is made" :t (wl-made "apps/demos/worlds/jelly_vertex.shader" (second *look_thing_files*)))
(assert-eq "a name for each look" (length *themes*) +themes_size)
(assert-true "each has a sound to knock on, a floor, and a feel"
	(every (# (and (< -1 (elem-get %0 +theme_knock) (length *happens*)) (< -1 (elem-get %0 +theme_floor) (length *floors*)) (< -1 (elem-get %0 +theme_feel) (length *feels*)))) *themes*))
(assert-true "its pictures are there"
	(every (# (every (# (/= 0 (age %0))) (elem-get %0 +theme_pictures))) *themes*))
