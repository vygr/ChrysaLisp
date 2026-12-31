;the looks of Worlds: no line of the table wants for a sound, a floor, a
;shader or a picture. That each shader is one every GPU takes is
;tests/system/shaders
(report-header "Worlds: the looks, all that each is made of")

(import "apps/demos/worlds/look.inc")
(assert-eq "a name for each look" (length *themes*) +themes_size)
(assert-true "each has a sound to knock on, a floor, and a feel"
	(every (# (and (< -1 (elem-get %0 +theme_knock) (length *happens*)) (< -1 (elem-get %0 +theme_floor) (length *floors*)) (< -1 (elem-get %0 +theme_feel) (length *feels*)))) *themes*))
(assert-list-eq "its shaders and its pictures are there" '()
	(filter (# (= 0 (age %0))) (reduce (lambda (out theme) (cat out (look-files theme) (list (elem-get theme +theme_room)) (elem-get theme +theme_pictures))) *themes* (list))))
