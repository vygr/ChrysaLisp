;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trees, a pixel shader. It goes with tree_vertex.shader.
;
; A crown green, from a dark green to a lighter by the tree's tint, a
; little rough, and a trunk's bark; lit by the day, look.shader, a
; crown lit a little from behind too, as leaves let the light through,
; and a tree's shadow a disc on the land, dark in its middle and gone at
; its rim, the stronger the brighter the light, seen through,
; and by the headlights.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput sun :vec3)
(definput daylight :vec3)
(definput above :vec3)
(definput haze :vec3)
(definput eye :vec3)
(definput lamp :vec3)
(definput lamp_way :vec3)
(definput lamp_side :vec3)
(definput lamp_up :vec3)
(definput lamps :float)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying tint :float)
(defvarying fade :float)

(defconst crown_dark (vec3 0.10 0.22 0.07))
(defconst crown_light (vec3 0.27 0.40 0.12))
(defconst bark (vec3 0.28 0.21 0.15))
;how much light comes through a crown from behind; how dark a shadow is
;at most and where across it it starts to fade
(defconst through 0.25)
(defconst shadow_dark 0.45)
(defconst shadow_soft 0.35)

(defun main :vec4 ((frag :vec2))
	(when (< tint -0.5)
		(defq bright (* (dot daylight (vec3 0.3 0.59 0.11)) (clamp (* 4.0 (:y sun)) 0.0 1.0))
			a (* shadow_dark bright (- 1.0 fade) (- 1.0 (ease shadow_soft 1.0 (length (:xz facing))))))
		(return (vec4 0.0 0.0 0.0 a)))
	(defq n (normalize facing) colour bark)
	(if (< tint 1.5)
		(setq colour (* (mix crown_dark crown_light tint) (+ 0.85 (* 0.3 (noise2 (* (:xz place) 2.3)))))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	;a crown lets some of the light through, so its side away from it is
	;not black
	(if (< tint 1.5) (setq more (+ more (* light (* through (max (- (dot n sun)) 0.0))))))
	(vec4 (lit colour n sun light above haze fade more) 1.0))
