;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The road, a pixel shader. It goes with road_vertex.shader.
;
; Tarmac, a little rough, a white line along each edge, the kerbs past
; them red and white in turn, and the start line across it a chequer;
; a bridge's deck and columns concrete, its parapets red and white
; blocks. Its marks are made of how far along and across the road a
; place is, so they need no picture.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "apps/demos/drive/look.shader")

(definput sun :vec3)
(definput daylight :vec3)
(definput above :vec3)
(definput haze :vec3)
(definput eye :vec3)
;the headlights, where, which way, their right and up, and how much on
(definput lamp :vec3)
(definput lamp_way :vec3)
(definput lamp_side :vec3)
(definput lamp_up :vec3)
(definput lamps :float)
;half the road's width, how far along it the start is, and how long it is
(definput half :float)
(definput start :float)
(definput round :float)

(defvarying place :vec3)
(defvarying facing :vec3)
(defvarying marks :vec3)
(defvarying fade :float)

(defconst tarmac (vec3 0.22 0.23 0.25))
(defconst paint (vec3 0.92 0.92 0.90))
(defconst kerb_red (vec3 0.78 0.10 0.08))
(defconst concrete (vec3 0.60 0.58 0.54))
;the edge line, how far in from the edge and how wide; how long a kerb's
;block is; how wide the start line and its squares; and from how far to
;how far the marks fade to their mean, smaller than a pixel there, as
;they would sparkle
(defconst mark_near 60.0)
(defconst mark_far 220.0)
(defconst line_in 0.3)
(defconst line_wide 0.25)
(defconst kerb_block 1.5)
(defconst wall_block 3.0)
(defconst start_wide 1.6)
(defconst square 0.8)

(defun main :vec4 ((frag :vec2))
	(defq n (normalize facing) along (:x marks) across (abs (:y marks))
		colour (* tarmac (+ 0.9 (* 0.2 (noise2 (* (:xz place) 1.7)))))
		fine (ease mark_near mark_far (length (- place eye))))
	(if (> (:z marks) 0.5)
		(progn
			(setq colour (* concrete (+ 0.9 (* 0.15 (noise2 (* (:xz place) 0.9))))))
			;a parapet, red and white blocks along it, their mean far off
			(if (> (:z marks) 1.5)
				(progn
					(if (< (fract (/ along (* 2.0 wall_block))) 0.5) (setq colour kerb_red) (setq colour paint))
					(setq colour (mix colour (* 0.5 (+ kerb_red paint)) fine)))))
		(progn
			;the edge lines, wider and fainter as they go off, as much paint
			(defq wide (+ line_wide (* fine 0.6)))
			(if (< (abs (- across (- half line_in))) (* wide 0.5))
				(setq colour (mix colour paint (/ line_wide wide))))
			;the kerbs, red and white blocks, their mean far off
			(if (> across half)
				(progn
					(if (< (fract (/ along (* 2.0 kerb_block))) 0.5) (setq colour kerb_red) (setq colour paint))
					(setq colour (mix colour (* 0.5 (+ kerb_red paint)) fine))))
			;the start, a chequer across the road
			(defq d (- along start))
			(setq d (- d (* round (floor (+ (/ d round) 0.5)))))
			(if (and (< (abs d) start_wide) (< across half))
				(progn
					(if (< (fract (* 0.5 (+ (floor (/ along square)) (floor (/ (:y marks) square))))) 0.25)
						(setq colour paint) (setq colour tarmac))
					(setq colour (mix colour (* 0.5 (+ paint tarmac)) fine))))))
	(defq more (lamp-light place n lamp lamp_way lamp_side lamp_up lamps) light daylight)
	(vec4 (lit colour n sun light above haze fade more) 1.0))
