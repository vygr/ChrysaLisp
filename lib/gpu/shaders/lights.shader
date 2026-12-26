;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The light of lights that come and go, bolts, flashes, a missile's
; motor, on a place: eight of them, the nearest, as lib/gpu/lights.inc
; gives them. The app's pixel shader has the inputs, an imported file
; having none, and adds their light to what a place has:
;
;	(definput :vec4 light0 light1 light2 light3 light4 light5 light6 light7)
;	(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7)
;	(definput :float lights_on)
;	...
;	(if (> lights_on 0.0) (setq all (+ all
;		(lights-four light0 light1 light2 light3 hue0 hue1 hue2 hue3 place n)
;		(lights-four light4 light5 light6 light7 hue4 hue5 hue6 hue7 place n))))
;
; An app whose things are small has lights that go less far, (lights-within),
; each half as bright so far off as it says.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how far off a light is half as bright, if an app does not say
(defconst light_reach 12.0)

;the light of one, where it is and how bright, 0 none, of a colour, on a
;place of its normal, half as bright at reach; none from one not there, or so far off it would be
;under a hundredth
(defun light-one :vec3 (:vec4 b :vec3 hue p n :float reach)
	(defq v (- (:xyz b) p) dd (dot v v))
	(if (> dd (* (:w b) (* 100.0 reach reach))) (return (vec3 0.0)))
	(defq d (max (sqrt dd) (/ reach 24.0))
		fall (/ (:w b) (+ 1.0 (* (/ d reach) (/ d reach)))))
	(* hue (* fall (+ (max (dot n (/ v d)) 0.0) 0.15))))

;the light of four, that go so far, and of four that go as far as they do if
;an app does not say
(defun lights-within :vec3 (:vec4 a b c d :vec3 hue_a hue_b hue_c hue_d p n :float reach)
	(+ (light-one a hue_a p n reach) (light-one b hue_b p n reach) (light-one c hue_c p n reach) (light-one d hue_d p n reach)))

(defun lights-four :vec3 (:vec4 a b c d :vec3 hue_a hue_b hue_c hue_d p n)
	(lights-within a b c d hue_a hue_b hue_c hue_d p n light_reach))
