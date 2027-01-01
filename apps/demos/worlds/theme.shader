;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what every theme's pixel shader imports: which world is seen
; where, and how the light falls. A theme is its own main and its own
; pictures, ./wood.shader, and says only what colour a place is and how it
; shines in each world.
;
; One fade goes from one look to another, whether to the other world, fast,
; or to the next level, slower: phase is how far it has gone, 0 to 1, from
; dark_from to dark_to, 0 the light world and 1 the dark; it begins by the
; ball and spreads. What is in one of the two only, a wall, a thing, is
; seen through by cover as it comes or goes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/shadows.shader")
(import "lib/gpu/shaders/noise.shader")
(import "lib/gpu/shaders/kind.shader")
(import "./marks.inc")

;the colours of the metals a face may be of, and how wide the fade's edge
;is, cells, and how far it goes to be over
(defconst silver_tint (vec3 0.92 0.94 0.97) gold_tint (vec3 1.0 0.72 0.26) steel_tint (vec3 0.3 0.32 0.37) seam (vec3 0.62 0.3 1.0)
	fade_wide 3.0 fade_far 16.0)

;how much of the dark world is seen so far from the ball, 0 the light to 1
;the dark
(defun dark-at :float (:float far phase dark_from dark_to)
	(defq edge (* phase (+ fade_far fade_wide)))
	(mix dark_from dark_to (- 1.0 (ease (- edge fade_wide) edge far))))

;how much of the light from all round the ball leaves a place facing n
(defun ball-dim :float (:vec3 at n :vec4 ball)
	(defq d (- (:xyz ball) at) far2 (max (dot d d) 0.0001))
	(- 1.0 (* 0.85 (clamp (/ (* (max (dot n d) 0.0) (:w ball) (:w ball)) (* far2 (sqrt far2))) 0.0 1.0))))

;how much light of four lamps, xs east and zs south and all so high, comes
;to a place of normal n: none past lamp_far, squared, and some of it round
;corners. All four are worked out at once, as it is for all that is drawn
(defconst lamp_far 7.3)
(defun lamps-at :float (:vec4 xs zs :float high :vec3 at n)
	(defq dx (- xs (:x at)) dz (- zs (:z at)) dy (- high (:y at))
		far (+ (* dx dx) (* dz dz) (* dy dy)) left (max (- 1.0 (/ far lamp_far)) (vec4 0.0))
		on (max (+ (* dx (:x n)) (* dz (:z n)) (* dy (:y n))) (vec4 0.0)))
	(dot (* left left) (/ (+ 0.22 (/ (* 0.78 on) (sqrt (+ far 0.0001)))) (+ far 0.4))))

;a place's colour in the light: tint its own, n the way it faces, sun the
;way to the light, reach how much of that gets there and dim how much of
;the light from all round; shine how much it glints, 0 to 1, and gloss how
;tight that is
(defun lit :vec3 (:vec3 tint n to_eye sun sun_light sky_light :float reach dim shine gloss)
	(defq turn (max (dot n sun) 0.0) half (normalize (+ to_eye sun))
		glint (* shine reach (pow (max (dot n half) 0.0) gloss)))
	(+ (* tint (+ (* sky_light dim (+ 0.7 (* 0.3 (:y n)))) (* sun_light turn reach (+ 0.35 (* 0.65 dim)))))
		(* sun_light glint)))

;a polished metal's colour in the light, as (lit): it shows what is over it,
;the light of the room high up and the dark of the box low down
(defun metal :vec3 (:vec3 tint n to_eye sun sun_light sky_light :float reach)
	(defq d (- (* n (* 2.0 (dot n to_eye))) to_eye) up (ease -0.1 0.9 (:y d)) near (max (dot d sun) 0.0))
	(* tint (+ (* sky_light (+ 0.25 (* 1.5 up))) (* sun_light (+ (* reach 0.45 (max (dot n sun) 0.0)) (* 0.35 (pow near 6.0)) (* (+ 0.3 (* 0.7 reach)) 1.6 (pow near 60.0)))))))

;the light of the seam of a wall of steel, there in both worlds, along the
;middle of its top and down its sides, at and n of the level, mark its own
(defun seam-at :vec3 (:vec3 at n mark)
	(defq over (if (> (:z mark) 0.5) (:x at) (:z at)) off (abs (- (fract (+ over 0.5)) 0.5)))
	(* seam (if (> (:y n) 0.8) (+ (* 1.6 (- 1.0 (ease 0.008 0.02 off))) (* 0.5 (- 1.0 (ease 0.0 0.06 off))))
		(* 0.5 (- 1.0 (ease 0.0 0.09 (abs (- (:y at) 0.25))))))))

;how much of the light from over it is left so far down a hole, y of the
;floor 0
(defun down-dim :float (:float y)
	(/ 1.0 (+ 1.0 (* 2.2 y y))))

;how much of the sun gets to a place, (shadows-reach), of a shade that is only
;so strong, 0 to 1, as one level or world gives way to another
(defun sun-part :float (:vec3 at facing way :float strong)
	(if (<= strong 0.0) (return 1.0))
	(mix 1.0 (shadows-reach at facing way) strong))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;a face's normal, leant as a picture has it
(defun leant :vec3 (:vec3 n :vec4 w :float much)
	(defq x (* much (- (:x w) 0.5)) y (* much (- (:y w) 0.5)))
	(normalize (+ n (if (> (abs (:y n)) 0.6) (vec3 x 0.0 y) (if (> (abs (:x n)) (abs (:z n))) (vec3 0.0 y x) (vec3 x y 0.0))))))

;what gloss shows of long lamps overhead, that slide over it as the eye goes
(defun gloss-at :float (:vec3 where from n)
	(defq d (- (* n (* 2.0 (dot n from))) from) s (+ (:xz where) (/ (* 3.0 (:xz d)) (max (abs (:y d)) 0.25))) p (abs (- (fract (* 0.21 (+ (:x s) (* 0.6 (:y s))))) 0.5)))
	(+ (* 0.75 (ease 0.36 0.45 p)) (* 0.25 (ease 0.1 0.45 p))))

;the net of light the top of the water throws on what is under it at a time,
;0 to 1
(defun net-at :float (:vec2 at :float seconds)
	(defq a (- 1.0 (abs (- (* 2.0 (noise2 (+ (* 2.3 at) (vec2 (* 0.35 seconds) (* 0.21 seconds))))) 1.0)))
		b (- 1.0 (abs (- (* 2.0 (noise2 (- (* 3.1 at) (vec2 (* 0.27 seconds) (* -0.33 seconds))))) 1.0))))
	(pow (* a b) 5.0))
