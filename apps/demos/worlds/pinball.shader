;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, a pinball table, a theme's pixel shader, ./theme.shader: a painted
; playfield under a clear coat, rays and stars, with lamps let into it that
; go on and off in turn, and walls of rubber on chrome that the ball comes
; back off. By night the room is dark and the table is lit up.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn, is that only as
;far as the dark world is come, 1, over another theme's light one, and how
;lit the level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover only_dark lit_up)
(definput :float sun_on sun_texels sun_bias seconds)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

(defconst navy (vec3 0.03 0.07 0.2) teal (vec3 0.03 0.2 0.26) plum (vec3 0.17 0.04 0.2) rubber (vec3 0.75 0.05 0.07) chrome (vec3 0.85 0.88 0.92))

;where on a picture a place is, by whichever way its face looks
(defun over-it :vec2 (:vec3 at n)
	(if (> (abs (:y n)) 0.6) (:xz at) (if (> (abs (:x n)) (abs (:z n))) (:zy at) (:xy at))))

;what gloss shows of long lamps overhead, that slide over it as the eye goes
(defun gloss-at :float (:vec3 where from n)
	(defq d (- (* n (* 2.0 (dot n from))) from) s (+ (:xz where) (/ (* 3.0 (:xz d)) (max (abs (:y d)) 0.25))) p (abs (- (fract (* 0.21 (+ (:x s) (* 0.6 (:y s))))) 0.5)))
	(+ (* 0.75 (ease 0.36 0.45 p)) (* 0.25 (ease 0.1 0.45 p))))

;a lamp's colour, one of four, by a number of its own
(defun lamp-hue :vec3 (:float own)
	(if (< own 0.25) (vec3 1.0 0.25 0.12) (if (< own 0.5) (vec3 1.0 0.78 0.15) (if (< own 0.75) (vec3 0.2 1.0 0.45) (vec3 0.25 0.65 1.0)))))

;how far a place is outside a star of five points so big, below 0 in it
(defun star-far :float (:vec2 p :float big)
	(defq a (* "1.25664" (abs (- (fract (+ (/ (atan2 (:x p) (:y p)) "1.25664") 0.5)) 0.5))) q (* (length p) (vec2 (sin a) (cos a)))
		side (* big (vec2 0.2527 -0.6521)) from (- q (vec2 0.0 big)))
	(/ (- (* (:x from) (- (:y side))) (* (:y from) (- (:x side)))) (length side)))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near, less of that in
	;what shines
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light) shone (+ sky_light (* 0.25 near_light)))
	(defq n (normalize facing) dark (dark-at (length (- (:xz place) (:xz ball))) phase dark_from dark_to) shown (* cover (mix 1.0 dark only_dark))
		to_eye (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias) at (over-it local n)
		tint (vec3 0.0) own_light (vec3 0.0) shine 0.5 gloss 90.0 coat 0.0)
	(cond
		((is-kind (:x skin) +skin_floor)
			;the painting, four cells across: rays from a place of its own, and a star over them
			(defq big (floor (* 0.25 at)) own (lattice2 big) p (- (fract (* 0.25 at)) (vec2 0.5)) ray (ease -0.08 0.08 (sin (* 14.0 (atan2 (:y p) (:x p))))) far (length p) star (star-far p 0.2)
				base (mix navy (if (> own 0.5) teal plum) (* ray (ease 0.05 0.4 far))))
			(setq base (mix base (* (lamp-hue (lattice2 (+ big (vec2 7.0)))) 0.34) (- 1.0 (ease 0.0 0.006 star))))
			(setq base (mix base (vec3 0.5 0.46 0.36) (* 0.8 (- 1.0 (ease 0.002 0.006 (abs (- star 0.012)))))))
			;a lamp in the middle of each side of a cell, clear of what stands on it
			(defq q (* 1.0 at) hx (- (fract (+ q (vec2 0.5 0.0))) (vec2 0.5)) hz (- (fract (+ q (vec2 0.0 0.5))) (vec2 0.5)) first_one (< (length hx) (length hz)) h (if first_one hx hz) id (floor (if first_one (+ q (vec2 0.5 0.0)) (+ q (vec2 0.0 0.5)))) which (lattice2 (+ id (if first_one (vec2 0.0) (vec2 57.0 0.0))))
				r (length h) here (if (< (fract (* 7.0 which)) 0.45) 1.0 0.0) lit_now (* here (ease 0.5 0.62 (abs (- (* 2.0 (fract (- (* 0.13 (+ (:x id) (:y id))) (* 0.45 seconds)))) 1.0)))) hue (lamp-hue which))
			(setq tint (mix base (* hue 0.3) (* here (- 1.0 (ease 0.075 0.085 r)))) tint (mix tint (vec3 0.6 0.55 0.42) (* here (- 1.0 (ease 0.004 0.009 (abs (- r 0.09))))))
				own_light (* hue lit_now (+ (* (mix 0.7 1.2 dark) (- 1.0 (ease 0.03 0.085 r))) (* (mix 0.12 0.3 dark) (- 1.0 (ease 0.0 0.3 r))))) coat 1.0))
		((is-kind (:x skin) +skin_pit)
			;the hole a ball drains by, a ring of lamps that runs down it
			(defq y (- (:y local)) ring (abs (- (fract (- (* 1.6 y) (* 0.8 seconds))) 0.5)))
			(return (vec4 (min (* lit_up (+ (* (down-dim (:y local)) 0.8 navy sky) (* (down-dim (* 0.7 (:y local))) (lamp-hue (fract (* 0.31 (floor (- (* 1.6 y) (* 0.8 seconds)))))) (+ (* 0.9 (- 1.0 (ease 0.03 0.08 ring))) (* 0.2 (- 1.0 (ease 0.0 0.35 ring))))))) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_steel)
			(return (vec4 (min (* lit_up (+ (seam-at local n skin) (metal steel_tint n to_eye sun sun_light shone reach))) (vec3 1.0)) shown)))
		((kind-from (:x skin) +skin_silver)
			(return (vec4 (min (* lit_up (metal (if (is-kind (:x skin) +skin_gold) gold_tint silver_tint) n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
		((is-kind (:x skin) +skin_ground)
			(setq tint (* (mix (vec3 0.09 0.05 0.03) (vec3 0.02 0.018 0.03) dark) (+ 0.7 (* 0.5 (noise2 (vec2 (* 2.0 (:x at)) (* 30.0 (:y at)))))))))
		((> (:y n) 0.6)
			;a wall's top: rubber, a wire of chrome down it, a post at each cell
			(defq along_z (> (:z skin) 0.5) framed (is-kind (:x skin) +skin_frame) off (if framed (- (fract (* 2.0 (if along_z (:x at) (:y at)))) 0.5) (- (fract (+ (if along_z (:x local) (:z local)) 0.5)) 0.5))
				u (if along_z (:z local) (:x local)) v (if framed (* 0.5 off) off) post (length (vec2 (- (fract (+ u 0.5)) 0.5) v)))
			(if (or (< (abs v) 0.012) (and (not framed) (> post 0.03) (< post 0.05))) (return (vec4 (min (* lit_up (metal chrome n to_eye sun sun_light shone reach)) (vec3 1.0)) shown)))
			(setq tint (if (< post 0.05) (vec3 0.8 0.78 0.7) (mix rubber (* 0.45 rubber) dark)) shine 0.3 gloss 20.0
				own_light (* dark (vec3 1.0 0.18 0.3) (- 1.0 (ease 0.0 0.06 (abs v))) (+ 0.35 (* 0.5 (pow (fract (- (* 0.5 u) seconds)) 6.0))))))
		(:t ;its side: a band of rubber on chrome, lit from under by night
			(defq y (:y at) band (abs (- y 0.33)))
			(if (> band 0.1) (return (vec4 (min (* lit_up (+ (metal chrome n to_eye sun sun_light shone reach) (* (mix 0.1 0.5 dark) (vec3 1.0 0.4 0.5) (- 1.0 (ease 0.0 0.2 y))))) (vec3 1.0)) shown)))
			(setq tint (* (mix (vec3 0.8 0.78 0.7) (vec3 0.4 0.36 0.4) dark) (+ 0.6 (* 0.4 (- 1.0 (ease 0.03 0.1 band))))) shine 0.2 gloss 16.0)))
	(defq edge (pow (- 1.0 (max (dot n to_eye) 0.0)) 4.0) shows (* coat (gloss-at place to_eye n) (+ (mix 0.13 0.05 dark) (* 0.4 edge))))
	(vec4 (min (* lit_up (+ own_light (* (vec3 shows) (+ 0.35 (* 0.65 reach))) (lit tint n to_eye sun sun_light sky reach (* (:y skin) (ball-dim place n ball)) shine gloss))) (vec3 1.0)) shown))
