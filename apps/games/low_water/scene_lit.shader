;SPDX-FileCopyrightText: 2026 Anthony Green <green@moxielogic.com>
;SPDX-License-Identifier: GPL-3.0-or-later
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Low Water, all that is solid and all that is wet, lit, a pixel shader for
; box_vertex.shader and water_vertex.shader, from Anthony Green's
; platform/data.lisp. What a thing is made of is its colour and its kind:
; 0 a poured floor with its puddles, 1 a concrete wall, its seams, ties
; and tide mark, 2 paint worn to steel at its edges, 3 that in hazard
; stripes, 4 brushed steel, 5 a grating, 6 water, 7 light itself, and 8 a
; rusted pipe. It is lit by the nearest sixteen lamps, each of which also
; glows in the fog between, by the sector's own sky and ground, and by the
; runner's torch. A machine that is a threat has a warm rim, so it is seen
; in the dark. The weapon held has a light of its own. raw is 1 for a
; picture that goes on to the passes that make its glow, and 0 for one
; shown as it is, grade.shader, when the nodes draw it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./grade.shader")

(definput :vec3 eye look_way right_way)
;the fog and how thick it is, the light from above and from below, by the
;sector's looks
(definput :vec3 fog sky ground)
(definput :float thick tide)
;seconds, how bright lightning is, how high the water stands, the torch,
;whether this is the weapon held, and is it raw
(definput :float time flash water torch held raw)
;the frame's size, and how it is graded
(definput :vec2 frame)
(definput :vec4 mood)
;each lamp's place and how far it reaches, and its colour
(definput :vec4 lamp0 lamp1 lamp2 lamp3 lamp4 lamp5 lamp6 lamp7 lamp8 lamp9 lamp10 lamp11 lamp12 lamp13 lamp14 lamp15)
(definput :vec3 hue0 hue1 hue2 hue3 hue4 hue5 hue6 hue7 hue8 hue9 hue10 hue11 hue12 hue13 hue14 hue15)

(defvarying :vec3 place normal local extent)
(defvarying :vec4 made)
(defvarying :vec2 shine)
(defvarying :float foam)

(defun hash :float (:vec2 q)
	(fract (* (sin (dot q (vec2 127.1 311.7))) 43758.5453)))

(defun noise :float (:vec2 q)
	(defq i (floor q) f (fract q))
	(setq f (* f f (- 3.0 (* f 2.0))))
	(mix (mix (hash i) (hash (+ i (vec2 1.0 0.0))) (:x f))
		(mix (hash (+ i (vec2 0.0 1.0))) (hash (+ i (vec2 1.0 1.0))) (:x f)) (:y f)))

(defun fbm :float (:vec2 q)
	(+ (* 0.5 (noise q)) (* 0.25 (noise (+ (* q 2.03) 7.1))) (* 0.125 (noise (+ (* q 4.07) 3.3)))))

(defun after :float (:float edge x)
	(if (< x edge) 0.0 1.0))

(defun half_off :vec2 (:vec2 q)
	;how far each is from the middle of its cell
	(abs (- (fract q) 0.5)))

(defun lamp :vec3 (:vec4 at :vec3 n v :float gloss far)
	;how much of a lamp's light falls on a place, how much of it shines
	;off, and how much of it hangs in the air on the way
	(defq to (- (:xyz at) place) d (max (length to) 0.001) near (clamp (- 1.0 (/ d (max (:w at) 0.001))) 0.0 1.0)
		lit 0.0 shone 0.0 hung 0.0)
	(when (> near 0.0)
		(setq near (* near near) to (/ to d) lit (* near (max (dot n to) 0.0))
			shone (* near (pow (max (dot n (normalize (+ to v))) 0.0001) gloss))))
	(when (< held 0.5)
		(defq from (- (:xyz at) eye) t (clamp (- (dot from v)) 0.0 far) off (length (+ from (* v t))))
		(setq hung (/ (* 0.016 (:w at)) (+ 1.0 (* 18.0 off off)))))
	(vec3 lit shone hung))

(defun shown :vec4 (:vec3 c :float alpha :vec2 frag)
	(if (> raw 0.5) (vec4 (packed c) alpha)
		(vec4 (graded c (/ frag frame) mood time) alpha)))

(defun main :vec4 (:vec2 frag)
	(defq kind (floor (+ (:w made) 0.5)) base (* (:xyz made) (:xyz made)) n (normalize normal)
		to_eye (- eye place) far (max (length to_eye) 0.0001) v (/ to_eye far) glow (:x shine))
	(if (= kind 7.0)
		(return (shown (* base glow) 1.0 frag)))
	(defq flat (abs (:y n)) side (abs (:x n)) a (/ (* 2.0 (abs local)) (max extent (vec3 0.001)))
		uv (:xz place) ends (:xz a) span (* 0.5 (:xz extent)))
	;which way the face is, and so its own across and up
	(when (<= flat 0.5)
		(if (> side 0.5)
			(setq uv (:zy place) ends (:zy a) span (* 0.5 (:zy extent)))
			(setq uv (:xy place) ends (:xy a) span (* 0.5 (:xy extent)))))
	(defq edge (* (min (* (- 1.0 (:x ends)) (:x span)) (* (- 1.0 (:y ends)) (:y span))) (+ 1.0 (* 5.0 held)))
		rough (fbm (* uv 1.7)) fine (noise (* uv 11.0)) gloss 24.0 shiny 0.25 alpha 1.0 wet 0.0)
	(cond
		((= kind 0.0)
			(defq seam (* 1.5 (half_off (+ (/ uv 1.5) 0.5))) line (- 1.0 (ramp 0.0 0.025 (min (:x seam) (:y seam)))))
			(setq base (* base (+ 0.72 (* 0.45 rough)) (+ 0.93 (* 0.1 fine)) (- 1.0 (* 0.45 line)))
				wet (ramp 0.46 0.56 (fbm (+ (* uv 0.45) 3.0))) base (* base (- 1.0 (* 0.45 wet)))
				gloss (mix 18.0 140.0 wet) shiny (mix 0.15 1.4 wet)))
		((= kind 1.0)
			(defq cell (/ uv (vec2 1.5 1.0)) seam (half_off cell)
				line (- 1.0 (ramp 0.0 0.012 (* 1.5 (min (- 0.5 (:x seam)) (- 0.5 (:y seam))))))
				tie (- 1.0 (ramp 0.02 0.035 (length (* (- (fract (* cell (vec2 2.0 1.0))) 0.5) (vec2 0.75 1.0)))))
				streak (* (noise (* uv (vec2 7.0 0.35))) (- 1.0 (ramp 0.5 3.4 (:y place))))
				mark (+ tide (* 0.06 (sin (* 1.3 (:x uv)))) (* 0.05 rough))
				below (- 1.0 (ramp (- mark 0.04) (+ mark 0.02) (:y place))))
			(setq base (* base (+ 0.7 (* 0.5 rough)) (+ 0.92 (* 0.12 fine)))
				base (* base (- 1.0 (* 0.35 line)) (- 1.0 (* 0.5 tie)) (- 1.0 (* 0.35 streak)))
				base (mix base (* base (vec3 0.46 0.55 0.45)) below)
				base (* base (- 1.0 (* 0.35 (- 1.0 (ramp 0.0 0.07 (abs (- (:y place) mark)))))))
				wet (max (* 0.6 below) (- 1.0 (ramp water (+ water 0.25) (:y place))))
				gloss (mix 14.0 70.0 wet) shiny (mix 0.12 0.8 wet)))
		((or (= kind 2.0) (= kind 3.0))
			(if (= kind 3.0) (setq base (mix base (vec3 0.012) (after 0.5 (fract (* 1.25 (+ (:x uv) (:y uv))))))))
			(defq wear (- 1.0 (ramp 0.0 (+ 0.025 (* 0.05 rough)) edge)))
			(setq wear (max wear (* (after 0.9 (noise (* uv 38.0))) (after 0.55 rough)))
				base (mix (* base (+ 0.85 (* 0.3 rough))) (vec3 0.2704 0.2809 0.3025) (* wear 0.8))
				base (* base (- 1.0 (* 0.4 rough (- 1.0 (ramp -0.5 0.0 (/ (:y local) (max (:y extent) 0.001)))))))
				gloss (mix 36.0 90.0 wear) shiny (mix 0.35 0.9 wear)
				base (* base (+ 1.0 (* 0.5 (- 1.0 (ramp 0.0 0.012 edge)))))))
		((= kind 4.0)
			(defq brushed (noise (+ (* uv (vec2 40.0 1.5)) (* 9.0 (:xz n)))))
			(setq base (* base (+ 0.8 (* 0.35 brushed)) (+ 1.0 (* 0.8 (- 1.0 (ramp 0.0 0.008 edge))))) gloss 80.0 shiny 0.9))
		((= kind 5.0)
			(defq g (half_off (* uv 7.0)) hole (- 1.0 (after 0.36 (max (:x g) (:y g)))))
			(setq base (* base (mix 1.0 0.08 hole) (+ 0.8 (* 0.3 rough))) gloss 60.0 shiny (mix 0.7 0.05 hole)))
		((= kind 6.0)
			(defq w (:xz place)
				rx (+ (sin (+ (* 3.1 (:x w)) (* 1.7 time) (sin (+ (* 1.3 (:y w)) time)))) (* 0.6 (- (noise (+ (* w 2.0) (* time 0.6))) 0.5)))
				rz (+ (sin (+ (- (* 2.7 (:y w)) (* 1.3 time)) (sin (* 1.7 (:x w))))) (* 0.6 (- (noise (+ (- (* w 2.0) (* time 0.5)) 9.0)) 0.5))))
			(setq n (normalize (+ n (vec3 (* 0.06 rx) 0.0 (* 0.06 rz)))))
			(defq slant (+ 0.04 (* 0.96 (pow (max (- 1.0 (max (dot n v) 0.0)) 0.0001) 5.0)))
				froth (ramp 0.58 0.78 (+ (* 0.6 (noise (+ (* w 1.7) (vec2 (* 0.35 time) (* -0.2 time))))) (* 0.4 (noise (- (* w 5.0) (* time 0.5))))))
				crest (clamp (* (clamp foam 0.0 1.0) (+ 0.75 (* 0.5 (noise (+ (* w 3.0) (* time 1.5)))))) 0.0 1.0))
			(setq base (* base (+ 0.8 (* 0.4 (noise (+ (* w 0.8) (* time 0.15))))))
				base (+ base (* (vec3 0.1 0.13 0.13) froth (after 0.5 (:y n)))) base (mix base (vec3 0.62 0.68 0.68) crest)
				gloss 220.0 shiny 2.2 wet 1.0 alpha (mix 0.72 0.96 slant))
			;a film of it is nearly clear, how clear is its glow, less than 0
			(if (< glow 0.0) (setq alpha (* alpha (- glow))))
			(setq alpha (max alpha (* 0.95 crest)) base (mix base (* fog 0.9) (* slant 0.6))))
		(:t (defq rust (ramp 0.45 0.7 (fbm (+ (* uv 3.0) (* 4.0 (:xy n))))))
			(setq base (mix base (* (vec3 0.1764 0.0484 0.0144) (+ 0.7 (* 0.5 fine))) rust)
				gloss (mix 60.0 10.0 rust) shiny (mix 0.8 0.1 rust))))
	;the light that is everywhere, less of it down at a wall's foot and up
	;under a ceiling
	(defq open 1.0)
	(if (and (< flat 0.5) (< held 0.5))
		(setq open (* (mix 0.45 1.0 (ramp 0.0 0.7 (:y place))) (mix 1.0 0.6 (ramp 2.6 3.2 (:y place))))))
	(defq lit (* (mix ground sky (+ 0.5 (* 0.5 (:y n)))) open (+ 1.0 (* 5.0 flash))) sheen (vec3 0.0) haze (vec3 0.0) got (vec3 0.0))
	(setq got (lamp lamp0 n v gloss far) lit (+ lit (* hue0 (:x got))) sheen (+ sheen (* hue0 (:y got))) haze (+ haze (* hue0 (:z got))))
	(setq got (lamp lamp1 n v gloss far) lit (+ lit (* hue1 (:x got))) sheen (+ sheen (* hue1 (:y got))) haze (+ haze (* hue1 (:z got))))
	(setq got (lamp lamp2 n v gloss far) lit (+ lit (* hue2 (:x got))) sheen (+ sheen (* hue2 (:y got))) haze (+ haze (* hue2 (:z got))))
	(setq got (lamp lamp3 n v gloss far) lit (+ lit (* hue3 (:x got))) sheen (+ sheen (* hue3 (:y got))) haze (+ haze (* hue3 (:z got))))
	(setq got (lamp lamp4 n v gloss far) lit (+ lit (* hue4 (:x got))) sheen (+ sheen (* hue4 (:y got))) haze (+ haze (* hue4 (:z got))))
	(setq got (lamp lamp5 n v gloss far) lit (+ lit (* hue5 (:x got))) sheen (+ sheen (* hue5 (:y got))) haze (+ haze (* hue5 (:z got))))
	(setq got (lamp lamp6 n v gloss far) lit (+ lit (* hue6 (:x got))) sheen (+ sheen (* hue6 (:y got))) haze (+ haze (* hue6 (:z got))))
	(setq got (lamp lamp7 n v gloss far) lit (+ lit (* hue7 (:x got))) sheen (+ sheen (* hue7 (:y got))) haze (+ haze (* hue7 (:z got))))
	(setq got (lamp lamp8 n v gloss far) lit (+ lit (* hue8 (:x got))) sheen (+ sheen (* hue8 (:y got))) haze (+ haze (* hue8 (:z got))))
	(setq got (lamp lamp9 n v gloss far) lit (+ lit (* hue9 (:x got))) sheen (+ sheen (* hue9 (:y got))) haze (+ haze (* hue9 (:z got))))
	(setq got (lamp lamp10 n v gloss far) lit (+ lit (* hue10 (:x got))) sheen (+ sheen (* hue10 (:y got))) haze (+ haze (* hue10 (:z got))))
	(setq got (lamp lamp11 n v gloss far) lit (+ lit (* hue11 (:x got))) sheen (+ sheen (* hue11 (:y got))) haze (+ haze (* hue11 (:z got))))
	(setq got (lamp lamp12 n v gloss far) lit (+ lit (* hue12 (:x got))) sheen (+ sheen (* hue12 (:y got))) haze (+ haze (* hue12 (:z got))))
	(setq got (lamp lamp13 n v gloss far) lit (+ lit (* hue13 (:x got))) sheen (+ sheen (* hue13 (:y got))) haze (+ haze (* hue13 (:z got))))
	(setq got (lamp lamp14 n v gloss far) lit (+ lit (* hue14 (:x got))) sheen (+ sheen (* hue14 (:y got))) haze (+ haze (* hue14 (:z got))))
	(setq got (lamp lamp15 n v gloss far) lit (+ lit (* hue15 (:x got))) sheen (+ sheen (* hue15 (:y got))) haze (+ haze (* hue15 (:z got))))
	(when (> torch 0.0)
		(defq cone (ramp 0.72 0.96 (- (dot v look_way))) shed (/ (* torch cone 0.5) (+ 1.0 (* 0.35 far far)))
			face (max (dot n v) 0.0001))
		(setq lit (+ lit (* (vec3 1.0 0.93 0.8) face shed))
			sheen (+ sheen (* (vec3 1.0 0.93 0.8) (pow face gloss) shed 0.6))))
	(when (> held 0.5)
		;a warm light high on the left and a cool rim from behind
		(defq key (normalize (- (- (vec3 0.0 0.8 0.0) (* 0.45 right_way)) (* 0.35 look_way))))
		(setq lit (+ lit (* (vec3 0.16 0.18 0.21) (+ 0.5 (* 0.5 (max (:y n) 0.0)))) (vec3 0.06 0.055 0.05))
			lit (+ lit (* (vec3 0.22 0.2 0.17) (max (dot n right_way) 0.0)) (* (vec3 0.3 0.27 0.23) (max (dot n key) 0.0)))
			lit (+ lit (* (vec3 0.05 0.07 0.09) (pow (max (- 1.0 (max (dot n v) 0.0)) 0.0001) 4.0)))
			sheen (+ sheen (* (vec3 0.45 0.42 0.38) (pow (max (dot n (normalize (+ key v))) 0.0001) gloss)))))
	(defq c (+ (* base lit) (* sheen shiny (+ 0.2 (* 0.8 (max wet 0.4))))) rim (vec3 0.0) threat (:y shine))
	(if (> held 0.5) (setq c (+ c (* base 0.35 (- 1.0 (ramp 0.0 0.009 edge))))))
	(if (> glow 0.0) (setq c (+ c (* (vec3 1.0 0.85 0.7) glow))))
	(when (> threat 0.5)
		(defq graze (- 1.0 (max (dot n v) 0.0)) strength 0.0)
		(if (< threat 1.5)
			(setq strength (+ (* 0.3 (pow (max graze 0.0001) 2.5)) (* 0.22 (- 1.0 (ramp 0.0 (+ 0.012 (* far 0.0015)) edge)))))
			(setq strength (* 0.12 (pow (max graze 0.0001) 4.0))))
		(setq rim (* (vec3 1.0 0.36 0.18) strength) c (+ c (* base (if (< threat 1.5) 0.1 0.04)) rim)))
	(when (< held 0.5)
		(defq mist (* 0.35 (exp (* -1.6 (max (:y place) 0.0)))) hid (- 1.0 (exp (* -1.0 far thick (+ 1.0 mist)))))
		(setq c (+ (mix c (* fog (+ 1.0 (* 4.0 flash))) hid) (* haze (min 1.0 (* far 0.25))) (* rim hid 0.7))))
	(shown c alpha frag))
