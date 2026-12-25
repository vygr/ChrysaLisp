;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Worlds, what is on a level's floor, a pixel shader for
; ./level_vertex.shader: a low disc for each, its edge brass, its face its
; sign, lit of itself so it is seen in any light. What ends a try is red
; and nothing else is, in every theme; the two ends of a jump are of one
; colour, and so are a gate and its key, with as many marks on each. Glue is
; no disc but a pool, and strings of it hang on to the ball; and a tunnel's
; mouth is seen down into, the ball in it too. A spring is a coil of steel,
; along the way it flings, that gives a kick now and then. A
; flipper's pad has marks that run the way it bats, and its bat stands on it.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")
(import "./theme.shader")

;what every shader of a level is given, ./look.inc's: the way to the light,
;its colour, the light from all round, the eye; the ball, its place and how
;big it is; the fade, how much there is of what is drawn and how lit the
;level is, ./theme.shader; and the light's map
(definput :vec3 sun sun_light sky_light eye)
(definput :vec4 ball)
(definput :float phase dark_from dark_to cover lit_up)
(definput :float sun_on sun_texels sun_bias)
;the lamps there are, how far east and south each is, four and four, how
;high they all are, and their light, ./theme.shader's (lamps-at)
(definput :vec4 lamps_x lamps_z more_x more_z)
(definput :float lamps_y)
(definput :vec3 lamp_light)

(defvarying :vec3 place facing local skin sun_at)

;which sign, a +trick of ./board.inc, or one of ./look.inc's +look_sign, sign_ring where the ball began, sign_hidden on a roof that hides something, sign_bat for a flipper's, sign_machine for a crusher,
;a laser or a furnace, sign_gate, its colour, the way a wind goes as a
;turn, or which gate or key it is, or which part of a machine, a +look_part, how it is lit, 1 as it is and more as it flares, and the time
(definput :float sign)
(definput :vec3 colour)
(definput :float turn bright seconds)

(defconst sign_trap 2.0 sign_enemy 3.0 sign_wind 4.0 sign_speed 5.0 sign_heavy 6.0 sign_light 7.0 sign_jump 8.0 sign_fill 9.0 sign_drain 10.0 sign_key 11.0 sign_help 12.0 sign_glue 13.0 sign_tunnel 14.0 sign_magnet 16.0 sign_spring 17.0 sign_flipper 18.0
	;those that are of no trick, and the parts of a machine
	sign_ring 0.0 sign_hidden -1.0 sign_bat -2.0 sign_machine -3.0 sign_gate 40.0
	part_jaw 0.0 part_ram 1.0 part_plate 2.0 part_burnt 3.0 part_post 4.0 part_beam 5.0 part_fire 6.0 part_door 7.0
	;how wide a pool of glue may be, ./look.inc's +look_glue
	glue_wide 0.48
	;and a mouth of a tunnel, its +look_mouth
	mouth_wide 0.38
	brass (vec3 0.75 0.56 0.27) face (vec3 0.06 0.06 0.075))

;1 on a shape of distance d, 0 off it
(defun ink :float (:float d)
	(- 1.0 (ease -0.02 0.02 d)))

;how far p is from the line a to b
(defun line-to :float (:vec2 p a b)
	(defq to (- b a) k (clamp (/ (dot (- p a) to) (dot to to)) 0.0 1.0))
	(length (- p (+ a (* to k)))))

;how far p is off an arrow pointing down y, its head and its shaft
(defun arrow :float (:vec2 p)
	(defq x (abs (:x p)) y (:y p))
	(min (max (* 0.72 (- x (* 0.92 (+ y 0.68)))) (+ y 0.08)) (max (- x 0.17) (max (- -0.12 y) (- y 0.62)))))

;a string of gum from a to b, thinner towards the middle the longer it is
(defun strand :float (:vec2 p a b)
	(defq to (- b a) long (dot to to) k (clamp (/ (dot (- p a) to) (max long 0.001)) 0.0 1.0) wide (- 0.07 (* 0.2 k (- 1.0 k) (min 1.0 long))))
	(- 1.0 (ease (- wide 0.02) (+ wide 0.02) (length (- p (+ a (* to k)))))))

(defun signed :float (:vec2 p)
	(defq r (length p) out 0.0)
	(cond
		((< sign (+ sign_hidden 0.5))
			;what is under here: a question, its hook, its stem and its dot
			(defq q (- p (vec2 0.0 -0.22)) a (atan2 (:x q) (- 0.0 (:y q))))
			(setq out (max (ink (max (- (abs (- (length q) 0.3)) 0.1) (- (- 0.0 a) 1.35))) (max (ink (- (line-to p (vec2 0.0 0.1) (vec2 0.0 0.26)) 0.1)) (ink (- (length (- p (vec2 0.0 0.56))) 0.12))))))
		((< sign (+ sign_ring 0.5))
			;where the ball began: a ring, a bar in from each side of it, and a dot
			(defq q (abs p))
			(setq out (max (ink (- (abs (- r 0.55)) 0.06)) (max (ink (max (- (min (:x q) (:y q)) 0.06) (- (abs (- r 0.42)) 0.16))) (ink (- r 0.12))))))
		((< sign (+ sign_trap 0.5))
			;teeth going round a pit
			(defq a (+ (atan2 (:y p) (:x p)) (* seconds 1.5)) tooth (abs (- (fract (/ (* a 9.0) 6.2832)) 0.5)))
			(setq out (max (ink (- (abs (- r (+ 0.46 (* 0.5 tooth)))) 0.06)) (ink (- r 0.2)))))
		((< sign (+ sign_enemy 0.5))
			;two eyes and a mouth
			(defq q (vec2 (abs (:x p)) (:y p)))
			(setq out (max (ink (- (length (- q (vec2 0.28 -0.16))) 0.15)) (ink (- (line-to q (vec2 0.0 0.24) (vec2 0.4 0.4)) 0.07)))))
		((< sign (+ sign_wind 0.5))
			;an arrow, light running along it to its point
			(setq out (* (ink (arrow p)) (mix 0.4 1.0 (+ 0.5 (* 0.5 (cos (* 6.2832 (+ (* 0.8 (:y p)) (* seconds 1.1))))))))))
		((< sign (+ sign_speed 0.5))
			;a flash of lightning
			(setq out (ink (- (min (line-to p (vec2 0.18 -0.62) (vec2 -0.2 0.06)) (min (line-to p (vec2 -0.2 0.06) (vec2 0.2 -0.06)) (line-to p (vec2 0.2 -0.06) (vec2 -0.18 0.62)))) 0.09))))
		((< sign (+ sign_heavy 0.5))
			;a weight, its ring over it
			(defq wide (+ 0.3 (* 0.28 (:y p))))
			(setq out (max (ink (max (- (abs (- (:y p) 0.16)) 0.36) (- (abs (:x p)) wide))) (ink (- (abs (- (length (- p (vec2 0.0 -0.4))) 0.16)) 0.06)))))
		((< sign (+ sign_light 0.5))
			;a balloon, a glint on it, its string down from it
			(defq round (ink (- (length (* (- p (vec2 0.0 -0.2)) (vec2 1.12 1.0))) 0.4)))
			(setq out (max (* round (- 1.0 (* 0.75 (ink (- (line-to p (vec2 -0.2 -0.24) (vec2 -0.08 -0.42)) 0.05)))))
				(max (ink (- (line-to p (vec2 -0.06 0.27) (vec2 0.06 0.27)) 0.05)) (ink (- (max (abs (- (:x p) (* 0.07 (sin (* 11.0 (:y p)))))) (- (abs (- (:y p) 0.47)) 0.2)) 0.035))))))
		((< sign (+ sign_jump 0.5))
			;arms winding in
			(defq a (+ (atan2 (:y p) (:x p)) (* 7.0 r) (* seconds 3.0)))
			(setq out (* (ease -0.1 0.5 (cos (* 3.0 a))) (- 1.0 (ease 0.7 0.85 r)))))
		((> sign (- sign_flipper 0.5))
			;points, one after another, running the way it goes
			(setq out (* (ease -0.1 0.25 (cos (* 6.2832 (+ (* 1.9 (- (:y p) (* 0.75 (abs (:x p))))) (* 1.3 seconds)))))
				(ink (max (- (abs (:x p)) 0.42) (- r 0.76))))))
		((> sign (- sign_spring 0.5))
			;the point of an arrow, its coil drawn as steel
			(setq out (ink (max (* 0.72 (- (abs (:x p)) (* 0.92 (+ (:y p) 0.72)))) (+ (:y p) 0.3)))))
		((> sign (- sign_help 0.5))
			;a glass to look with, a glint in it, its handle down to a side
			(defq q (- p (vec2 -0.14 -0.14)))
			(setq out (max (ink (- (abs (- (length q) 0.34)) 0.07)) (ink (- (line-to p (vec2 0.17 0.17) (vec2 0.52 0.52)) 0.11))))
			(setq out (max out (* 0.6 (ink (- (line-to q (vec2 -0.17 -0.02) (vec2 -0.06 -0.15)) 0.04))))))
		((> sign (- sign_key 0.5))
			;a key, a tooth for the first gate, one more for each after it
			(setq out (max (ink (- (abs (- (length (- p (vec2 0.0 -0.38))) 0.2)) 0.075)) (ink (- (line-to p (vec2 0.0 -0.14) (vec2 0.0 0.6)) 0.07))))
			(setq out (max out (ink (- (line-to p (vec2 0.0 0.56) (vec2 0.27 0.56)) 0.065))))
			(if (> turn 0.5) (setq out (max out (ink (- (line-to p (vec2 0.0 0.34) (vec2 0.27 0.34)) 0.065)))))
			(if (> turn 1.5) (setq out (max out (ink (- (line-to p (vec2 0.0 0.12) (vec2 0.27 0.12)) 0.065))))))
		(:t ;more of what there is, or less
			(setq out (ink (- (line-to p (vec2 -0.45 0.0) (vec2 0.45 0.0)) 0.1)))
			(if (< sign (+ sign_fill 0.5)) (setq out (max out (ink (- (line-to p (vec2 0.0 -0.45) (vec2 0.0 0.45)) 0.1)))))))
	out)

;a little spark, a Z of three strokes, up from the end of a magnet, leant
;so much to a side
(defun spark :float (:vec2 p :float lean)
	(defq c (cos lean) s (sin lean) q (vec2 (- (* c (:x p)) (* s (:y p))) (+ (* s (:x p)) (* c (:y p)))))
	(- 1.0 (ease 0.013 0.036 (min (line-to q (vec2 0.05 -0.3) (vec2 -0.055 -0.17)) (min (line-to q (vec2 -0.055 -0.17) (vec2 0.055 -0.19)) (line-to q (vec2 0.055 -0.19) (vec2 -0.04 -0.05)))))))

;is one of the sparks there now: each comes and goes by itself
(defun sparks :float (:float which)
	(if (> (lattice2 (vec2 (floor (+ (* 9.0 seconds) (* 0.37 which))) which)) 0.35) 1.0 0.0))

;a gate: along its top and its sides a line of light, in as many parts as
;its key has teeth
(defun barred :float ()
	(defq part (abs (- (fract (* (+ turn 1.0) (+ (/ (:x local) 0.83) 0.5))) 0.5))
		off (if (> (:y facing) 0.9) (abs (:z local)) (abs (- (:y local) 0.3))))
	(* (- 1.0 (ease 0.018 0.032 off)) (- 1.0 (ease 0.34 0.38 part))))

(defun main :vec4 (:vec2 frag)
	;the light from all round, and from the lamps near
	(defq near_light (* lamp_light (+ (lamps-at lamps_x lamps_z lamps_y place (normalize facing)) (lamps-at more_x more_z lamps_y place (normalize facing)))) sky (+ sky_light near_light))
	(when (> sign (- sign_gate 0.5))
		(defq gn (normalize facing) bar (barred)
			gate (* lit_up (lit (vec3 0.3 0.31 0.35) gn (normalize (- eye place)) sun sun_light sky
				(sun-part sun_at gn sun sun_on sun_texels sun_bias) (* (:y skin) (ball-dim place gn ball)) 0.8 60.0)))
		(return (vec4 (min (+ (* gate (- 1.0 bar)) (* colour lit_up bright (+ (* bar (+ 0.9 (* 0.1 (sin (* seconds 3.0))))) 0.12))) (vec3 1.0)) cover)))
	(when (< sign (+ sign_machine 0.5))
		;a crusher's steel: a jaw, bars of its colour and ivory along the top
		;of it by its face, what pushes it, the plate it shuts over; and a
		;laser's, its plate, burnt where the beams go, a post, a light on it,
		;and a beam, hot, whiter the brighter it is
		(when (> turn (- part_door 0.5))
			;a trapdoor: two leaves of planks, a gap between, held by bands of
			;iron, in a frame with bars of its colour; gone, the more it is
			;open, and dark under it
			(defq p (vec2 (* 1.8 (:x local)) (:z local)) q (abs p) dn (normalize facing) frame (ease 0.375 0.385 (max (:x q) (:y q))) open (ease (- 0.39 (* 0.4 bright)) (- 0.4 (* 0.4 bright)) (:x q))
				plank (floor (* 7.0 (:y p))) groove (- 1.0 (ease 0.03 0.09 (abs (- (fract (* 7.0 (:y p))) 0.0)))) between (- 1.0 (ease 0.006 0.014 (:x q)))
				band (- 1.0 (ease 0.026 0.032 (abs (- (:y q) 0.24)))) bar (ease -0.1 0.1 (cos (* 42.0 (+ (:x p) (:y p)))))
				grained (noise3 (vec3 (* 7.0 (:x p)) (* 40.0 (:y p)) (* 3.0 plank)))
				leaf (mix (* (vec3 0.4 0.25 0.13) (+ 0.65 (* 0.3 grained) (* 0.25 (lattice2 (vec2 plank 5.0))))) (vec3 0.17 0.175 0.19) band))
			(setq leaf (* leaf (- 1.0 (* 0.85 (max between (* groove (- 1.0 band)))))))
			(defq seen (lit (mix leaf (mix (vec3 0.05 0.05 0.055) colour bar) frame) dn (normalize (- eye place)) sun sun_light sky
				(sun-part sun_at dn sun sun_on sun_texels sun_bias) (* (:y skin) (ball-dim place dn ball)) (mix 0.15 0.4 frame) 30.0))
			(return (vec4 (min (* lit_up (mix seen (vec3 0.004 0.004 0.006) (* bright (- 1.0 frame)))) (vec3 1.0)) cover)))
		(when (> turn (- part_fire 0.5))
			;a furnace: coals under a grate, a crust on them that is slow
			;to go by, white hot where that has opened, and a rim of iron
			(defq p (vec2 (* 1.8 (:x local)) (:z local)) slow (* 0.12 seconds) q (abs p) rim (ease 0.375 0.39 (max (:x q) (:y q)))
				bend (vec2 (noise3 (vec3 (* 5.0 p) slow)) (noise3 (vec3 (+ (* 5.0 p) (vec2 17.0)) slow)))
				vein (abs (- (noise3 (vec3 (+ (* 7.0 p) (* 1.6 bend)) (* 1.7 slow))) 0.5)) open (- 1.0 (ease 0.02 0.22 vein))
				heat (* bright (+ 0.3 (* 0.7 open) (* 0.12 (sin (+ (* 2.2 seconds) (* 9.0 (:x bend)))))))
				hot (+ (* colour heat 1.15) (* (vec3 0.25 0.62 0.3) (* bright open open)) (vec3 0.05 0.008 0.0))
				g (abs (- (fract (+ (* 9.0 p) (vec2 0.5))) (vec2 0.5))))
			(setq rim (max rim (ease 0.2 0.26 (max (:x g) (:y g)))))
			(return (vec4 (min (* lit_up (mix hot (lit (vec3 0.2 0.19 0.19) (normalize facing) (normalize (- eye place)) sun sun_light sky
				(sun-part sun_at (normalize facing) sun sun_on sun_texels sun_bias) (:y skin) 0.5 30.0) rim)) (vec3 1.0)) cover)))
		(if (> turn (- part_beam 0.5)) (return (vec4 (min (* lit_up (+ (* 0.9 colour) (* bright (vec3 0.75 0.6 0.55)))) (vec3 1.0)) cover)))
		(defq cn (normalize facing) top (ease 0.9 0.95 (:y cn)) bar (ease -0.1 0.1 (cos (* 38.0 (+ (:x local) (:z local)))))
			steel (vec3 0.36 0.38 0.43) painted (mix colour (vec3 0.88 0.86 0.8) bar) tint steel)
		(if (< turn (+ part_jaw 0.5)) (setq tint (mix steel painted (* top (- 1.0 (ease 0.085 0.095 (:z local)))))))
		(if (> turn (- part_plate 0.5)) (setq tint (mix (vec3 0.13 0.135 0.15) painted (* top (ease 0.17 0.18 (abs (:x local)))))))
		(when (> turn (- part_burnt 0.5))
			(defq q (abs (:xz local)) wide (vec2 (/ (:x q) 0.24) (/ (:y q) 0.44)) burnt (- 1.0 (ease 0.03 0.12 (abs (- (:x wide) (:y wide)))))
				edge (ease 0.93 0.95 (:x wide)))
			(setq tint (mix (vec3 0.17 0.175 0.19) (vec3 0.03 0.025 0.025) (* top burnt)))
			(setq tint (mix tint (* 0.7 colour) (* top edge))))
		(when (> turn (- part_post 0.5))
			(setq tint (mix steel (+ (* 0.25 colour) (* bright colour 2.0)) (* top (- 1.0 (ease 0.022 0.028 (length (- (abs (:xz local)) (vec2 0.38)))))))))
		(return (vec4 (min (* lit_up (lit tint cn (normalize (- eye place)) sun sun_light sky
			(sun-part sun_at cn sun sun_on sun_texels sun_bias) (* (:y skin) (ball-dim place cn ball)) 0.7 45.0)) (vec3 1.0)) cover)))
	(when (< sign (+ sign_bat 0.5))
		;a bat, ivory, a band of its colour round the edge of it, and a pin
		;of brass that it turns on
		(defq bn (normalize facing) pin (- 1.0 (ease 0.04 0.05 (length (:xz local)))) flat (ease 0.9 0.95 (:y bn)))
		(return (vec4 (min (* lit_up (lit (mix colour (mix (vec3 0.9 0.88 0.8) brass pin) flat) bn (normalize (- eye place)) sun sun_light sky
			(sun-part sun_at bn sun sun_on sun_texels sun_bias) 1.0 0.5 40.0)) (vec3 1.0)) cover)))
	(when (< (abs (- sign sign_tunnel)) 0.5)
		;a lip of brass, a lean face of steel in it, a ring of its colour, and
		;then a pipe, seen down into as far as there is light
		(defq p (:xz local) r (length p) v (normalize (- place eye)) along (/ (:xz v) mouth_wide)
			a (max (dot along along) 0.0001) b (dot p along) t (/ (- (sqrt (max 0.0 (- (* b b) (* a (- (dot p p) 0.49))))) b) a)
			q (+ p (* along t)) deep (* t (- 0.0 (:y v))) in (- 1.0 (ease 0.69 0.71 r)) lip (ease 0.86 0.88 r)
			mn (normalize (mix (mix (vec3 (* -0.9 (:x p)) 0.8 (* -0.9 (:y p))) (normalize facing) lip) (vec3 (- 0.0 (:x q)) 0.25 (- 0.0 (:y q))) in))
			dim (mix 1.0 (exp (* -3.0 deep)) in) ribbed (mix 1.0 (+ 0.7 (* 0.3 (cos (* 60.0 deep)))) in)
			band (* (ease 0.7 0.72 r) (- 1.0 (ease 0.76 0.78 r)))
			seen (* dim lit_up (+ (lit (* ribbed (mix (vec3 0.42 0.44 0.48) brass lip)) mn (- 0.0 v) sun sun_light sky
				(sun-part sun_at (normalize facing) sun sun_on sun_texels sun_bias) (:y skin) 0.7 50.0) (* colour bright (+ band (* 0.35 in)))))
			;the ball, once some of it is under the floor
			to (- (:xyz ball) eye) near (dot to v) off (- (dot to to) (* near near)) big (* (:w ball) (:w ball)))
		(when (and (< off big) (< (:y ball) (* 0.95 (:w ball))) (< r 0.87))
			(defq bn (/ (- (+ eye (* v (- near (sqrt (- big off))))) (:xyz ball)) (:w ball)))
			(setq seen (* (exp (* 3.0 (min 0.0 (- (:y ball) 0.1)))) lit_up (lit (vec3 0.5 0.52 0.56) bn (- 0.0 v) sun sun_light sky 0.6 1.0 1.0 90.0))))
		(return (vec4 (min seen (vec3 1.0)) cover)))
	(when (< (abs (- sign sign_glue)) 0.5)
		;a pool of gum, thick, bubbles in it, and strings from places round it
		;to the ball, thin half way, out past its edge as the ball goes
		(defq p (:xz local) to (/ (- (:xz ball) (- (:xz place) (* glue_wide p))) glue_wide) r (length p) round (atan2 (:y p) (:x p))
			edge (+ 0.66 (* 0.07 (sin (+ 0.6 (* 3.0 round)))) (* 0.045 (sin (+ 2.0 (* 5.0 round)))) (* 0.02 (sin (+ (* 9.0 round) (* 1.3 seconds)))))
			pool (- 1.0 (ease 0.0 0.04 (- r edge))) thick (clamp (* 3.0 (- edge r)) 0.0 1.0)
			cell (* 4.0 p) i (floor cell) off (- cell i (vec2 0.5)) bubble (* pool (if (> (lattice2 (+ i (vec2 41.0 17.0))) 0.72) 1.0 0.0) (- 1.0 (ease 0.16 0.24 (length off))))
			string (* (if (> (:w ball) 0.0) (- 1.0 (ease 1.15 1.3 (length to))) 0.0)
				(max (strand p (vec2 0.5 0.1) to) (max (strand p (vec2 0.1 0.52) to) (max (strand p (vec2 -0.45 0.3) to) (max (strand p (vec2 -0.4 -0.35) to) (strand p (vec2 0.2 -0.5) to))))))
			gn (normalize (+ (normalize facing) (vec3 (+ (* 0.9 (- 1.0 thick) (:x p)) (* bubble 1.6 (:x off)) (* 0.3 string)) 0.0 (+ (* 0.9 (- 1.0 thick) (:y p)) (* bubble 1.6 (:y off))))))
			tint (* colour (+ 0.55 (* 0.3 thick) (* 0.35 string) (* 0.25 bubble))))
		(return (vec4 (min (* lit_up (+ (lit tint gn (normalize (- eye place)) sun sun_light sky
			(sun-part sun_at gn sun sun_on sun_texels sun_bias) (:y skin) 0.9 70.0) (* 0.1 colour))) (vec3 1.0)) (* cover (max pool string)))))
	(defq n (normalize facing) p (:xz local) r (length p) spun (if (and (> sign (- sign_key 0.5)) (< sign (- sign_spring 0.5))) 0.0 turn) c (cos spun) s (sin spun)
		q (vec2 (+ (* c (:x p)) (* s (:y p))) (- (* c (:y p)) (* s (:x p))))
		rim (ease 0.84 0.86 r) mark (* (signed q) (- 1.0 rim))
		body (* lit_up (lit (mix face brass rim) n (normalize (- eye place)) sun sun_light sky
			(sun-part sun_at n sun sun_on sun_texels sun_bias) (* (:y skin) (ball-dim place n ball)) (mix 0.3 0.9 rim) 50.0))
		glow (* colour lit_up bright (+ mark (* 0.22 (- 1.0 rim)))))
	(when (< (abs (- sign sign_spring)) 0.5)
		;the coil, to and fro from its foot up to the arrow, drawn in and let
		;go once in a while, each turn of it round as a wire is
		(defq beat (fract (* 0.55 seconds)) kick (* 0.22 (- 1.0 (ease 0.0 0.35 beat)) (cos (* 26.0 beat)))
			long (/ (- 0.62 (:y q)) (- 0.84 kick)) turned (- (fract (* 3.5 long)) 0.5)
			off (/ (line-to (vec2 (:x q) (* 0.24 (abs turned))) (vec2 -0.3 0.0) (vec2 0.3 0.12)) 0.075)
			wire (* (ink (- (* 0.075 off) 0.075)) (- 1.0 (ease 1.0 1.03 long)) (ease -0.03 0.0 long))
			steel (* (- 1.15 (* 0.8 off off)) (lit (vec3 0.4 0.43 0.5) n (normalize (- eye place)) sun sun_light sky
				(sun-part sun_at n sun sun_on sun_texels sun_bias) 1.0 0.25 30.0)))
		(setq body (mix body (* lit_up steel) (* wire (- 1.0 rim))) glow (* glow (- 1.0 (* 0.9 wire)))))
	(when (< (abs (- sign sign_magnet)) 0.5)
		;a horseshoe, round as a bar is, red but for its two ends, which are
		;bare steel, sparks at them
		(defq m (- p (vec2 0.0 0.2)) side (if (< (:x m) 0.0) -1.0 1.0) far (if (> (:y m) 0.0) (length m) (abs (:x m))) off (clamp (/ (- far 0.36) 0.16) -1.0 1.0)
			out (if (> (:y m) 0.0) (/ m (max far 0.001)) (vec2 side 0.0)) mn (normalize (vec3 (* off (:x out)) (sqrt (max 0.05 (- 1.0 (* off off)))) (* off (:y out))))
			shoe (ink (max (- (abs (- far 0.36)) 0.16) (- -0.58 (:y m)))) bare (- 1.0 (ease -0.3 -0.28 (:y m))) line (ink (- (abs (+ (:y m) 0.29)) 0.012))
			view (normalize (- eye place)) reach (sun-part sun_at n sun sun_on sun_texels sun_bias)
			red (+ (lit (vec3 0.9 0.03 0.02) mn view sun sun_light sky reach 1.0 0.9 40.0) (vec3 0.3 0.01 0.01))
			steel (* (+ 0.5 (* 0.5 (:y mn))) (+ (* 0.42 (metal silver_tint mn view sun sun_light sky reach)) (* 0.2 silver_tint)))
			e (- (vec2 (* side (:x m)) (:y m)) (vec2 0.36 -0.58)) own (+ side 2.0)
			lights (max (* (sparks own) (spark e 0.75)) (max (* (sparks (+ own 5.0)) (spark e 0.0)) (* (sparks (+ own 9.0)) (spark e -0.75)))))
		(setq body (mix body (* lit_up (- 1.0 (* 0.7 line)) (mix red steel bare)) shoe)
			glow (* lit_up bright (- 1.0 rim) (+ (* 0.22 (- 1.0 shoe) colour) (* 1.5 lights (- 1.0 shoe) (vec3 0.65 0.9 1.0))))))
	(vec4 (min (+ body glow) (vec3 1.0)) cover))
