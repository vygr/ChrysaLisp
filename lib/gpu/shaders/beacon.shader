;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A warning beacon, a lamp with a beam that turns in it: how it
; lights what it sweeps over, and how its lamp looks. To import. One set
; by the shader's own sums gives (beacon-beam) its place; of those an app
; has, lib/gpu/lights.inc's (beacons-vals) gives the nearest four, and its
; pixel shader has the inputs, an imported file having none:
;
;	(definput :vec4 beacon0 beacon1 beacon2 beacon3)
;	(definput :vec3 beam0 beam1 beam2 beam3 tone0 tone1 tone2 tone3)
;	(definput :float beacons_on)
;	...
;	(if (> beacons_on 0.0) (setq all (+ all
;		(beacons-four beacon0 beacon1 beacon2 beacon3 beam0 beam1 beam2 beam3
;			tone0 tone1 tone2 tone3 place n))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;how tight its beam's cone is, and its colour, amber, if it has no other;
;how many times its reach off one of an app's is none
(defconst beacon_tight 10.0 beacon_colour (vec3 1.0 0.5 0.08) beacon_end 3.75)

;the light of one on a place so far from it, v, of its normal, its beam
;that way, of any length, of a colour, as bright, half so at its reach
(defun beacon-beam :vec3 (:vec3 v n beam tone :float bright reach)
	(defq d (max (length v) 0.3) to (/ v d)
		cone (pow (max (dot to (normalize beam)) 0.0) beacon_tight)
		fall (/ 1.0 (+ 1.0 (* (/ d reach) (/ d reach)))))
	(* tone (* bright fall (max (dot n (- to)) 0.0) (+ cone 0.04))))

;of one of an app's, where it is and how bright, 0 none, on a place, its
;beam as long as it reaches, less to none at its end
(defun beacon-one :vec3 (:vec4 b :vec3 beam tone p n)
	(defq v (- p (:xyz b)) reach (max (length beam) 0.1) end (* reach beacon_end) far (/ (dot v v) (* end end)))
	(if (> (+ far (* 2.0 (- 1.0 (clamp (* 1000.0 (:w b)) 0.0 1.0)))) 1.0) (return (vec3 0.0)))
	(* (beacon-beam v n beam tone (:w b) reach) (- 1.0 (* far far))))

;and of four
(defun beacons-four :vec3 (:vec4 a b c d :vec3 beam_a beam_b beam_c beam_d tone_a tone_b tone_c tone_d p n)
	(+ (beacon-one a beam_a tone_a p n) (beacon-one b beam_b tone_b p n)
		(beacon-one c beam_c tone_c p n) (beacon-one d beam_d tone_d p n)))

;its lamp, of a colour, glowing of itself, the brighter where it faces the
;eye, and flaring white as its beam comes round to the eye, 0 to 1
(defun beacon-lamp :vec3 (:vec3 colour n to_eye :float flare)
	(defq face (abs (dot n to_eye)))
	(min (+ (* colour (+ 0.55 (* 0.45 face))) (* (vec3 1.0 0.92 0.75) (* flare face face))) (vec3 1.0)))
