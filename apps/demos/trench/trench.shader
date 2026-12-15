;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Trench, what its pixel shaders share: where the trench is, and whether
; a way from a place sees out of it, by its mouth
; and past the ring's far side, for the sun on it and the sky in metal.
; The ring and the trench are shapes known, so this is worked out, not
; looked up. Each is given what it needs, an imported file having no
; inputs of its own: the ring's radius rr, the half width of the trench hw
; and of the ring's band bd. The trench runs straight round the ring's
; middle, so a place's z is how far across it is.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;does a way from a place leave the trench by its mouth
(defun mouth :float (:vec3 p d :float rr hw)
	(defq r (length (:xy p)) up (- (vec3 (/ (:x p) r) (/ (:y p) r) 0.0))
		du (dot d up))
	(if (<= du 0.0) (return 0.0))
	(defq depth (- r rr) across (:z p))
	;only a place down in the trench, not the face beside it
	(if (and (> depth 0.5) (< (abs across) (+ hw 8.0)))
		(if (> (abs (+ across (* (:z d) (/ depth du)))) hw) (return 0.0)))
	1.0)

;does a way from a place see out: by the mouth, and on the inside of the
;ring, if it does not meet the far side of the ring's band before it
;leaves past its edge
(defun leaves :float (:vec3 p d :float rr hw bd)
	(if (< (mouth p d rr hw) 0.5) (return 0.0))
	(defq dxy (:xy d) a (dot dxy dxy) b (* 2.0 (dot (:xy p) dxy))
		c (- (dot (:xy p) (:xy p)) (* rr rr)) disc (- (* b b) (* 4.0 a c)))
	(if (or (< disc 0.0) (< a "0.000001")) (return 1.0))
	(defq t (/ (+ (- b) (sqrt disc)) (* 2.0 a)))
	(if (and (> t 1.0) (< (abs (+ (:z p) (* t (:z d)))) bd)) 0.0 1.0))

;the wall lamps: how far apart along each row, how deep the two rows,
;how bright and how far their light reaches, their colour
(defconst lamp_apart 24.0 lamp_high 9.0 lamp_low 26.0 lamp_bright 1.6 lamp_reach 7.0
	lamp_colour (vec3 0.75 0.85 1.0))


;the light of the nearest lamp of a row on a place: the row's lamps so far
;apart along a wall, this side, so deep, the place so far along, across
;and down, its normal, the ways along, across and up there; and how much
;of the place is the lamp's own glowing fitting
(defun lamp :vec4 (:float off acr deep along across depth :vec3 n way up)
	(defq at (+ (* (floor (+ (/ (- along off) lamp_apart) 0.5)) lamp_apart) off)
		v (+ (* way (- at along)) (* (vec3 0.0 0.0 1.0) (- acr across)) (* up (- depth deep)))
		d (max (length v) 0.2) turned (dot n (/ v d))
		fall (/ 1.0 (+ 1.0 (* (/ d lamp_reach) (/ d lamp_reach))))
		own (* (- 1.0 (ease 0.6 0.8 (abs (- at along)))) (- 1.0 (ease 0.15 0.25 (abs (- depth deep))))
			(- 1.0 (ease 0.5 0.9 (abs (- acr across))))))
	(vec4 (* lamp_colour (* lamp_bright fall (+ (max turned 0.0) 0.25))) own))

;the light of all the trench's lamps on a place, and how much of it is a
;lamp's own fitting, in the trench only: the four rows, two each wall, those
;of one wall half way between the other's
(defun lamps :vec4 (:float along across depth hw :vec3 n way up)
	(defq wall_at (- hw 0.2)
		l1 (lamp 0.0 wall_at lamp_high along across depth n way up)
		l2 (lamp 0.0 wall_at lamp_low along across depth n way up)
		l3 (lamp (* 0.5 lamp_apart) (- wall_at) lamp_high along across depth n way up)
		l4 (lamp (* 0.5 lamp_apart) (- wall_at) lamp_low along across depth n way up)
		in_trench (* (ease 0.5 2.0 depth) (- 1.0 (ease (+ hw 6.0) (+ hw 9.0) (abs across)))))
	(vec4 (* (+ (:xyz l1) (:xyz l2) (:xyz l3) (:xyz l4)) in_trench)
		(* (min 1.0 (+ (:w l1) (:w l2) (:w l3) (:w l4))) in_trench)))

;the warning beacons: how far apart along each lip, the rows of the two
;walls half way between each other's, how many a row; how deep under the
;lip; how fast a beam turns, a second, and how much its start moves a metre
;along; how tight its cone, how far its light reaches and how bright; their
;colour; how many a row are told of, from the base, whether each is out.
;ring.inc's +beacon_ numbers, the same
(defconst beacon_apart 192.0 beacon_count 128.0 beacon_in 2.2 beacon_deep 2.5 beacon_turn 7.5 beacon_phase 0.37
	beacon_tight 10.0 beacon_reach 24.0 beacon_bright 5.0 beacon_colour (vec3 1.0 0.5 0.08)
	beacon_window 20.0)

;is beacon idx of a row lit: 0 if it is one of the window from base, whose
;bits in mask say which are out, and its bit is set; else 1. The half
;keeps the quotient clear of a whole number, whatever pow's last place
(defun beacon_on :float (:float idx base mask)
	(defq d0 (- idx base) d (- d0 (* beacon_count (floor (/ d0 beacon_count))))
		bit (* 2.0 (fract (* (floor (/ (+ mask 0.5) (pow 2.0 d))) 0.5))))
	(- 1.0 (* bit (clamp (- beacon_window d) 0.0 1.0))))

;the light of the nearest beacon of a row on a place, the row's beacons so
;far apart along a wall, this side, the place so far along, across and
;down, its normal, the ways along and up there, and the time: its beam
;turning about the beacon's up, out over the trench and along it, a cone;
;and how much of the place is the beacon's own lamp; none of either for
;one shot out, by the base and mask of its row
(defun beacon :vec4 (:float off acr along across depth seconds base mask :vec3 n way up)
	(defq idx (floor (+ (/ (- along off) beacon_apart) 0.5)) at (+ (* idx beacon_apart) off)
		v (+ (* way (- along at)) (* (vec3 0.0 0.0 1.0) (- across acr)) (* up (- beacon_deep depth)))
		d (max (length v) 0.3) to (/ v d)
		a (+ (* seconds beacon_turn) (* at beacon_phase))
		beam (+ (* way (cos a)) (* (vec3 0.0 0.0 1.0) (* (- (/ acr (abs acr))) (abs (sin a)))) (* up -0.25))
		cone (pow (max (dot to (normalize beam)) 0.0) beacon_tight)
		fall (/ 1.0 (+ 1.0 (* (/ d beacon_reach) (/ d beacon_reach))))
		own (- 1.0 (ease 0.9 1.3 d)) on (beacon_on idx base mask))
	(* (vec4 (* beacon_colour (* beacon_bright fall (max (dot n (- to)) 0.0) (+ cone 0.04))) own) on))

;the light of the beacons on a place, and how much of it is a beacon's
;own lamp: a row each wall, half way between each other's; which are out
;told by off, the base of the window, the left row's mask and the right's
(defun beacons :vec4 (:float along across depth hw seconds :vec3 off :vec3 n way up)
	(defq wall_at (- hw beacon_in)
		b1 (beacon 0.0 wall_at along across depth seconds (:x off) (:y off) n way up)
		b2 (beacon (* 0.5 beacon_apart) (- wall_at) along across depth seconds (:x off) (:z off) n way up))
	(vec4 (+ (:xyz b1) (:xyz b2)) (min 1.0 (+ (:w b1) (:w b2)))))

;the light on metal at a place of its normal, of all the trench has: the
;sun if its way leaves by the mouth, the nebula's glow, a little of the
;station's own, the lamps and the beacons; the sun's way in the world there,
;which beacons are out; how far along, 0 to the ring's round as a chunk's
;marks have it, so a beacon's beam turns as it does on the trench
(defun metal_light :vec3 (:vec3 p n sun_world sun_light pillars_at pillars_light
		:float seconds rr hw :vec3 off)
	(defq up (- (normalize (vec3 (:x p) (:y p) 0.0))) way (cross up (vec3 0.0 0.0 1.0))
		a (atan2 (:y p) (:x p)) along (* (fract (/ a "6.283185307")) "6.283185307" rr)
		across (:z p) depth (- (length (:xy p)) rr)
		lit (mouth p sun_world rr hw))
	(+ (* sun_light (* lit (max (dot n sun_world) 0.0))) (* pillars_light (* 0.5 (max (dot n pillars_at) 0.0)))
		(vec3 0.07 0.07 0.08) (:xyz (lamps along across depth hw n way up))
		(:xyz (beacons along across depth hw seconds off n way up))))

