;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what flies up in Worlds: dust behind the ball on the moon, snow, sand and
; drops of water, bubbles in a tank, leaves and straw, sparks off steel and
; the pieces of a wall that is gone through, the sprinkles of a cake, on lib/gpu/particles.inc
;
; There is a set of pieces of each kind, *puffs*, as each has its own pull
; and its own time, and what a floor and what a knock has is a line of a
; table: a look that is new has only to say which.
;
;	(defq puffs (puff-start +mesh_spark))
;	(puff-burst puffs +puff_dust 20 at vel hard seconds)
;	(cat draws (puff-draws puffs seconds vals light))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/particles.inc")
(import "lib/math/random.inc")
(import "./happen.inc")
(import "./roll.inc")
(import "./marks.inc")

;the kinds there are; and of each its
;colour, what it is drawn as, a +puff_as, how long one lasts, seconds, how hard it is
;pulled down, cells a second a second, or up, how big one is, how fast it
;goes out and up, how thick it is at its middle and how soft its edge. A
;chip is of the wall's colours, in its light, ./chip.shader, not of its own
(enums +puff 0
	(enum dust snow sand drop bubble leaf straw spark stone sprinkle))
(enums +puffed 0
	(enum colour as life pull big out up most soft))
(defq *puffs* (map (lambda ((colour &rest nums)) (cat (list (apply (const doubles) (map (const n2d) colour))) (map (const n2d) nums))) `(
	((1.05 1.02 0.96) ,+puff_as_soft 1.9 -0.7 0.1 0.35 0.7 0.6 0.5)
	((1.0 1.0 1.0) ,+puff_as_soft 1.0 -2.6 0.065 0.5 1.1 0.9 0.45)
	((1.1 0.95 0.68) ,+puff_as_soft 0.8 -4.5 0.05 0.6 1.3 0.9 0.4)
	((0.9 0.98 1.0) ,+puff_as_soft 0.6 -7.0 0.035 0.9 1.9 0.9 0.3)
	((0.85 1.0 1.0) ,+puff_as_bubble 1.4 0.6 0.055 0.15 0.35 0.9 0.1)
	((0.5 0.78 0.14) ,+puff_as_leaf 1.3 -1.8 0.1 0.6 1.3 1.0 0.1)
	((1.1 0.88 0.36) ,+puff_as_straw 1.1 -2.4 0.085 0.6 1.3 1.0 0.1)
	((1.0 0.8 0.3) ,+puff_as_soft 0.5 -5.0 0.035 2.0 1.6 1.0 0.35)
	((1.0 1.0 1.0) ,+puff_as_chip 1.1 -7.0 0.1 1.7 2.4 1.0 0.1)
	((1.1 0.4 0.75) ,+puff_as_straw 0.7 -6.0 0.05 0.9 1.8 1.0 0.1)))
	;what the ball throws up behind it on each +floor, and how many for a
	;cell of the way, :nil for none
	*puff_floors* (list :nil :nil :nil :nil :nil :nil (list +puff_sand 18) (list +puff_drop 16) (list +puff_snow 18) (list +puff_dust 24)
		(list +puff_straw 4) (list +puff_leaf 6) (list +puff_bubble 12) (list +puff_sprinkle 5) :nil :nil :nil :nil :nil)
	;and what comes of a +hap, and how many
	*puff_haps* (list (list +hap_steel +puff_spark 16) (list +hap_tin +puff_spark 10) (list +hap_foil +puff_spark 6) (list +hap_magnet +puff_spark 14)
		(list +hap_leaf +puff_leaf 10) (list +hap_straw +puff_straw 12) (list +hap_castle +puff_sand 18) (list +hap_ice +puff_snow 14) (list +hap_carol +puff_snow 16) (list +hap_neon +puff_spark 14) (list +hap_gem +puff_spark 8)
		(list +hap_coral +puff_bubble 10) (list +hap_brick +puff_stone 3) (list +hap_granite +puff_stone 3) (list +hap_broke +puff_stone 40) (list +hap_crush +puff_spark 40) (list +hap_burnt +puff_spark 24) (list +hap_melt +puff_spark 14) (list +hap_jelly +puff_sprinkle 8)
		(list +hap_shove +puff_spark 14) (list +hap_rid +puff_spark 36)))

;module
(env-push)

(defq ;how much of the ball's own way a piece has, back from it, and how high
	;from the floor and how far out from the ball's middle it starts
	+puff_back (n2d -0.25) +puff_low (n2d 0.03) +puff_round (n2d 0.14)
	;how much of its speed a piece has that is thrown up by next to nothing
	+puff_least (n2d 0.3)
	*puff_files* (list +particle_vertex "apps/demos/worlds/puff.shader")
	*chip_files* (list +particle_vertex "apps/demos/worlds/chip.shader"))

(defun puff-start (mesh)
	; (puff-start mesh) -> puffs
	;none flying yet, of any kind, each a mesh of a render, (particle-puff-mesh)
	(map (# (Particles (list mesh) (elem-get %0 +puffed_life))) *puffs*))

(defun puff-clear (puffs)
	; (puff-clear puffs)
	(each (# (. %0 :clear)) puffs))

(defun puff-burst (puffs kind many at vel hard seconds)
	; (puff-burst puffs kind many at vel hard seconds)
	;so many of a kind thrown up at a place, now, as hard, 0 to 1, by a ball
	;whose middle is there and that goes at vel: from the floor under it, all
	;ways, and back from where it goes
	(enum-bind +puffed (elem-get *puffs* kind) colour as life pull big out up)
	(defq pieces (list) low (+ +puff_low (max +double_0 (- (second at) +ball_radius))) hard (+ +puff_least (* (- +double_1 +puff_least) hard)) out (* out hard) up (* up hard))
	(times many
		(defq a (* +double_2pi (rnd-unit)) c (cos a) s (sin a) off (* out (sqrt (rnd-unit))))
		(push pieces (particle-piece (doubles (+ (first at) (* +puff_round c)) low (+ (third at) (* +puff_round s)))
			(doubles (+ (* off c) (* +puff_back (first vel))) (* up (+ +double_1/4 (* (const (n2d 0.75)) (rnd-unit)))) (+ (* off s) (* +puff_back (third vel))))
			(rnd-way) +double_0 (* big (+ +double_1/2 (rnd-unit))) seconds)))
	(. (elem-get puffs kind) :add 0 seconds pieces))

(defun puff-roll (floor far left)
	; (puff-roll floor far left) -> (kind many left)
	;how many a floor has for so far rolled over it, cells, and the part of
	;one that is left for the next time, 0 of 0 where it has none
	(defq row (elem-get *puff_floors* floor))
	(cond
		(row (defq due (+ left (* far (n2d (second row)))) many (n2i due))
			(list (first row) many (- due (n2d many))))
		((list 0 0 +double_0))))

(defun puff-hap (what)
	; (puff-hap what) -> :nil | (kind many)
	;what flies as a +hap is
	(if (defq row (some (# (if (= (first %0) what) %0)) *puff_haps*)) (rest row)))

(defun puff-draws (puffs seconds view light chips pictures)
	; (puff-draws puffs seconds view light chips pictures) -> draws
	;all that fly: view what the vertex shader has of the eye, light the
	;light there is on them, chips what ./chip.shader has of the wall they
	;are off and of its light, and its pictures
	(reduce! (lambda (draws kind row)
			(enum-bind +puffed row colour as life pull big out up most soft)
			(defq view (cat (list (list 'gravity (doubles +double_0 pull +double_0))) view))
			(cat draws (if (= (!) +puff_stone)
				(. kind :draws seconds view chips pictures *chip_files* :none)
				(. kind :draws seconds view
					;a spark is as bright in any light
					(list (list 'colour colour) (list 'light (if (= (!) +puff_spark) (const (doubles +double_2 +double_2 +double_2)) light)) (list 'most most) (list 'soft soft) (list 'what as))
					'() *puff_files* :none))))
		(list puffs *puffs*) (list)))

;module
(export-symbols '(puff-start puff-clear puff-burst puff-roll puff-hap puff-draws *puff_files* *chip_files*))
(env-pop)
