;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the world a battle's name brings: what kind its planet is, the
; colours that is made of and its air's, ./planet_bake.shader, and if the
; station over it has a beanstalk down to it; one of a gas giant has none,
; nor has one whose ground is molten; or if there is no station at all, only
; ships.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/random.inc")

;the kinds, ./planet_bake.shader's planet_kind; a world's fields
(enums +planet 0
	(enum earth giant machine desert lava ice moon))
(enums +world 0
	(enum planet stalk tints air_high air_low station))

;module
(env-push)

(defq +world_hundred (n2d 100)
	;how many worlds in a hundred have no station
	+world_alone (n2d 30)
	world_rgb (lambda (&rest rows) (map (# (apply (const doubles) (map (# (/ (n2d %0) +world_hundred)) %0))) rows))
	;of each kind how many in a hundred worlds are it, how many in a hundred
	;of those have a stalk, its air lit by a high sun and a low one, and
	;the sets of four colours it may be of, hundredths red, green and blue
	*world_kinds* (list
		(list 26 65 (world_rgb '(30 55 100) '(100 42 12)) (list (world_rgb '(0 0 0) '(0 0 0) '(0 0 0) '(0 0 0))))
		(list 24 0 (world_rgb '(85 68 45) '(100 45 18)) (list
			(world_rgb '(80 68 52) '(55 34 20) '(90 84 74) '(66 22 10))
			(world_rgb '(16 34 66) '(8 18 46) '(40 60 82) '(80 88 94))
			(world_rgb '(78 66 38) '(62 48 24) '(88 80 58) '(94 92 84))
			(world_rgb '(38 24 52) '(18 12 34) '(62 44 66) '(88 58 40))
			(world_rgb '(18 44 38) '(8 24 26) '(50 68 52) '(86 80 48))))
		(list 14 70 (world_rgb '(40 52 60) '(80 44 20)) (list
			(world_rgb '(30 32 35) '(12 13 15) '(46 47 48) '(50 28 14))
			(world_rgb '(36 31 25) '(15 12 9) '(54 47 36) '(20 34 38))))
		(list 12 60 (world_rgb '(85 55 36) '(40 48 72)) (list
			(world_rgb '(62 30 14) '(74 46 26) '(24 13 9) '(90 88 86))
			(world_rgb '(74 60 36) '(84 74 54) '(38 27 17) '(92 91 88))))
		(list 8 0 (world_rgb '(70 30 12) '(100 26 6)) (list
			(world_rgb '(7 6 6) '(20 17 16) '(100 32 4) '(100 74 24))))
		(list 8 40 (world_rgb '(45 68 92) '(90 55 48)) (list
			(world_rgb '(80 86 91) '(46 63 76) '(46 26 17) '(26 44 60))
			(world_rgb '(74 84 82) '(32 56 60) '(28 34 26) '(18 38 46))))
		(list 8 60 (world_rgb '(0 0 0) '(0 0 0)) (list
			(world_rgb '(62 61 58) '(25 25 27) '(88 87 84) '(46 44 41))))))

(defun world-row (kind picks)
	; (world-row kind picks) -> world
	;a world of a kind, by three picks, if it has a stalk, its colours and if
	;it has a station
	(bind '(& stalks (high low) tints) (elem-get *world_kinds* kind))
	(defq station (>= (* (third picks) +world_hundred) +world_alone))
	(list kind (and station (< (* (first picks) +world_hundred) (n2d stalks))) (elem-get tints (n2i (* (second picks) (n2d (length tints))))) high low station))

(defun world-of (name)
	; (world-of name) -> world
	;the world of a battle's name, the same for anyone given it, but the
	;first there was, `home fleet`, an Earth and its stalk
	(cond
		((eql (rnd-name-key name) (const (rnd-name-key "home fleet"))) (world-row +planet_earth (list +double_0 +double_0 +double_1)))
		(:t (defq picks (rnd-picks (rnd-name-seed (cat name " world")) 4) at (n2i (* (first picks) +world_hundred)) kind 0)
			(while (>= at (first (elem-get *world_kinds* kind)))
				(setq at (- at (first (elem-get *world_kinds* kind))) kind (inc kind)))
			(world-row kind (rest picks)))))

;module
(export-symbols '(*world_kinds* world-of world-row))
(env-pop)
