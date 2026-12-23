;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Fleet, the world a battle's name brings: what kind its planet is, the
; colours that is made of and its air's, ./planet_bake.shader, its rings,
; if it is a ringed one, lib/gpu/shaders/planet_rings.shader, and if the
; station over it has a beanstalk down to it; one of a gas giant has none,
; nor has one whose ground is molten; or if there is no station at all, only
; ships.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/random.inc")

;the kinds, ./planet_bake.shader's planet_kind; a world's fields
(enums +planet 0
	(enum earth giant machine desert lava ice moon rocky ringed))
(enums +world 0
	(enum planet stalk tints air_high air_low station rings))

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
			;Jupiter's cream and rust, its red storms
			(world_rgb '(84 72 55) '(56 29 15) '(95 91 84) '(76 20 9))
			(world_rgb '(92 60 34) '(62 20 14) '(98 88 72) '(84 12 8))
			(world_rgb '(22 44 78) '(10 17 52) '(78 90 97) '(88 34 22))
			(world_rgb '(80 66 38) '(50 34 20) '(94 88 68) '(70 26 14))
			(world_rgb '(56 30 60) '(27 12 44) '(94 76 82) '(94 48 20))
			(world_rgb '(20 56 54) '(8 27 40) '(84 94 82) '(90 40 26))
			(world_rgb '(88 52 48) '(48 18 38) '(98 84 78) '(80 14 26))))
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
			(world_rgb '(62 61 58) '(25 25 27) '(88 87 84) '(46 44 41))))
		;none by itself: some of the deserts and the moons are it, (world-of)
		(list 0 50 (world_rgb '(34 22 16) '(22 26 36)) (list
			(world_rgb '(56 33 21) '(72 49 32) '(27 17 13) '(90 88 86))
			(world_rgb '(54 48 41) '(70 64 54) '(24 21 20) '(86 88 90))
			(world_rgb '(44 38 40) '(64 52 46) '(20 17 21) '(84 86 90))))
		;nor is this: some of the giants are it, pale and calm, with rings
		(list 0 0 (world_rgb '(84 74 56) '(96 54 24)) (list
			;Saturn's butter and straw
			(world_rgb '(86 76 55) '(66 52 33) '(95 90 76) '(70 44 25))
			(world_rgb '(62 80 86) '(40 60 74) '(86 95 96) '(84 88 92))
			(world_rgb '(84 66 60) '(60 40 40) '(95 86 80) '(66 30 26))
			(world_rgb '(74 78 60) '(50 56 40) '(92 94 80) '(76 62 34))
			(world_rgb '(72 68 82) '(48 44 62) '(92 88 96) '(80 60 66))
			(world_rgb '(88 66 38) '(64 42 24) '(96 86 64) '(72 32 16)))))
	;how many giants in a hundred are ringed, and how many deserts and moons
	;are of rock; the colours the rings may be, light and dark
	+world_ringed (n2d 45) +world_rocky (n2d 40)
	*world_rings* (list (world_rgb '(88 78 60) '(42 33 24)) (world_rgb '(84 86 90) '(38 40 47)) (world_rgb '(90 68 54) '(45 26 22))
		(world_rgb '(80 80 70) '(34 38 32)) (world_rgb '(94 90 82) '(52 40 34))))

;names that say what world they are: its kind, and the picks of it,
;(world-row): the first there was, an Earth and its stalk, and three of
;the sun's own
(defq *world_named* (map (lambda ((name kind)) (list name kind (list +double_0 +double_0 +double_1 +double_1/10 +double_1/2 +double_1/10)))
	(list (list "home fleet" +planet_earth) (list "jupiter" +planet_giant) (list "saturn" +planet_ringed) (list "mars" +planet_rocky))))

(defun world-rings (picks)
	; (world-rings picks) -> (ring light dark)
	;a world's rings, by three picks, as the shader has them: from and to, in
	;its radii, where in the noise, and how thick, and their colours
	(bind '(from to look) picks)
	(cat (list (doubles (+ (const (n2d 1.22)) (* from +double_1/5)) (+ (const (n2d 1.95)) (* to (const (n2d 0.4)))) (* look +world_hundred) (- +double_1 (* from (const (n2d 0.3))))))
		(elem-get *world_rings* (n2i (* look (n2d (length *world_rings*)))))))

(defun world-row (kind picks)
	; (world-row kind picks) -> world
	;a world of a kind, by six picks, if it has a stalk, its colours, if it
	;has a station, and the rings of one that has them
	(bind '(& stalks (high low) tints) (elem-get *world_kinds* kind))
	(defq station (>= (* (third picks) +world_hundred) +world_alone))
	(list kind (and station (< (* (first picks) +world_hundred) (n2d stalks))) (elem-get tints (n2i (* (second picks) (n2d (length tints))))) high low station
		(if (= kind +planet_ringed) (world-rings (slice picks 3 6)))))

(defun world-of (name)
	; (world-of name) -> world
	;the world of a battle's name, the same for anyone given it, but those
	;named for what they are, *world_named*
	(cond
		((defq row (some (# (if (eql (rnd-name-key name) (rnd-name-key (first %0))) %0)) *world_named*))
			(world-row (second row) (third row)))
		(:t (defq picks (rnd-picks (rnd-name-seed (cat name " world")) 8) at (n2i (* (first picks) +world_hundred)) kind 0)
			(while (>= at (first (elem-get *world_kinds* kind)))
				(setq at (- at (first (elem-get *world_kinds* kind))) kind (inc kind)))
			;some of a kind are one of another by one more pick, so the names of
			;the rest have the worlds they had
			(defq turned (* (last picks) +world_hundred))
			(cond
				((and (= kind +planet_giant) (< turned +world_ringed)) (setq kind +planet_ringed))
				((and (find kind (list +planet_desert +planet_moon)) (< turned +world_rocky)) (setq kind +planet_rocky)))
			(world-row kind (rest picks)))))

;module
(export-symbols '(*world_kinds* *world_rings* *world_named* world-of world-row))
(env-pop)
