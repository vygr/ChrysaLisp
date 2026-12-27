;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a battle ground of Robots: the squares of ./course.inc laid as a net of ways
; and not one after another, made of a name and a grade, so the same for anyone
; given both. A square where ways meet is flat, a node; between two of those is a
; link, any piece of a course, a climb where one node is higher than the other;
; and in the middle of four, what is to hide behind, or a hole. A base is at each
; end, and half of it is the other half turned about its middle, so neither side
; has the better of it. The way down the middle is the shortest, and the hardest.
;
; How it is found a way over is ./ways.inc's. What Robots is played on, by its
; +mode, is one of these or a course, (ground-plan).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./course.inc")

;how many nodes there are across and along, by the grade, as a course is longer by
;its own: odd, for there to be a middle one of each
(defq +arena_sizes ''((3 5) (3 7) (5 7) (5 9) (7 9) (7 11) (9 11) (9 13)))
;what is played: a race round a course, or a battle on a battle ground
(enums +mode 0
	(enum race battle))

;module
(env-push)

;how many kinds a link may be at grade 0, one more for each grade; how hard a link
;is, by its grade, by chance, and the more down the middle; how likely it is that a
;way across is not there, and that what is to hide behind is a hole
(defq +links_least 5 +link_grade (n2d 0.55) +link_chance (n2d 0.2) +link_middle (n2d 0.25) +link_none (n2d 0.35) +block_none (n2d 0.25)
	;the lamps: how high, how far one lights, and its colour, a base's in its side's
	+lamp_high (n2d 4.2) +lamp_arm (n2d 1.1) +lamp_reach (n2d 14) +lamp_tone (doubles (n2d 8) (n2d 5.4) (n2d 2.8)))

;module

(defun way-back (way)
	; (way-back way) -> way
	;the other way round
	(% (+ way 2) +way_size))

(defun arena-size (grade)
	; (arena-size grade) -> (across along)
	(elem-get +arena_sizes grade))

(defun arena-bases (grade)
	; (arena-bases grade) -> (node node)
	;the node of each side's base, the middle one of the first row and of the last
	(bind '(across along) (arena-size grade))
	(list (/ across 2) (- (* across along) 1 (/ across 2))))

(defun arena-plan (name grade)
	; (arena-plan name grade) -> (piece ...)
	;all the squares of a battle ground that are there, a +piece each, held those of
	;the bases by a side, +held_from on; each and what is opposite it one after the
	;other
	(bind '(across along) (arena-size grade))
	(defq last_east (- (* 2 across) 2) last_north (- (* 2 along) 2) lane_mid (/ across 2)
		state (rnd-name-seed (cat "battle " name " " (str grade))) out (list) hard_of (/ (n2d grade) (const (n2d (dec +grades))))
		kinds (min (const (- +kind_base +kind_ramp)) (+ +links_least grade))
		pick (lambda () (bind '(r s) (rnd-next state)) (setq state s) r)
		some-of (lambda (n) (n2i (* (pick) (n2d n))))
		;one and the one opposite, turned half round
		lay (lambda (kind hard held east north way level rise &optional on_it)
			(defq seed (some-of 1000000))
			(setd on_it +state_none)
			(push out (list kind seed hard held on_it east north way level rise))
			(unless (and (= east (- last_east east)) (= north (- last_north north)))
				(push out (list kind seed hard (if (= held 0) 0 (- (+ +held_from +held_from 1) held)) on_it (- last_east east) (- last_north north) (way-back way) level rise))))
		hard (lambda (lane) (min +double_1 (+ (* +link_grade hard_of) (* +link_chance (pick)) (if (= lane lane_mid) +link_middle +double_0))))
		link (lambda () (+ +kind_ramp (some-of kinds)))
		;how high each row of nodes is, the same from either end
		levels (list (some-of +levels)) row_mid (/ along 2))
	(times row_mid (push levels (max 0 (min (dec +levels) (+ (last levels) (- (some-of 3) 1))))))
	(times (inc row_mid)
		(defq row (!) north (* 2 row) level (elem-get levels row))
		;the nodes of a row, those of the middle one are opposite each other
		(times (if (= row row_mid) (inc lane_mid) across)
			(defq base (and (= row 0) (= (!) lane_mid)))
			;a charge pack at one end of each row but the bases', and at both of the
			;middle one
			(lay (if base +kind_base +kind_flat) +double_0 (if base +held_from 0) (* 2 (!)) north +way_north level 0
				(if (and (= (!) 0) (> row 0)) +state_pack +state_none)))
		;the ways across, always there by a base
		(times (if (= row row_mid) lane_mid (dec across))
			(if (or (= row 0) (> (pick) +link_none))
				(lay (if (= row 0) +kind_ramp (link)) (if (= row 0) +double_0 (hard 0)) 0 (inc (* 2 (!))) north +way_east level 0)))
		(when (< row row_mid)
			(defq rise (- (elem-get levels (inc row)) level))
			(times across
				(lay (if (= rise 0) (link) +kind_climb) (hard (!)) 0 (* 2 (!)) (inc north) +way_north level rise))
			(times (dec across)
				(if (> (pick) +block_none)
					(lay +kind_block (pick) 0 (inc (* 2 (!))) (inc north) +way_north (min level (+ level rise)) 0)))))
	out)

(defun arena-lamps (pieces)
	; (arena-lamps pieces) -> ((lamp post) ...)
	;what lights a battle ground by night, as (course-lamps) has them: a post in the
	;middle of what is to hide behind, its arm out to each way by turns
	(defq out (list))
	(each (lambda (piece)
			(when (= (elem-get piece +piece_kind) +kind_block)
				(bind '(x y z) (piece-middle piece))
				(defq turn (* (const (/ +double_pi +double_2)) (n2d (elem-get piece +piece_way))) c (cos turn) s (sin turn) out_to (* +piece_half (const (n2d 0.96)))
					foot (doubles (+ x (* out_to c)) y (- z (* out_to s))))
				;on the side of its square, over the way beside it
				(push out (list (list (nums-add foot (doubles (* +lamp_arm c) (- +lamp_high +double_1/4) (neg (* +lamp_arm s)))) +lamp_reach +lamp_tone)
					(list foot +lamp_high turn)))))
		pieces)
	out)

(defun ground-plan (mode name grade)
	; (ground-plan mode name grade) -> (piece ...)
	;all the pieces of what is played on, a course one after another
	((if (= mode +mode_battle) arena-plan course-plan) name grade))

;module
(export-symbols '(arena-size arena-bases arena-plan arena-lamps ground-plan way-back))
(export-classes '())
(env-pop)
