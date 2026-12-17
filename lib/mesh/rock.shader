;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A rock, a field, lib/mesh/field.inc, of the numbers lib/mesh/rock.inc
; gives it, (rock-form). A ball squashed along its three axes, its
; radius each way of the noise of that way, at two sizes, and ridged
; noise over that, sharp crests and not lumps; cut by planes, flat
; faces broken off it meeting at edges; with bites out of it where
; balls are taken away; and chips, small chunks cracked out of its
; face, each what is past a plane and inside a ball.
;
; All of it is how far the rock goes along each way out from its
; middle: the lumps, and the first place the way crosses a cut, or
; comes to a bite or a chip. So every way out leaves the rock the once,
; and its surface is always the one closed piece, of any numbers: a bite
; or a chip takes what is past it along the way with it, never cutting
; a lump off to float on its own, and none leaves a hollow inside.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/shaders/noise.shader")

;the planes it is broken by, each a way out and how far, four numbers; the
;balls taken out of it, each where and how big, four; and the chunks
;cracked out of it, each a ball, where and how big, and a plane, a way out
;and how far, eight
(defbuffer rock_cuts :float :read)
(defbuffer rock_bites :float :read)
(defbuffer rock_chips :float :read)

;where in the noise its lumps are, its three axes, how far out its lumps
;are, and how many cuts, bites and chips it has, no more than 8, 8 and 16
(definput :vec3 rock_seed)
(definput :vec3 rock_squash)
(definput :float rock_mid 0.55)
(definput :int rock_cuts_n 0)
(definput :int rock_bites_n 0)
(definput :int rock_chips_n 0)

;its ridges, the scale of their noise and their height; the scales of its
;big and small lumps
(defconst rock_ridge_scale 3.1 rock_ridge_height 0.12 rock_big 1.7 rock_small 4.3 rock_tiny "0.000001"
	;how steeply the rock rises from the rim of a bite or a chip, as a way
	;misses it by more
	rock_rim 4.0
	;how far out it may go, of the cube it is made in
	rock_inside 0.9)

(defun field :float (:vec3 p)
	;the way out from the middle, and how far along it p is
	(defq s (sqrt (+ (dot p p) rock_tiny)) u (/ p s)
		;the way squashed, where in the noise its lumps are
		qu (/ u rock_squash) k (length qu) way (+ (/ qu k) rock_seed)
		;and ridges, noise folded at its middle, sharp where it folds
		ridge (- 1.0 (abs (- (* 2.0 (noise3 (* way rock_ridge_scale))) 1.0)))
		;how far out along the way its lumps big and small reach
		far (/ (+ rock_mid (* 0.25 (noise3 (* way rock_big))) (* 0.1 (noise3 (* way rock_small)))
			(* rock_ridge_height ridge ridge)) k))
	;each cut, all past a plane broken off: as far as the way crosses it
	(for (i 0 8)
		(if (< i rock_cuts_n)
			(progn
				(defq at (* i 4) nu (dot u (vec3 (elem-get rock_cuts at) (elem-get rock_cuts (+ at 1)) (elem-get rock_cuts (+ at 2)))))
				(if (> nu 0.0) (setq far (min far (/ (max (elem-get rock_cuts (+ at 3)) 0.0) nu)))))))
	;each bite, a ball taken out: as far as the way comes to it, all past
	;it along the way taken with it; a way that misses it as far as where
	;it comes nearest and rock_rim times as much again as it misses by, so
	;its rim is a slope and no step, the field never jumps
	(for (i 0 8)
		(if (< i rock_bites_n)
			(progn
				(defq at (* i 4) c (vec3 (elem-get rock_bites at) (elem-get rock_bites (+ at 1)) (elem-get rock_bites (+ at 2)))
					r (elem-get rock_bites (+ at 3)) cu (dot c u) dd (max (- (dot c c) (* cu cu)) 0.0)
					h (sqrt (max (- (* r r) dd) 0.0)) miss (max (- (sqrt dd) r) 0.0))
				(if (> cu 0.0) (setq far (min far (max (+ (- cu h) (* rock_rim miss)) 0.0)))))))
	;each chip, what is past its plane and in its ball cracked out: as far
	;as the way comes to the part of the ball past the plane, a way that
	;misses that part a slope as a bite's
	(for (i 0 16)
		(if (< i rock_chips_n)
			(progn
				(defq at (* i 8) c (vec3 (elem-get rock_chips at) (elem-get rock_chips (+ at 1)) (elem-get rock_chips (+ at 2)))
					r (elem-get rock_chips (+ at 3)) cu (dot c u) dd (max (- (dot c c) (* cu cu)) 0.0)
					h (sqrt (max (- (* r r) dd) 0.0)) miss (max (- (sqrt dd) r) 0.0)
					lo (- cu h) hi (+ cu h) off (elem-get rock_chips (+ at 7))
					nu (dot u (vec3 (elem-get rock_chips (+ at 4)) (elem-get rock_chips (+ at 5)) (elem-get rock_chips (+ at 6)))))
				(cond
					((> nu 0.0) (setq lo (max lo (/ off nu))))
					((< nu 0.0) (setq hi (min hi (/ off nu)))))
				(if (and (> cu 0.0) (or (/= nu 0.0) (< off 0.0)))
					(setq far (min far (max (+ lo (* rock_rim (+ miss (max (- lo hi) 0.0)))) 0.0)))))))
	;inside the cube it is made in, and inside what a grid of 11 each way
	;marches of it, so it is closed, never cut open by the edge of its
	;grid; and how far past where the rock ends along the way, as far out
	;as its lumps were before: so a rock of no cuts, bites and chips,
	;inside its cube, is the field it was
	(setq far (min far (/ rock_inside (max (abs (:x u)) (max (abs (:y u)) (abs (:z u)))))))
	(* (- s far) k))
