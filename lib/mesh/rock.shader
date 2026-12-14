;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A rock, a field, lib/mesh/field.inc, of the numbers lib/mesh/rock.inc
; gives it, (rock-form). A ball squashed along its three axes, its
; radius each way of the noise of that way, at two sizes, and ridged
; noise over that, sharp crests and not lumps; cut by planes, flat
; faces broken off it meeting at edges; with bites out of it where
; balls are taken away; and chips, small chunks cracked out of its
; face, each what is past a plane and inside a ball.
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
(defconst rock_ridge_scale 3.1 rock_ridge_height 0.12 rock_big 1.7 rock_small 4.3 rock_tiny "0.000001")

(defun field :float (:vec3 p)
	(defq q (/ p rock_squash) r (sqrt (+ (dot q q) rock_tiny))
		;the way out from the middle, its lumps big and small
		way (+ (/ q r) rock_seed)
		;and ridges, noise folded at its middle, sharp where it folds
		ridge (- 1.0 (abs (- (* 2.0 (noise3 (* way rock_ridge_scale))) 1.0)))
		d (- r (+ rock_mid (* 0.25 (noise3 (* way rock_big))) (* 0.1 (noise3 (* way rock_small)))
			(* rock_ridge_height ridge ridge))))
	;each cut, all past a plane broken off
	(for (i 0 8)
		(if (< i rock_cuts_n)
			(setq d (max d (- (dot p (vec3 (elem-get rock_cuts (* i 4)) (elem-get rock_cuts (+ (* i 4) 1))
				(elem-get rock_cuts (+ (* i 4) 2)))) (elem-get rock_cuts (+ (* i 4) 3)))))))
	;each bite, a ball taken out
	(for (i 0 8)
		(if (< i rock_bites_n)
			(setq d (max d (- (elem-get rock_bites (+ (* i 4) 3))
				(length (- p (vec3 (elem-get rock_bites (* i 4)) (elem-get rock_bites (+ (* i 4) 1))
					(elem-get rock_bites (+ (* i 4) 2))))))))))
	;each chip, what is past its plane and in its ball cracked out
	(for (i 0 16)
		(if (< i rock_chips_n)
			(setq d (max d (min
				(- (dot p (vec3 (elem-get rock_chips (+ (* i 8) 4)) (elem-get rock_chips (+ (* i 8) 5))
					(elem-get rock_chips (+ (* i 8) 6)))) (elem-get rock_chips (+ (* i 8) 7)))
				(- (elem-get rock_chips (+ (* i 8) 3))
					(length (- p (vec3 (elem-get rock_chips (* i 8)) (elem-get rock_chips (+ (* i 8) 1))
						(elem-get rock_chips (+ (* i 8) 2)))))))))))
	d)
