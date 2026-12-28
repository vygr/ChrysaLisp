;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Noise, functions for a shader to import: a number that looks
; random of a place on a lattice, value noise across a plane and
; through space made of it, at a few sizes, or going round for a
; picture, an easing, and what is kept of a layer too fine for a
; pixel. The same on the GPU and the CPU to the bit, so what Lisp
; asks of a shader's function, (shader-vp-func), is what was drawn.
; No inputs, no main.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;a number from 0 to 1 that looks random, of a place on the lattice, the
;same on the GPU and the CPU to the bit. sdf.shader's hash, of the sine of
;a number in the thousands times 43758, is the GPU's sine's last bits made
;big, which are not the VP's: the hills differed. This is the permute of
;Gustavson's noise, (34 x + 1) x mod 289, on whole numbers no bigger than a
;float holds exactly, so every step is exact everywhere. It repeats every
;289 of the lattice, 32000 across at the size of the hills
(defun permute :float (:float x)
	(mod (* (+ (* 34.0 x) 1.0) x) 289.0))

(defun lattice2 :float (:vec2 i)
	(/ (permute (+ (permute (mod (:x i) 289.0)) (mod (:y i) 289.0))) 289.0))

(defun lattice3 :float (:vec3 i)
	(/ (permute (+ (permute (+ (permute (mod (:x i) 289.0)) (mod (:y i) 289.0))) (mod (:z i) 289.0))) 289.0))

;value noise, smooth from 0 to 1, across the land and through space: the
;numbers of the corners of the lattice round a place, (lattice2) and
;(lattice3) of each, mixed. A corner's number is the permute of its x,
;then of that and its y, then of that and its z: the corners that share
;an x, or an x and a y, share that much of it, so it is worked out the
;once for them, 6 permutes where four of (lattice2) are 8, 14 where eight
;of (lattice3) are 24, every number the same to the bit
(defun noise2 :float (:vec2 p)
	(defq i (floor p) f (fract p))
	(setq f (* f f (- 3.0 (* 2.0 f))))
	(defq x0 (permute (mod (:x i) 289.0)) x1 (permute (mod (+ (:x i) 1.0) 289.0))
		y0 (mod (:y i) 289.0) y1 (mod (+ (:y i) 1.0) 289.0))
	(mix (mix (/ (permute (+ x0 y0)) 289.0) (/ (permute (+ x1 y0)) 289.0) (:x f))
		(mix (/ (permute (+ x0 y1)) 289.0) (/ (permute (+ x1 y1)) 289.0) (:x f)) (:y f)))

(defun noise3 :float (:vec3 p)
	(defq i (floor p) f (fract p))
	(setq f (* f f (- 3.0 (* 2.0 f))))
	(defq x0 (permute (mod (:x i) 289.0)) x1 (permute (mod (+ (:x i) 1.0) 289.0))
		y0 (mod (:y i) 289.0) y1 (mod (+ (:y i) 1.0) 289.0)
		z0 (mod (:z i) 289.0) z1 (mod (+ (:z i) 1.0) 289.0)
		a00 (permute (+ x0 y0)) a10 (permute (+ x1 y0)) a01 (permute (+ x0 y1)) a11 (permute (+ x1 y1)))
	(mix
		(mix (mix (/ (permute (+ a00 z0)) 289.0) (/ (permute (+ a10 z0)) 289.0) (:x f))
			(mix (/ (permute (+ a01 z0)) 289.0) (/ (permute (+ a11 z0)) 289.0) (:x f)) (:y f))
		(mix (mix (/ (permute (+ a00 z1)) 289.0) (/ (permute (+ a10 z1)) 289.0) (:x f))
			(mix (/ (permute (+ a01 z1)) 289.0) (/ (permute (+ a11 z1)) 289.0) (:x f)) (:y f))
		(:z f)))

;0 below lo, 1 above hi, and smooth between
(defun ease :float (:float lo hi x)
	(defq t (clamp (/ (- x lo) (- hi lo)) 0.0 1.0))
	(* t t (- 3.0 (* 2.0 t))))

;how much of a layer of a size is kept where a pixel is foot wide, gone
;as a pixel is near as wide as it
(defun layer-keep :float (:float size foot)
	(- 1.0 (ease (* 0.4 size) (* 0.8 size) foot)))

;noise at a few sizes, each half the one before and half as high, from
;0 to near 1. Each is turned and made twice as fine by the one step, so
;the sizes do not line up
(defun fbm2 :float (:vec2 p)
	(defq v 0.0 a 0.5 q p)
	(for (i 0 5)
		(setq v (+ v (* a (noise2 q)))
			q (vec2 (- (* (:x q) 1.6) (* (:y q) 1.2)) (+ (* (:x q) 1.2) (* (:y q) 1.6)))
			a (* a 0.5)))
	v)

;noise that goes round after size of its lattice each way, for a picture
;that is laid side by side with itself
(defun round-noise :float (:vec2 p size)
	(defq i (floor p) j (+ i (vec2 1.0)) t (fract p) f (* t t (- 3.0 (* 2.0 t)))
		x0 (mod (:x i) (:x size)) x1 (mod (:x j) (:x size)) y0 (mod (:y i) (:y size)) y1 (mod (:y j) (:y size)))
	(mix (mix (lattice2 (vec2 x0 y0)) (lattice2 (vec2 x1 y0)) (:x f))
		(mix (lattice2 (vec2 x0 y1)) (lattice2 (vec2 x1 y1)) (:x f)) (:y f)))

;how near a line of a grid of n across a value is, 1 on it
(defun line-near :float (:float v n)
	(- 1.0 (ease 0.0 0.06 (abs (- (fract (+ (* v n) 0.5)) 0.5)))))
