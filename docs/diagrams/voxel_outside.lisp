;docs/apps/voxel.md: rays in a world that goes round, and in one that ends at its walls and is seen from out of it, flat here
(defq s (dia-scene) +big 200.0 +top 30.0 +ends_at 400.0 +ray 0xffc05030 +sun 0xffd09020 +stone 0xffc9a27c)
(defun line (x y x1 y1 color)
	; (line x y x1 y1 color)
	(dia-shape s (cwb-d-line x (+ +top y) x1 (+ +top y1)) :stroke color :width 2.0))

(defun arrow (x y x1 y1)
	; (arrow x y x1 y1)
	(push (second s) (dia-arrow x (+ +top y) x1 (+ +top y1))))

(defun world (at)
	; (world at)
	;a cube from the side, and what is in it
	(dia-shape s (cwb-d-rect at +top (+ at +big) (+ +top +big)) :fill +dia_paper :stroke +dia_ink :width 1.6)
	(each (lambda ((x y w h)) (dia-put s :nil (dia-box "" w h +stone) (+ at x) (+ +top y)))
		'((0.0 160.0 200.0 40.0) (120.0 70.0 40.0 90.0))))

(dia-say s "1. A world that goes round" 0 0 12 :t +dia_ink)
(world 0.0)
(dia-put s :nil (dia-box "eye" 30 18 +dia_blue 10) 60.0 (+ +top 91.0))
(line 60.0 96.0 0.0 80.0 +ray)
(arrow 200.0 80.0 162.0 70.0)
(dia-say s "out by one wall," 210 (+ +top 78.0) 11)
(dia-say s "in by the other" 210 (+ +top 92.0) 11)

(dia-say s "2. A world that ends, or one cut out" +ends_at 0 12 :t +dia_ink)
(world +ends_at)
(dia-put s :nil (dia-box "eye" 30 18 +dia_blue 10) (- +ends_at 90.0) (+ +top 11.0))
;one that comes in, meets the tower, and asks for the sun
(line (- +ends_at 60.0) 20.0 +ends_at 50.0 0x80c05030)
(arrow +ends_at 50.0 (+ +ends_at 118.0) 109.0)
(dia-put s "in" (dia-box "" 8 8 +dia_green) (- +ends_at 4.0) (+ +top 46.0))
(line (+ +ends_at 118.0) 109.0 (+ +ends_at 82.0) 0.0 +sun)
(dia-put s "out" (dia-box "" 8 8 +dia_gold) (+ +ends_at 78.0) (- +top 4.0))
(dia-say s "to the sun" (+ +ends_at 106.0) (+ +top 34.0) 11)
;one that comes in and meets nothing
(line (- +ends_at 60.0) 16.0 +ends_at 24.0 0x80c05030)
(arrow +ends_at 24.0 (+ +ends_at 240.0) 53.0)
(dia-say s "nothing met: the sky" (+ +ends_at 210.0) (+ +top 72.0) 11)
;and one that never comes in
(arrow (- +ends_at 62.0) 32.0 (- +ends_at 20.0) 236.0)
(dia-say s "never in: the sky" (- +ends_at 80.0) (+ +top 252.0) 11)
(dia-say s "green: where a ray comes in. What is cut there is met at once, by that wall's face" 0 (+ +top 282.0) 11)
(dia-say s "gold: where one to the sun is out of the world, so nothing more can be in its way" 0 (+ +top 298.0) 11)
(diagram "voxel_outside" (dia-scene-doc s))
