;docs/apps/drive.md: the land's chunks round the eye, each level twice the last, and how one is brought to the level up's shape
(defq s (dia-scene) blue 0xffd7e6f7 green 0xffdff0d8 gold 0xffffe8a8 grey 0xfff2f4f6
	line 0xff3c4650 dim 0xff9aa4ae ink 0xff202428 deep 0xff5b8fc7 amber 0xffe0a030
	;metres to points, the eye's place, and the colour of each level
	scale (/ 360.0 3072.0) ex 1660.0 ez 1730.0 top 30.0
	fills (list 0xffffe8a8 0xffdff0d8 0xffd7e6f7 0xfff2f4f6))

(defun shape-put (d fill stroke &optional width)
	(push (second s) (cwb-shape d :fill fill :stroke stroke :width (ifn width 1.0))))

(defun split? (level x0 z0 size)
	;the app's rule, (land-split?): its nearest edge within 1.7 of its size
	(defq dx (max 0.0 (- x0 ex) (- ex (+ x0 size))) dz (max 0.0 (- z0 ez) (- ez (+ z0 size))))
	(and (> level 0) (< (sqrt (+ (* dx dx) (* dz dz))) (* 1.7 size))))

(defun square (level x0 z0)
	;a chunk, split into its four or drawn: those still to do a list, its
	;last first, the four of a split put on it the other way about so they
	;are drawn in their order
	(defq todo (list (list level x0 z0)))
	(while (defq next (pop todo))
		(bind '(level x0 z0) next)
		(defq size (* 128.0 (n2q (<< 1 level))))
		(if (split? level x0 z0 size)
			(each (lambda ((a b)) (push todo (list (dec level) (+ x0 (* (n2q a) size 0.5)) (+ z0 (* (n2q b) size 0.5)))))
				'((1 1) (0 1) (1 0) (0 0)))
			(shape-put (cwb-d-rect (* x0 scale) (+ top (* z0 scale)) (* (+ x0 size) scale) (+ top (* (+ z0 size) scale)))
				(elem-get fills level) line 0.6))))

;the chunks: nine of level 3 round the eye, each split as near as it is
(dia-say s "The chunks round the eye, seen from above" 0 18 12 :t ink)
(each (lambda ((a b)) (square 3 (* (n2q a) 1024.0) (* (n2q b) 1024.0)))
	'((0 0) (1 0) (2 0) (0 1) (1 1) (2 1) (0 2) (1 2) (2 2)))
;the eye and the way it looks
(defq px (* ex scale) pz (+ top (* ez scale)))
(push (second s) (dia-arrow px pz px (- pz 46.0)))
(shape-put (cwb-d-ellipse px pz 4.0) ink ink)
;the key to the levels
(each (lambda (l)
		(defq y (+ top 384.0 (* (n2q l) 18.0)))
		(shape-put (cwb-d-rect 0 (- y 10.0) 14 (+ y 2.0)) (elem-get fills l) line 0.6)
		(dia-say s (elem-get '("Level 0: 128 m across, with trees" "Level 1: 256 m across, with trees"
				"Level 2: 512 m across, with trees") l) 22 y 11 :nil ink))
	'(0 1 2))
(dia-say s "Levels 3 to 6, 1 km to 8 km across, lie further out." 22 (+ top 438.0) 11)

;how a chunk of level L is brought to the shape of the level up
(defq bx 420.0 by 70.0 bw 330.0 near 1.0
	at (lambda (f) (+ bx (* bw f))))
(dia-say s "One chunk of level L, by its distance" bx 18 12 :t ink)
(shape-put (cwb-d-rect (at 0.0) by (at 0.6) (+ by 34.0)) blue line)
(shape-put (cwb-d-rect (at 0.6) by (at 0.95) (+ by 34.0)) gold line)
(shape-put (cwb-d-rect (at 0.95) by (at 1.0) (+ by 34.0)) green line)
(dia-say s "its own shape" (+ (at 0.0) 8.0) (+ by 21.0) 11 :nil ink)
(dia-say s "moving to" (+ (at 0.6) 8.0) (+ by 15.0) 11 :nil ink)
(dia-say s "the level up's" (+ (at 0.6) 8.0) (+ by 28.0) 11 :nil ink)
(each (lambda ((f t))
		(push (second s) (cwb-shape (cwb-d-line (at f) (+ by 34.0) (at f) (+ by 42.0)) :stroke line :width 1.0))
		(dia-say s t (- (at f) (if (> f 0.9) (+ (dia-width t 10) 3.0) (* 0.5 (dia-width t 10)))) (+ by 54.0) 10 :nil ink))
	'((0.0 "eye") (0.6 "0.6 near") (0.95 "0.95 near")))
(push (second s) (cwb-shape (cwb-d-line (at 1.0) (+ by 34.0) (at 1.0) (+ by 62.0)) :stroke line :width 1.0))
(dia-say s "near" (- (at 1.0) (* 0.5 (dia-width "near" 10))) (+ by 72.0) 10 :nil ink)
(dia-say s "the level up's shape" (- (at 1.0) (dia-width "the level up's shape" 10)) (- by 6.0) 10 :nil ink)
(dia-say s "Near is the distance at which the level up stops splitting:" bx (+ by 98.0) 11)
(dia-say s "1.7 times the level up's size, so 435 m for a level 0 chunk." bx (+ by 114.0) 11)
(dia-say s "Each vertex carries the level up's height and normal at its" bx (+ by 140.0) 11)
(dia-say s "place, and land_vertex.shader moves it to them over the gold" bx (+ by 156.0) 11)
(dia-say s "stretch. When the coarser chunk replaces the four, they already" bx (+ by 172.0) 11)
(dia-say s "have its shape, so nothing pops." bx (+ by 188.0) 11)
(dia-say s "A square is drawn as its four chunks once all have arrived," bx (+ by 214.0) 11)
(dia-say s "otherwise as itself, otherwise by finer chunks already made," bx (+ by 230.0) 11)
(dia-say s "so there is never a hole. A skirt 1.5 cells deep hangs from" bx (+ by 246.0) 11)
(dia-say s "each edge, so no crack shows where a chunk meets a coarser one." bx (+ by 262.0) 11)

(dia-say s "Each chunk is 32 cells across, and each level is twice the size of the one below; seven levels reach the horizon." 0 (+ top 470.0) 12 :nil ink)
(dia-say s "A chunk is drawn as its four finer chunks while its nearest edge is within 1.7 times its size of the eye." 0 (+ top 488.0) 12 :nil ink)
(diagram "drive_lod" (dia-scene-doc s))
