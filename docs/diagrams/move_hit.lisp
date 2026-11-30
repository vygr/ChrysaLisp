;docs/lisp/move.md: two bodies meeting, what (:hit) is told and what it does to them
(defq s (dia-scene) blue 0xffd7e6f7 gold 0xffffe8a8 line 0xff3c4650 dim 0xff9aa4ae
	ink 0xff202428 amber 0xffe0a030 deep 0xff5b8fc7)

(defun shape-put (d fill stroke &optional width)
	(push (second s) (cwb-shape d :fill fill :stroke stroke :width (ifn width 1.2))))

(defun mark (x y)
	(shape-put (cwb-d-ellipse x y 3) line 0))

(defun go (x y x1 y1 color)
	;an arrow of a velocity
	(push (second s) (cwb-shape (cwb-d-line x y x1 y1) :stroke color :width 2.5 :cap1 :butt :cap2 :arrow)))

;meeting: a heavy, b light, b sunk into a by depth
(dia-say s "as they meet" 0 18 12 :t ink)
(shape-put (cwb-d-ellipse 90 130 60) gold line)
(shape-put (cwb-d-ellipse 180 130 40) blue line)
(mark 90 130)
(mark 180 130)
(dia-say s "a" 84 160 12 :t ink)
(dia-say s "b" 176 160 12 :t ink)
;ra and rb, each as far as it reaches to where they meet
(push (second s) (cwb-shape (cwb-d-line 90 130 150 130) :stroke line :width 1.0))
(push (second s) (cwb-shape (cwb-d-line 180 130 140 130) :stroke line :width 1.0))
(dia-say s "ra" 112 124 11 :nil ink)
(dia-say s "rb" 160 146 11 :nil ink)
;how deep one is in the other
(shape-put (cwb-d-rect 140 126 150 134) amber amber)
(dia-say s "depth" 128 222 11 :nil ink)
(push (second s) (cwb-shape (cwb-d-line 145 210 145 140) :stroke amber :width 1.0 :cap2 :arrow))
;the way, from a to b, and how they were going
(push (second s) (dia-arrow 90 50 180 50))
(dia-say s "way, of length 1" 92 42 11 :nil ink)
(go 40 130 70 130 dim)
(go 230 130 205 130 dim)
(dia-say s "closing" 18 108 10 :nil 0xff5c6670)

;after: bounced apart, the lighter the more, and shoved out of each other
(dia-say s "after (:hit)" 330 18 12 :t ink)
(shape-put (cwb-d-ellipse 410 130 60) gold line)
(shape-put (cwb-d-ellipse 503 130 40) 0 dim 1.0)
(shape-put (cwb-d-ellipse 512 130 40) blue line)
(mark 410 130)
(mark 512 130)
(go 345 130 322 130 deep)
(go 555 130 610 130 deep)
(dia-say s "a, heavy, little" 340 205 11 :nil ink)
(dia-say s "b, light, more" 490 205 11 :nil ink)
(dia-say s "shoved out, eased in" 470 72 11 :nil ink)

(dia-say s "(. mover :hit a b way depth ra rb): if closing, bounced apart by the less of their :bounce, the slide" 0 250 12 :nil ink)
(dia-say s "across taken down by their :grind and spinning each by their :grip; shoved apart by the depth," 0 268 12 :nil ink)
(dia-say s "the lighter the more. It gives how fast they were closing." 0 286 12 :nil ink)
(diagram "move_hit" (dia-scene-doc s))
