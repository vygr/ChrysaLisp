;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Drive's line, a kernel: a pass of making the car's line round the
; circuit bend as evenly as it can, as K1999 of Remi Coulom does. Each
; place of the line in turn, across the road from its middle, is moved
; across it till the line through it bends as much as the mean of how it
; bends at the places apart either side, its curvature measured of the
; line itself, and held within the road, each seeing those moved before
; it. Run once, one pass round the circuit. Passes of a span, long then short, make the
; bends as wide as the road allows, a hairpin one arc in from the outside,
; in at its tightest and out again.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;the middle of the road, the way across it, plus to the left, and how
;far across the line is, moved in place
(defbuffer xs :float :read)
(defbuffer zs :float :read)
(defbuffer nxs :float :read)
(defbuffer nzs :float :read)
(defbuffer across :float :write)
;how far apart the places are, in samples, how many there are round the
;circuit, how far across the line may go either way, and how much of the
;way it is moved each pass
(definput apart :int 1)
(definput places :int 1)
(definput reach :float 1.0)
(definput pull :float 0.5)

;how far it is tried across, to see how the bending changes, and the
;least a length or a change of bending is taken as, none to divide by
(defconst nudge 0.01)
(defconst tiny "0.000001")

(defun wrap :int ((j :int))
	(- j (* places (int (floor (/ (float j) (float places)))))))

(defun place :vec2 ((j :int) (d :float))
	;a place across the road at sample j, d to the left
	(defq k (wrap j))
	(vec2 (+ (elem-get xs k) (* d (elem-get nxs k))) (+ (elem-get zs k) (* d (elem-get nzs k)))))

(defun bending :float ((a :vec2) (b :vec2) (c :vec2))
	;how much a line through three places bends, 1 over its radius, plus
	;to the left
	(defq u (- b a) v (- c b) w (- c a))
	(/ (* 2.0 (- (* (:x u) (:y v)) (* (:y u) (:x v)))) (max tiny (sqrt (* (dot u u) (dot v v) (dot w w))))))

(defun bend-at :float ((j :int) (d :float))
	;how much the line bends at sample j, it at d there, its places span
	;either side where they are
	(bending (place (- j apart) (elem-get across (wrap (- j apart)))) (place j d)
		(place (+ j apart) (elem-get across (wrap (+ j apart))))))

(defun main :void ((pass :int))
	(for (i 0 16384)
		(if (>= i places) (break))
		(defq d (elem-get across i)
			want (* 0.5 (+ (bend-at (- i apart) (elem-get across (wrap (- i apart))))
				(bend-at (+ i apart) (elem-get across (wrap (+ i apart))))))
			now (bend-at i d)
			slope (/ (- (bend-at i (+ d nudge)) now) nudge))
		(if (> (abs slope) tiny) (setq d (+ d (* pull (/ (- want now) slope)))))
		(elem-set across i (max (- 0.0 reach) (min reach d)))))
