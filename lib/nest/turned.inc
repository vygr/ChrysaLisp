;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A shape that is turned, as on a lathe, from its side: how far out it
; is, from its foot up, said a stroke at a time,
;
;	(nest-turned stuff 12 '((:to 2 12) (:bead 2 1) (:ease 20 5 -1.5 0) (:dome 8)))
;
; a rim, a bead round it, a neck that is hollow, and a round top. What is
; made of it is bands, +nest_band of ./names.inc, that a ray meets by one
; formula each, ./nest.shader, so it is as round and as smooth as can be
; however near it is seen.
;
; A stroke goes from where the last ended, or from 0 and the radius given:
;	(:to high out)				straight, to so far up from there and so far out
;	(:step out)					flat, in or out to there
;	(:bead high more)			a bead round it, so much further out at its middle
;	(:cove high less)			a groove round it, so much further in
;	(:ease high out lean lean2)	to there, begun and ended as far out for each up as said
;	(:ball big high)			a ball so big round, its middle on the line it is turned
;								on, from as far out as it is there to so far up
;	(:dome high)				rounded in to nothing
;	(:stuff num)				what those after it are of
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./names.inc")

;module
(env-push)

(defq
	;how many pieces a stroke that is a curve is cut in, and half a bead is, each two bands, and how far
	;round a bead is gone at either end of it, where it is no more level than a band can be: the rest is flat
	+turned_cuts 3 +turned_bead_cuts 2 +turned_bead_from (n2d 1.25))

(defun turned-band (low high square slope curve stuff)
	; (turned-band low high square slope curve stuff) -> doubles
	(doubles low high square slope curve (n2d stuff) +double_0 +double_0))

(defun turned-smooth (knots stuff)
	; (turned-smooth ((y out lean) ...) stuff) -> (doubles ...)
	;the bands through so many places, each so high, so far out and going out so much for each
	;so far up: two from each to the next, that leave the one and come to the other as they
	;lean, and meet half way, so there is no edge in it
	(defq bands (list))
	(each! (lambda ((y0 r0 l0) (y1 r1 l1))
			(defq high (- y1 y0) half (* high +double_1/2) s0 (* r0 r0) s1 (* r1 r1) m0 (* r0 l0 +double_2) m1 (* r1 l1 +double_2)
				mid (- (/ (* (- s1 s0) +double_2) high) (* (+ m0 m1) +double_1/2)))
			(push bands (turned-band y0 (+ y0 half) s0 m0 (/ (- mid m0) high) stuff)
				(turned-band (+ y0 half) y1 (+ s0 (* high +double_1/4 (+ m0 mid))) mid (/ (- m1 mid) high) stuff)))
		(list knots (rest knots)))
	bands)

(defun turned-knots (at)
	; (turned-knots (lambda (part)) -> (y out lean)) -> ((y out lean) ...)
	;a curve's places, from 0 to 1 of the way along it
	(defq knots (list))
	(times (inc +turned_cuts) (push knots (at (/ (n2d (!)) (const (n2d +turned_cuts))))))
	knots)

(defun turned-swell (y out high more)
	; (turned-swell y out high more) -> ((y out lean) ...)
	;the places of a bead, or of a groove if more is less than 0, by how far round it they are
	(defq half (* high +double_1/2) knots (list))
	(each! (lambda ()
			(defq turn (* +turned_bead_from (/ (n2d (- (!) +turned_bead_cuts)) (const (n2d +turned_bead_cuts)))) up (sin turn) over (cos turn))
			(push knots (list (+ y half (* half up)) (+ out (* more over)) (neg (/ (* more up) (* half over))))))
		'() 0 (inc (* +turned_bead_cuts 2)))
	;all of its height, its ends flat
	(defq scale (/ half (- (+ y half) (first (first knots)))))
	(map (lambda ((at r lean)) (list (+ y half (* (- at y half) scale)) r (/ lean scale))) knots))

(defun nest-turned-bands (stuff out strokes)
	; (nest-turned-bands stuff out ((:kind ...) ...)) -> (doubles ...)
	;the bands of a side, from 0 up
	(defq bands (list) y +double_0 out (n2d out))
	(each (lambda (stroke)
			(defq kind (first stroke) said (map! (const n2d) (list stroke) 1 -1))
			(case kind
				(:stuff (setq stuff (second stroke)))
				(:step (setq out (first said)))
				(:to (bind '(high to) said)
					(defq lean (/ (- to out) high))
					(push bands (turned-band y (+ y high) (* out out) (* +double_2 out lean) (* lean lean) stuff))
					(setq y (+ y high) out to))
				((:bead :cove) (bind '(high more) said)
					(setq bands (cat bands (turned-smooth (turned-swell y out high (if (eql kind :cove) (neg more) more)) stuff)) y (+ y high)))
				(:ease (bind '(high to lean lean2) said)
					(setq bands (cat bands (turned-smooth (turned-knots (lambda (u)
							(defq v (- +double_1 u) d (- to out) a (- (* lean high) d) b (- d (* lean2 high)))
							(list (+ y (* u high)) (+ out (* u d) (* u v (+ (* a v) (* b u))))
								(/ (+ d (* (- v u) (+ (* a v) (* b u))) (* u v (- b a))) high)))) stuff))
						y (+ y high) out to))
				(:ball (bind '(big high) said)
					(defq down (sqrt (max +double_0 (- (* big big) (* out out)))) left (- high down) curve +double_-1)
					(push bands (turned-band y (+ y high) (* out out) (* down +double_2) curve stuff))
					(setq y (+ y high) out (sqrt (max +double_0 (- (* big big) (* left left))))))
				(:dome (bind '(high) said)
					(push bands (turned-band y (+ y high) (* out out) +double_0 (neg (/ (* out out) (* high high))) stuff))
					(setq y (+ y high) out +double_0))
				(:t (throw "No such stroke of what is turned !" stroke))))
		strokes)
	bands)

(defun turned-most (band)
	; (turned-most band) -> double
	;how far out a band is, where it is the furthest
	(bind '(low high square slope curve &ignore) band)
	(defq at (lambda (up) (+ square (* up (+ slope (* up curve))))) all (- high low) turns (if (< curve +double_0) (/ slope (* curve +double_-2)) +double_0))
	(sqrt (max (at +double_0) (at all) (at (max +double_0 (min all turns))))))

(defun nest-turned (stuff out strokes)
	; (nest-turned stuff out ((:kind ...) ...)) -> floats
	;a shape that is turned, of a stuff where its strokes do not say another, stood on y,
	;its foot at 0 and so far out there
	(defq bands (nest-turned-bands stuff out strokes) half (/ (second (last bands)) +double_2) big (reduce (# (max %0 (turned-most %1))) bands +double_0))
	(if (> (length bands) +nest_bands_most) (throw "Too many bands for a shape !" (length bands)))
	(nums-convert (cat (doubles +double_0 half +double_0 (n2d (length bands)) big half big (n2d +nest_by_turned)) (apply (const cat) bands)) (floats)))

;module
(export-symbols '(nest-turned nest-turned-bands))
(env-pop)
