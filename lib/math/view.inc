;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What an eye sees, for a 3D app to draw it and only what is in its view.
; The eye is a place and three ways, forward, right and up, each of length
; 1: how it looks, a matrix whose rows are its ways, (view-look), it looks
; along minus z; its lens, the frame so wide and high at a distance of 1,
; (view-lens), the width of the shape of the canvas, (view-spread); and
; the two as one, (view-matrix), a place of the world to the frame. The
; view is the four sides of the frame, each a plane through the eye, as
; the way into the view from it, (view-sides); a box or a ball whose
; bounds are all outside one side is not seen, and is not drawn,
; (view-box?) (view-ball?) (view-way?). A side is a doubles x y z, so is
; a place. The sides are what a world's view takes, (. physics :view).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././consts/numbers.inc")
(import "./vector.inc")
(import "./matrix.inc")

;module
(env-push)

(defun view-sides (forward right up spread_x spread_y)
	; (view-sides forward right up spread_x spread_y) -> (side side side side)
	;the four sides of a frame that is spread_x wide either way and spread_y
	;high at a distance of 1 along forward, each side the way into the view
	;across it, of length 1: left, right, bottom, top
	(map (lambda ((s across)) (vec-norm (nums-add (nums-scale forward s) across)))
		(list (list spread_x right) (list spread_x (nums-scale right +double_-1))
			(list spread_y up) (list spread_y (nums-scale up +double_-1)))))

(ffi "lib/math/view_box" view-box?)
; (view-box? sides eye lo hi) -> :t | :nil
;is any of a box seen, its least and most corners, lo and hi: for each
;side its corner furthest into the view, inside that side, else none of
;it is. In VP, lib/math/lisp.vp

(defun view-way? (sides way radius)
	; (view-way? sides way radius) -> :t | :nil
	;is any of a ball seen, way the way to it from the eye, no further
	;outside any side than its radius, as a world's view has it
	(defq r (neg radius))
	(every (# (> (nums-dot way %0) r)) sides))

(defun view-ball? (sides eye centre radius)
	; (view-ball? sides eye centre radius) -> :t | :nil
	;is any of a ball seen, (view-way?)
	(view-way? sides (nums-sub centre eye) radius))

(defun view-spread (spread_y w h)
	; (view-spread spread_y w h) -> double
	;how far across the frame sees at a distance of 1, of its shape, w by
	;h, and how far up
	(/ (* spread_y (n2d w)) (n2d h)))

(defun view-ray (right up forward spread_x spread_y x y)
	; (view-ray right up forward spread_x spread_y x y) -> way
	;the way, of length 1, from an eye of those ways and spreads through a place
	;of its frame, x from -1, its left edge, to 1, y from -1, its foot, to 1
	(vec-norm (nums-add forward (nums-add (nums-scale right (* x spread_x)) (nums-scale up (* y spread_y))))))

(defun view-nearest (places eye way big slack)
	; (view-nearest places eye way big slack) -> :nil | num
	;which of some things a line from an eye goes to, a way of length 1, what
	;the pointer is on: the one whose middle it goes nearest, if by no more
	;than one is big, or slack of how far off it is, that a far one can be
	;pointed at
	(defq best :nil least +double_1)
	(each (# (defq to (nums-sub %0 eye) far (vec-dot to way))
			(when (> far +double_0)
				(defq off (/ (vec-dist to (nums-scale way far)) (max big (* far slack))))
				(if (< off least) (setq least off best (!)))))
		places)
	best)

(defun view-middle (high reach over off)
	; (view-middle high reach over off) -> num
	;how high up a thing that stands on the ground an eye is to look, for as much room
	;over it in the view as under it: so high, reaching so far out from its middle, the eye
	;so far over it, radians, and so far off. What is near looks the larger, and that
	;is its feet from low down and its head from high up
	(defq s (sin over) c (cos over) deep (* +double_2 s c))
	(max +double_0 (min high (- (* high +double_1/2) (/ (- (+ (* reach high (- (* c c) (* s s))) (* reach reach deep)) (* high high deep +double_1/4)) (* +double_2 off (max c +double_1/10)))))))

(defun view-follow (look pace at vel dt ease)
	; (view-follow look pace at vel dt ease) -> (look pace)
	;a place looked at, that moves at a pace, on by dt after a thing at a place
	;and a velocity: it comes to go as that does, and to be where it is, ease of
	;the way in a second, so one that runs steadily is in the middle of the
	;view, and not ahead of it as far as it runs in that while
	(defq part (min +double_1 (* dt ease)) pace (vec-lerp pace vel part))
	(list (vec-lerp (nums-add look (nums-scale pace dt)) at part) pace))

(defun view-look (right up forward)
	; (view-look right up forward) -> mat4x4
	;how an eye looks, its rows the eye's ways, it looks along minus z
	(cat right (const (doubles +double_0)) up (const (doubles +double_0))
		(nums-scale forward +double_-1) (const (doubles +double_0 +double_0 +double_0 +double_0 +double_1))))

(defun view-lens (spread_x spread_y near far &optional reversed)
	; (view-lens spread_x spread_y near far [reversed]) -> mat4x4
	;the lens of a frame spread_x wide either way and spread_y high at a
	;distance of 1, the frustum's edges at its near plane. Its depth, z
	;over w, -1 at the near plane to 1 at the far; or with :reversed 1 at
	;the near to 0 at the far, for a vertex shader with (defreversed),
	;which keeps the same share of a distance near and far
	(defq edge_x (* spread_x near) edge_y (* spread_y near)
		lens (mat4x4-frustum (neg edge_x) edge_x edge_y (neg edge_y) near far))
	(when reversed
		(defq k (/ near (- far near)))
		(elem-set lens 10 k)
		(elem-set lens 11 (* k far)))
	lens)

(defun view-matrix (lens look &optional eye)
	; (view-matrix lens look [eye]) -> mat4x4
	;a place of the world to the frame, through an eye at a place; of no
	;eye, its turn only, for what is placed from the eye
	(if eye (mat4x4-mul lens (mat4x4-mul look (mat4x4-translate (neg (first eye)) (neg (second eye)) (neg (third eye)))))
		(mat4x4-mul lens look)))

;module
(export-symbols '(view-sides view-box? view-ball? view-way? view-spread view-ray view-nearest view-middle view-follow view-look view-lens view-matrix))
(env-pop)
