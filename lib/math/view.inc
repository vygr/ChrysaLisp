;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What an eye sees, for a 3D app to draw only what is in its view. The
; view is the four sides of the frame, each a plane through the eye, as
; the way into the view from it, (view-sides); a box or a ball whose
; bounds are all outside one side is not seen, and is not drawn,
; (view-box?) and (view-ball?). A side is a doubles x y z, so is a place.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/consts/numbers.inc")
(import "lib/math/vector.inc")

;module
(env-push)

(defun view-sides (forward right up spread_x spread_y)
	; (view-sides forward right up spread_x spread_y) -> (side side side side)
	;the four sides of a frame that is spread_x wide either way and spread_y
	;high at a distance of 1 along forward, each side the way into the view
	;across it, of length 1: left, right, bottom, top
	(map (lambda ((s across)) (vector-norm (nums-add (nums-scale forward s) across)))
		(list (list spread_x right) (list spread_x (nums-scale right +double_-1))
			(list spread_y up) (list spread_y (nums-scale up +double_-1)))))

(defun view-box? (sides eye lo hi)
	; (view-box? sides eye lo hi) -> :t | :nil
	;is any of a box seen, its least and most corners, lo and hi: for each
	;side its corner furthest into the view, inside that side, else none of
	;it is
	(bind '(lx ly lz) (nums-sub lo eye))
	(bind '(hx hy hz) (nums-sub hi eye))
	(every (lambda ((sx sy sz))
			(>= (+ (* sx (if (> sx +double_0) hx lx)) (* sy (if (> sy +double_0) hy ly))
				(* sz (if (> sz +double_0) hz lz))) +double_0))
		sides))

(defun view-ball? (sides eye centre radius)
	; (view-ball? sides eye centre radius) -> :t | :nil
	;is any of a ball seen, no further outside any side than its radius
	(defq d (nums-sub centre eye) r (neg radius))
	(every (# (>= (nums-dot d %0) r)) sides))

;module
(export-symbols '(view-sides view-box? view-ball?))
(env-pop)
