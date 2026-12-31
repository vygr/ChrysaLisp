(report-header "Eyes: the shader of the Eyes app, two balls that turn to look")

(import "gui/lisp.inc")
(import "lib/gpu/vp.inc")

(defq ey_program (shader-load "apps/desktop/eyes/eyes.shader") ey_native (shader-vp ey_program)
	ey_w 128 ey_h 64)

(defun ey-look (x y)
	;a gaze, so far to the right and so far down, as the app works it out
	(defq len (sqrt (+ (* x x) (* y y) 1.44)))
	(map (# (n2d (/ %0 len))) (list x y -1.2)))

(defun ey-draw (left right)
	; (ey-draw left right) -> pixels
	;both eyes, as the app draws them, and the pixels as they are saved
	(defq canvas (Canvas ey_w ey_h) pixmap (getf canvas +canvas_pixmap 0)
		stream (memory-stream))
	(shader-vp-draw ey_native
		(shader-vp-frame ey_program ey_native (list
				(list 'resolution (list ey_w ey_h))
				(list 'look_left left) (list 'look_right right)
				(list 'iris_color (map (const n2d) '(0.0 1.0 0.0)))
				(list 'iris_size 0.49) (list 'pupil_size 0.4)))
		pixmap 0 0 ey_w ey_h ey_h :t)
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* ey_w ey_h 4)))

(defun ey-at (pixels x y)
	; (ey-at pixels x y) -> (alpha red green blue)
	(defq p (get-uint pixels (* (+ x (* y ey_w)) 4)))
	(map (# (logand (>> p %0) 0xff)) '(24 16 8 0)))

;looking straight out
(defq ey_out (ey-draw (ey-look 0.0 0.0) (ey-look 0.0 0.0)))
(assert-list-eq "the corner of the frame is clear, so is the gap between the eyes, top and middle" '((0 0 0 0) (0 0 0 0)) (list (ey-at ey_out 0 0) (ey-at ey_out 64 1)))
(bind '((a r g b) (a1 r1 g1 b1) (a2 r2 g2 b2)) (map (# (ey-at ey_out %0 %1)) '(32 43 32) '(32 32 58)))
(assert-list-eq "the middle of an eye that looks at us is its pupil, solid and dark, next to it is the iris, the green it was given, and out by the edge is the white" '(:t :t :t)
	(list (and (= a 255) (< (max r g b) 40)) (and (= a1 255) (> g1 (* 2 (max r1 b1)))) (and (= a2 255) (> (min r2 g2 b2) 50) (< (- (max r2 g2 b2) (min r2 g2 b2)) 60))))
(assert-eq "the two eyes that look the same way are the same"
	(str (map! (# (ey-at ey_out (!) 20)) '() 4 60)) (str (map! (# (ey-at ey_out (+ (!) 64) 20)) '() 4 60)))

;looking away
(defq ey_side (ey-draw (ey-look 2.4 0.0) (ey-look 0.0 0.0)))
(bind '((a r g b) (& r1 & b1)) (list (ey-at ey_side 32 32) (ey-at ey_side 58 32)))
(assert-true "an eye that looks to the side has the white in its middle, and its iris or pupil over at that side" (and (= a 255) (> (min r g b) 150) (< (min r1 b1) 100)))
(assert-eq "the other eye is as it was"
	(str (map! (# (ey-at ey_out (!) 32)) '() 64 128)) (str (map! (# (ey-at ey_side (!) 32)) '() 64 128)))
