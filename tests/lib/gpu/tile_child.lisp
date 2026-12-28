(report-header "GPU: the child that shades tiles on the CPU, onto shared pixels or sent back")

(import "lib/gpu/tile.inc")
(import "gui/lisp.inc")
(import "./shaders/shade_kit.inc")

;a pixel is where it is, in 255ths, across red and up green, and the input blue
(defq ec_file "tests/scratch/gpu_tile_child.shader" ec_w 6 ec_h 5 ec_said (list))
(save "(definput :float level) (defun main :vec4 (:vec2 frag) (vec4 (/ (floor (:x frag)) 255.0) (/ (floor (:y frag)) 255.0) level 1.0))" ec_file)
(defun ec-want (x y)
	;y down on a canvas
	(+ +argb_black (<< x 16) (<< (- ec_h y 1) 8) 0xff))
(defun ec-tiles (&rest tiles)
	; (ec-tiles (x y x1 y1 key) ...) -> (reply ...)
	(setq ec_said (list))
	(jobs-farm +shader_tile_child
		(map (lambda ((x y x1 y1 key)) (shader-tile ec_file (shader-pack (shader-load ec_file) '((level 1.0))) x y x1 y1 ec_w ec_h key)) tiles)
		1 (const (* 30 +second)) (lambda (msg jobs)
			(defq out (. jobs :answered msg))
			(if out (push ec_said msg))
			out) :nil :nil :here)
	ec_said)

(defq ec_reply (first (ec-tiles '(1 2 4 4 0))))
(assert-list-eq "it says which tile it is" '(1 2 4 4) (getf-> ec_reply +tile_reply_x +tile_reply_y +tile_reply_x1 +tile_reply_y1))
(assert-list-eq "the pixels follow if there are none to be reached, the top row first" (map (lambda ((x y)) (ec-want x y)) '((1 2) (2 2) (3 2) (1 3) (2 3) (3 3)))
	(map! (# (get-uint ec_reply (+ +tile_reply_pixels (* (!) +int_size)))) '() 0 (/ (- (length ec_reply) +tile_reply_size) +int_size)))
(defq ec_canvas (canvas-shared ec_w ec_h 1))
(cond
	((not ec_canvas) (test-skip "tiles shaded onto shared pixels" "this host has no shared memory"))
	(:t (. ec_canvas :fill 0)
		(defq ec_replies (ec-tiles (list 0 0 ec_w 2 (canvas-key ec_canvas)) (list 2 2 ec_w 4 (canvas-key ec_canvas))))
		(assert-list-eq "two on shared pixels are answered with no pixels" (list +tile_reply_size +tile_reply_size) (map (const length) ec_replies))
		(assert-true "each is on the canvas where it belongs, and nothing else is" (every (lambda (&ignore) (defq x (% (!) ec_w) y (/ (!) ec_w))
			(= (sk-argb ec_canvas x y) (if (or (< y 2) (and (< y 4) (>= x 2))) (ec-want x y) 0))) (str-alloc (* ec_w ec_h))))))
(pii-remove ec_file)
