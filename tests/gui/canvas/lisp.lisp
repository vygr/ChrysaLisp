(report-header "Canvas: its shades, tiles, copies, loaders, and what its bindings will not take")
;nothing before it, so what it needs and does not import is an error here
(import "gui/canvas/lisp.inc")
(import "././ctx/draws.inc")
(import "./././system/data/canvas_pixels.inc")

;a shade is of each channel alone, and the alpha is left
(defun ca-shades (argb) (map (# (%0 argb)) (list canvas-darker canvas-brighter canvas-shade canvas-tint)))
(defun ca-channels (&rest rgbs)
	; (ca-channels (r g b) ...) -> (argb ...)
	(map (lambda ((r g b)) (+ (<< 0x80 24) (<< r 16) (<< g 8) b)) rgbs))
(assert-list-eq "darker a half, brighter a half and a half more, shade and tint a quarter of the way"
	(ca-channels '(0x40 0x20 0x10) '(0xc0 0xa0 0x90) '(0x60 0x30 0x18) '(0x9f 0x6f 0x57))
	(ca-shades (first (ca-channels '(0x80 0x40 0x20)))))
(assert-list-eq "black" (ca-channels '(0 0 0) '(0x80 0x80 0x80) '(0 0 0) '(0x3f 0x3f 0x3f))
	(ca-shades (first (ca-channels '(0 0 0)))))
(assert-list-eq "and none of one runs into the next" (ca-channels '(0x7f 0 0x7f) '(0xff 0x80 0xff) '(0xc0 0 0xc0) '(0xff 0x3f 0xff))
	(ca-shades (first (ca-channels '(0xff 0 0xff)))))

;a scale is more pixels for the same size
(defq ca_twice (Canvas 10 6 2))
(assert-list-eq "a canvas of scale 2 is the size asked" '(10 6) (. ca_twice :constraint))
(assert-eq "with four pixels to each of it" (* 4 10 6) (length (canvas-pixels ca_twice)))

(defun ca-row (&rest argbs)
	; (ca-row argb ...) -> canvas
	;a canvas of a row of pixels, by a tile
	(. (defq canvas (Canvas (length argbs) 1)) :tile (apply (const cat) (map (# (char %0 +int_size)) argbs))
		0 0 (length argbs) 1)
	canvas)
(assert-list-eq "a tile is a row of colors, put where it is told" '(0 0 0 0 0xff000001 0xff000002 0 0xff000003 0xff000004)
	(progn (defq ca_tiled (Canvas 3 3))
		(. ca_tiled :tile (apply (const cat) (map (# (char %0 +int_size)) '(0xff000001 0xff000002 0xff000003 0xff000004))) 1 1 3 3)
		(canvas-pixels ca_tiled)))
(assert-eq "and says how many it was" 2 (. (Canvas 3 3) :tile (cat (char 0 +int_size) (char 0 +int_size)) 0 0 2 1))

;a box made clear, not drawn over
(defq ca_clear (Canvas 4 2))
(. ca_clear :fill 0xff010203)
(. ca_clear :clear 0 2 1 9 9)
(assert-list-eq "a box of it cleared, as much of it as is there" '(0xff010203 0xff010203 0xff010203 0xff010203 0xff010203 0xff010203 0 0)
	(canvas-pixels ca_clear))
(. ca_clear :clear 0xff000009 -3 -3 4 4)
(assert-eq "from off its corner, the one pixel" 0xff000009 (first (canvas-pixels ca_clear)))
(assert-eq "and no more" 0xff010203 (second (canvas-pixels ca_clear)))

;one canvas made from another
(defun ca-made (method from w h)
	; (ca-made method from w h) -> (argb ...)
	(defq canvas (Canvas w h))
	((.? canvas method) canvas method from)
	(canvas-pixels canvas))
(assert-list-eq "a copy the other way about" '(0xff000003 0xff000002 0xff000001)
	(ca-made :flip_x (ca-row 0xff000001 0xff000002 0xff000003) 3 1))
(assert-list-eq "the same size is a copy" '(0xff000001 0xff000002) (ca-made :resize (ca-row 0xff000001 0xff000002) 2 1))
(defq ca_big (Canvas 4 2))
(. ca_big :tile (apply (const cat) (map (# (char %0 +int_size))
	'(0xff000010 0xff000020 0xff100000 0xff100000 0xff000030 0xff000040 0xff300000 0xff300000))) 0 0 4 2)
(defq ca_wide (ca-made :resize (ca-row 0xff000001 0xff000002) 1000 300))
;a place in the source is worked out to a 256th of a pixel
(assert-list-eq "made bigger by more than that, each pixel is still one of the source's, half of them each" (list 150000 150000)
	(map (lambda (argb) (length (filter (# (= %0 argb)) ca_wide))) '(0xff000001 0xff000002)))
(assert-list-eq "half the size is the mean of each four" '(0xff000028 0xff200000) (ca-made :resize ca_big 2 1))

;one that is only ever shown has no pixels, and nothing is drawn on it
(defq ca_shown (Canvas 9 5 1 +canvas_flag_free))
(assert-eq "it has none" :nil (getf ca_shown +canvas_pixmap 0))
(assert-list-eq "and is the size it was made" '(9 5) (. ca_shown :constraint))
(assert-true "each thing drawn on it is nothing, and gives it"
	(every (# (eql %0 ca_shown)) (list (. ca_shown :fill 1) (. ca_shown :clear 1 0 0 9 9) (. ca_shown :plot 1 1)
		(. ca_shown :fbox 0 0 9 9) (. ca_shown :set_clip 0 0 9 9) (. ca_shown :resize ca_big) (. ca_shown :flip_x ca_big)
		(. ca_shown :fpoly 0.0 0.0 +winding_odd_even (list (path 0.0 0.0 5.0 0.0 5.0 5.0))))))
(assert-list-eq "it is black till it has a picture" (list (list +argb_black 0 0 9 5)) (draws-filled (draws-of ca_shown)))
(assert-eq "it has no key" 0 (canvas-key ca_shown))

;what two show, exchanged: the textures, and that one of them is the GPU's
(defq ca_font (create-font "fonts/OpenSans-Regular.ctf" 12) ca_a (Canvas 60 40) ca_b (Canvas 60 40)
	ca_ta (font-sym-texture ca_font 'a) ca_tb (font-sym-texture ca_font 'wide))
(setf ca_a +canvas_texture ca_ta 0)
(setf ca_b +canvas_texture ca_tb 0)
(. ca_a :set_canvas_flags (bit-mask +canvas_flag_antialias +canvas_flag_shader))
(. ca_a :exchange ca_b)
(assert-true "each has the other's texture"
	(and (eql (getf ca_a +canvas_texture 0) ca_tb) (eql (getf ca_b +canvas_texture 0) ca_ta)))
(assert-list-eq "and that it is the GPU's goes with it, no other flag" (list +canvas_flag_antialias +canvas_flag_shader)
	(list (getf ca_a +canvas_flags 0) (getf ca_b +canvas_flags 0)))
(bind '(ca_w ca_h) (rest (texture-sized ca_tb)))
(assert-list-eq "it is drawn in the middle" (list (list :blit (/ (- 60 ca_w) 2) (/ (- 40 ca_h) 2) ca_w ca_h +argb_white 0 0 ca_w ca_h))
	(draws-of ca_a))
(def ca_a :offset_x 1 :offset_y -2)
(assert-list-eq "or where it is told" '(:blit 1 -2) (slice (first (draws-of ca_a)) 0 3))

;the loaders, by the end of a file's name
(assert-list-eq "each kind of picture has its own, told by how its name ends" '(".cpm" ".png" ".tga" :nil :nil)
	(map (# (if (defq kind (canvas-loader-of %0)) (elem-get kind +loader_ext))) '("a/b.cpm" "x.png" "x.cpm.tga" "png" "")))
(assert-true "with what says its size and what reads it, each once"
	(and (every (# (and (lambda? (first (elem-get %0 +loader_info))) (lambda? (first (elem-get %0 +loader_load))))) *canvas_loaders*)
		(= (length *canvas_loaders*) (length (unique (sort (map (const first) *canvas_loaders*) (const cmp)))))))
(assert-list-eq "a file of no kind, or not there, has no size" '((-1 -1 -1) (-1 -1 -1))
	(list (canvas-info "README.md") (canvas-info "tests/scratch/no_such.png")))
(assert-eq "and is not loaded" :nil (canvas-load "README.md" +load_flag_noswap))
(defq ca_mice "media/images/mice.cpm" ca_load (bit-mask +load_flag_shared +load_flag_noswap) ca_one (canvas-load ca_mice ca_load))
(assert-list-eq "a picture is the size it says" (slice (canvas-info ca_mice) 0 2) (. ca_one :constraint))
(assert-true "loaded to be shared, the second has the pixels of the first"
	(eql (getf ca_one +canvas_pixmap 0) (getf (canvas-load ca_mice ca_load) +canvas_pixmap 0)))

;the colors of a gradient, 256 from its first stop to its last
(defun ca-lut (at &rest stops) (elem-get (canvas-gradient-lut stops) at))
(assert-list-eq "black to white is each grey" (map (# (+ 0xff000000 (* %0 0x10101))) '(0 1 128 255))
	(map (# (ca-lut %0 '(0.0 0xff000000) '(1.0 0xffffffff))) '(0 1 128 255)))
(assert-list-eq "before the first and after the last are theirs" '(0xff0000ff 0xffff0000)
	(map (# (ca-lut %0 '(0.25 0xff0000ff) '(0.75 0xffff0000))) '(10 245)))
(assert-list-eq "one stop is all of it" '(0x80123456 0x80123456) (map (# (ca-lut %0 '(0.5 0x80123456))) '(0 255)))

;what the bindings refuse
(defq ca_canvas (Canvas 4 4))
(assert-error "a width less than none" (Canvas -1 4) "(create-canvas width height scale flags) wrong_types")
(assert-error "a scale of none" (Canvas 4 4 0) "(create-canvas width height scale flags) wrong_types")
(assert-error "a size that is a str" (Canvas "4" 4) "(create-canvas width height scale flags) wrong_types")
(assert-error "a canvas for a pixmap" (Canvas-pixmap ca_canvas) "(create-canvas-pixmap pixmap) wrong_types")
(assert-error "a color by name" (. ca_canvas :fill "red") "(canvas-fill canvas argb) wrong_types")
(assert-error "a box short of a side" ((ffi "gui/canvas/lisp_clear") ca_canvas 0 0 0 1) "(canvas-clear canvas argb x y w h) wrong_types")
(assert-error "a point with no y" (. ca_canvas :plot 1 :nil) "(canvas-plot canvas x y) wrong_types")
(assert-error "a side that is a str" (. ca_canvas :fbox 0 0 1 "1") "(canvas-fbox canvas x y w h) wrong_types")
(assert-error "a place that is not a fixed" (. ca_canvas :fpoly 0 0 0 (list)) "(canvas-fpoly canvas x y mode list) wrong_types")
(assert-error "a path of an x with no y" (. ca_canvas :fpoly 0.0 0.0 0 (list (path 0.0 0.0 1.0))) "(canvas-fpoly canvas x y mode list) wrong_types")
(assert-error "a view to size it from" (. ca_canvas :resize (View)) "(canvas-resize canvas canvas) wrong_types")
(assert-error "or to turn about" (. ca_canvas :flip_x (View)) "(canvas-flip-x canvas canvas) wrong_types")
(assert-list-eq "a tile of no width, or height, or less, is no pixels" '(0 0 0)
	(list (. ca_canvas :tile "" 0 0 0 0) (. ca_canvas :tile "abcd" 0 0 1 0) (. ca_canvas :tile "abcd" 2 0 1 1)))
(each (lambda ((x y))
		(assert-error (cat "of more pixels than its data has, " (str x) " by " (str y)) (. ca_canvas :tile "abcd" 0 0 x y)
			"(canvas-tile canvas data x1 y1 x2 y2) wrong_types"))
	(list '(2 1) '(1 2) '(4 40000000) (list (<< 1 32) (<< 1 32))))
(assert-error "a tile that is a list" (. ca_canvas :tile '(1) 0 0 1 1) "(canvas-tile canvas data x1 y1 x2 y2) wrong_types")
