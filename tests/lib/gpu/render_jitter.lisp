(report-header "GPU: a pass moved a part of a pixel, (jitter), and one that is the draws of the pass before")

(import "gui/lisp.inc")
(import "lib/gpu/render_farm.inc")
(import "lib/gpu/shapes.inc")

(defun jt-pixels (canvas size)
	(defq stream (memory-stream))
	(pixmap-write (getf canvas +canvas_pixmap 0) stream 32)
	(stream-seek stream 0 +from_start)
	(slice (read-blk stream 1000000) 0 (* size size 4)))

(defun jt-channel (pixels x y size shift)
	(logand (>> (get-uint pixels (* 4 (+ (* y size) x))) shift) 0xff))

(defun jt-pump (pumped done)
	;the render's mail read till done says, or two minutes
	(defq select (list (mail-mbox)) t0 (pii-time))
	(until (or (done) (> (- (pii-time) t0) (const (* 120 +second))))
		(mail-timeout (first select) 20000 0)
		(bind '(idx msg) (. pumped :read select 0))
		(. pumped :tick))
	(done))

;the frame: a pass's picture copied, all of it. The passes: the jitter as
;a colour, over all of a pass, and white over the left half of one
(defq jt_size 64 jt_sky "lib/gpu/shaders/sky_vertex.shader"
	jt_copy (list jt_sky "tests/gpu/test_jitter_copy.shader")
	jt_colour (list jt_sky "tests/gpu/test_jitter_pixel.shader")
	jt_white (list jt_sky "tests/gpu/test_jitter_white.shader"))

(defun jt-shot (canvas render passes picture)
	;the frame of the passes, by the GPU, read back: the picture of one of
	;them copied
	(jt-pump render (lambda () (not (. render :busy))))
	(def render :how :nil)
	(jt-pump render (lambda ()
		(cond
			((. render :busy) :nil)
			((find (get :how render) '(:gpu :gpu_copy)))
			((. render :frame (list (list 0 '() '() (list picture) jt_copy)) passes) :nil))))
	(jt-pixels canvas jt_size))

(defun jt-run ()
	(defq canvas (canvas-shared jt_size jt_size 1) render (Render-tris canvas (first jt_copy) (second jt_copy))
		half (floats +float_-1 +float_-1 +float_0 +float_-1 +float_0 +float_1
			+float_-1 +float_-1 +float_0 +float_1 +float_-1 +float_1))
	(def render :clear +argb_black)
	(. render :mesh 0 (sky-verts) jt_sky)
	(. render :mesh 1 half jt_sky)
	;the jitter a pixel shader is told, of the pass with the draws and of
	;the one after that is them again
	(defq colour (list (list 0 '() '() '() jt_colour))
		pixels (jt-shot canvas render (list (list "a" jt_size jt_size :nil colour (list +double_1/4 +double_1/8))
				(list "b" jt_size jt_size :nil :same (list +double_-1/4 +double_0))) "p a"))
	(assert-true "the jitter of a pass is the jitter its pixel shader is told"
		(and (<= 189 (jt-channel pixels 20 20 jt_size 16) 193) (<= 157 (jt-channel pixels 20 20 jt_size 8) 161)))
	(setq pixels (jt-shot canvas render (list (list "a" jt_size jt_size :nil colour (list +double_1/4 +double_1/8))
			(list "b" jt_size jt_size :nil :same (list +double_-1/4 +double_0))) "p b"))
	(assert-true "a pass that is the draws of the pass before is drawn, moved its own way"
		(and (<= 62 (jt-channel pixels 20 20 jt_size 16) 66) (<= 126 (jt-channel pixels 20 20 jt_size 8) 130)))
	;all of a pass moved, the edge of the half a pixel over
	(defq white (list (list 1 '() '() '() jt_white)))
	(setq pixels (jt-shot canvas render (list (list "c" jt_size jt_size :nil white)) "p c"))
	(assert-true "a pass not moved has its edge where it is"
		(and (> (jt-channel pixels 0 20 jt_size 8) 200) (> (jt-channel pixels 31 20 jt_size 8) 200)
			(< (jt-channel pixels 32 20 jt_size 8) 50)))
	(setq pixels (jt-shot canvas render (list (list "c" jt_size jt_size :nil white (list +double_1 +double_0))) "p c"))
	(assert-true "a pass moved a pixel right has its edge a pixel right"
		(and (< (jt-channel pixels 0 20 jt_size 8) 50) (> (jt-channel pixels 32 20 jt_size 8) 200)
			(< (jt-channel pixels 33 20 jt_size 8) 50)))
	;and one not moved after one that was, the same draws: the jitter goes on the
	;one frame, so none is written there too
	(setq pixels (jt-shot canvas render (list (list "c" jt_size jt_size :nil white (list +double_1 +double_0))
			(list "d" jt_size jt_size :nil :same)) "p d"))
	(assert-true "a pass not moved, of the draws of one that was, is where it is"
		(and (> (jt-channel pixels 0 20 jt_size 8) 200) (< (jt-channel pixels 32 20 jt_size 8) 50)))
	(. render :close))

(cond
	((not (canvas-shared 4 4 1)) (test-skip "a pass moved" "this host has no shared memory"))
	((= (gpu-format) +gpu_code_none) (test-skip "a pass moved" "this host has no GPU"))
	(:t (jt-run)))
