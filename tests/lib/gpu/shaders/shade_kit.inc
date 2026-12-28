;what the modules of lib/gpu/shaders/ ask a shader by, all of it on the CPU:
;a function of a file of functions, a pixel of a pixel shader given what its
;vertex shader would hand it, and a vertex placed by a vertex shader

(import "gui/lisp.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/spirv.inc")
(import "lib/gpu/vp.inc")
(import "lib/text/searching.inc")

;how near two numbers are to be the same, and a matrix that changes nothing
(defq +sk_near 0.0015 +sk_unity ''(1.0 0.0 0.0 0.0  0.0 1.0 0.0 0.0  0.0 0.0 1.0 0.0  0.0 0.0 0.0 1.0)
	;a quarter turn about z, x to y, and moved by 5 6 7
	+sk_model ''(0.0 -1.0 0.0 5.0  1.0 0.0 0.0 6.0  0.0 0.0 1.0 7.0  0.0 0.0 0.0 1.0)
	;a view that is all twice as far off
	+sk_lens ''(1.0 0.0 0.0 0.0  0.0 1.0 0.0 0.0  0.0 0.0 1.0 0.0  0.0 0.0 0.0 2.0))

(defun sk-file (name)
	; (sk-file name) -> path
	(cat "lib/gpu/shaders/" name ".shader"))

(defun sk-near? (a b &optional near)
	; (sk-near? num|(num ...) num|(num ...) [near]) -> :nil | :t
	;fixeds, as many of the one as of the other
	(setd near +sk_near)
	(if (num? a) (setq a (list a)))
	(if (num? b) (setq b (list b)))
	(and (= (length a) (length b)) (every (# (<= (abs (- %0 %1)) near)) a b)))

(defun sk-call (func &rest args)
	; (sk-call func arg ...) -> num | fixed | (fixed ...)
	;a function of (shader-vp-func), its args nums, fixeds and lists of fixeds
	(defq out (apply func (map (# (cond
		((list? %0) (apply (const doubles) (map (const n2d) %0)))
		((num?? %0) %0)
		((n2d %0)))) args)))
	(cond ((double? out) (n2q out)) ((num? out) out) ((map (const n2q) out))))

(defun sk-pixel (name)
	; (sk-pixel name) -> (program native)
	;a pixel shader whose varyings are inputs, so a pixel of it can be asked
	;for with no triangle drawn
	(defq program (shader-from-text (replace-str (shader-text (sk-file name)) "(defvarying " "(definput ")))
	(list program (shader-vp program)))

(defun sk-lit ((program native) vals)
	; (sk-lit (program native) ((name val) ...)) -> (red green blue alpha)
	;what it gives for a pixel, its inputs, its varyings and its textures'
	;pixmaps by their names
	(map (const n2q) (first (shader-vp-pixels native (shader-vp-frame program native vals) 0 0 1 1))))

(defun sk-vertex (name)
	; (sk-vertex name) -> (program native)
	(defq program (shader-load (sk-file name)))
	(list program (shader-vp-vertex program)))

(defun sk-place ((program native) verts vals)
	; (sk-place (program native) ((fixed ...) ...) ((name val) ...)) -> ((x y z w fixed ...) ...)
	;vertices, each the numbers of its attrs, and of its instance's after them:
	;where each is put, and its varyings after that, in the order it has them.
	;A reversed one's depth, 1 near to 0 far, is made -1 to 1 by the native
	;code, w less two of it, and is given here as the shader has it
	(defq out (partition (map (const n2q) (shader-vp-place native (shader-vp-frame program native vals)
		(apply (const floats) (map (const n2f) (apply (const cat) verts))))) (elem-get native +native_vertex_outs)))
	(when (shader-reversed program)
		(each (lambda (vert)
			(bind '(z w) (slice vert 2 4))
			(elem-set vert 2 (/ (- w z) 2.0))) out))
	out)

(defun sk-langs (vname pname)
	; (sk-langs vname pname) -> :nil | :t
	;is there a text of the pair in each language a GPU is given, each end of it
	(defq vertex (shader-load (sk-file vname)) pixel (shader-load (sk-file pname)))
	(every (# (every (const nempty?) (%0 vertex pixel)))
		(list shader-glsl-pair shader-msl-pair shader-spirv-pair)))

(defun sk-same? (name reversed)
	; (sk-same? name reversed) -> :nil | :t
	;are two files the same, form for form, but that the second is (defreversed)
	(defq forms (lambda (file) (map (const str) (shader-read (string-stream (shader-text (sk-file file)))))))
	(eql (str (forms name)) (str (filter (# (nql %0 "(defreversed)")) (forms reversed)))))

(defun sk-picture (w &rest argbs)
	; (sk-picture w argb ...) -> canvas
	;a picture w pixels wide of those colours, row by row, the top row first
	(defq canvas (Canvas w (/ (length argbs) w)))
	(each (# (.-> canvas (:set_color %0) (:plot (% (!) w) (/ (!) w)))) argbs)
	canvas)

(defun sk-pixmap (canvas)
	; (sk-pixmap canvas) -> pixmap
	(getf canvas +canvas_pixmap 0))

(defun sk-numbers (file names scratch)
	; (sk-numbers file ("+name" ...) scratch) -> (num ...)
	;the numbers a shader that imports a file of names has them as, by its own
	;reader of an (enums): scratch is a file of the test's own, gone after
	(save (cat "(import \q" file "\q)\n(defun ask :int (:int i) (cond "
		(apply (const cat) (map (# (cat "((= i " (str (!)) ") " %0 ") ")) names)) "(:t -1)))\n") scratch)
	(defq ask (shader-vp-func (shader-load scratch) 'ask))
	(pii-remove scratch)
	(map! (# (ask (!))) '() 0 (length names)))

(defun sk-argb (canvas x y)
	; (sk-argb canvas x y) -> argb
	;a pixel of a canvas as it is kept, y down
	(defq pixmap (sk-pixmap canvas))
	(get-uint (third (shader-texture pixmap)) (* (+ (* y (getf pixmap +pixmap_width 0)) x) +int_size)))
