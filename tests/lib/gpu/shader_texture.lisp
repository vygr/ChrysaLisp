(report-header "GPU: shader language, a texture, the color of a picture at a place")

(import "lib/consts/numbers.inc")

(import "gui/lisp.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/spirv.inc")
(import "lib/gpu/vp.inc")

;the most of a channel, the width of the texture, and how often it repeats
(defq +channel_most (n2d 255) +tex_width (n2d 16) +tex_repeat (n2d 1.5))

(defq tx_lf "\n")

(defun tx-src (&rest lines)
	;a program from the lines of its source
	(shader-compile (shader-read (string-stream (join lines tx_lf)))))

;a picture of 8 by 4, no two pixels the same, every one of them solid
(defun tx-color (i)
	(+ 0xff000000 (* i 0x060504) (<< (logand i 3) 8)))

(defq tx_canvas (Canvas 8 4))
(each! (lambda () (.-> tx_canvas (:set_color (tx-color (!))) (:plot (% (!) 8) (/ (!) 8)))) '() 0 32)
(defq tx_pixmap (getf tx_canvas +canvas_pixmap 0)
	tx_prog (tx-src "(definput :vec2 resolution)" "(definput :float turn 1.5)" "(deftexture pic)"
		"(defun main :vec4 (:vec2 frag)"
		"	(defq uv (/ frag resolution))"
		"	(texture pic (- (* uv turn) (vec2 0.25 0.0))))")
	tx_vals (list (list 'resolution '(16.0 8.0)) (list 'pic tx_pixmap)))

;the language
(assert-list-eq "a pixel shader says what textures it has, in order, and one with none has none, they are known from the head of a file alone" '(((pic) (more)) () ((pic))) (list
	(shader-textures (tx-src "(deftexture pic)" "(deftexture more)"
			"(defun main :vec4 (:vec2 frag) (+ (texture pic frag) (texture more frag)))"))
	(shader-textures (tx-src "(defun main :vec4 (:vec2 frag) (vec4 1.0))"))
	(shader-textures (shader-compile (shader-read (string-stream
					"(deftexture pic) (defun main :vec4 (:vec2 frag) (texture pic frag))")) :t))))
(assert-error "a texture is read at a vec2" (tx-src "(deftexture pic)" "(defun main :vec4 (:vec2 frag) (texture pic 1.0))") {Shader, wrong types !})
(assert-error "what is read is a texture" (tx-src "(defun main :vec4 (:vec2 frag) (texture frag frag))") {Shader, wrong types !})
(assert-error "a texture is no value for a local" (tx-src "(deftexture pic)" "(defun main :vec4 (:vec2 frag) (defq a pic) (vec4 1.0))") {Shader, a texture is only for (texture name uv) !})
(assert-error "a vertex shader has none" (tx-src "(deftexture pic)" "(defun main :vec4 () (vec4 1.0))") {Shader, only a pixel shader has textures !})

;native code shades a tile. Each pixel is the one pixel of the picture its
;place is in, every place is a sum of halves and quarters, so which it is
;is known to the bit. Its color is each byte over 255, the nearest 32 bit
;float to that, as a GPU has it
(defun tx-byte (c)
	(sh-float-to-double (sh-double-to-float (/ (n2d (logand c 0xff)) +channel_most))))
(defun tx-want (x y)
	;the place, uv by 1.5 less a quarter across, gone round, of 8 by 4
	(defq u (frac (- (* (/ (+ (n2d x) +double_1/2) +tex_width) +tex_repeat) +double_1/4))
		v (frac (* (/ (+ (n2d y) +double_1/2) +double_8) +tex_repeat))
		c (tx-color (+ (n2i (floor (* u +double_8))) (* 8 (n2i (floor (* v +double_4)))))))
	(doubles (tx-byte (>> c 16)) (tx-byte (>> c 8)) (tx-byte c) (tx-byte (>> c 24))))
(defq tx_native (shader-vp tx_prog)
	tx_got (shader-vp-pixels tx_native (shader-vp-frame tx_prog tx_native tx_vals) 0 0 16 8))
(assert-eq "each pixel is the one of the picture its place is in, to the bit"
	(str (map! (# (tx-want (% (!) 16) (/ (!) 16))) '() 0 128)) (str tx_got))
(assert-eq "a texture that is not given is no picture, and is nothing"
	"(0.0d 0.0d 0.0d 0.0d)" (str (first (shader-vp-pixels tx_native
				(shader-vp-frame tx_prog tx_native (list (list 'resolution '(16.0 8.0)))) 0 0 1 1))))

;triangles: a quad with the picture on it, by the pair as native code
(defq tx_vert (tx-src "(defattr :vec3 position)" "(defattr :vec2 coord)" "(defvarying :vec2 uv)"
		"(defun main :vec4 () (setq uv coord) (vec4 position 1.0))")
	tx_pix (tx-src "(deftexture pic)" "(defvarying :vec2 uv)"
		"(defun main :vec4 (:vec2 frag) (texture pic uv))")
	tx_verts (apply (const floats) (map (const n2f) '(
				-0.75 -0.75 0.0 0.0 1.0   0.75 -0.75 0.0 1.0 1.0   0.75 0.75 0.0 1.0 0.0
				-0.75 -0.75 0.0 0.0 1.0   0.75 0.75 0.0 1.0 0.0   -0.75 0.75 0.0 0.0 0.0)))
	tx_tris (nums 0 1 2 3 4 5) tx_soft (Canvas 32 32))
(shader-vp-draw-tris (shader-vp-pipeline tx_vert tx_pix) tx_verts tx_tris (getf tx_soft +canvas_pixmap 0)
	(shader-vp-depth 32 32) :nil (list (list 'pic tx_pixmap)) :t)
(defq tx_want (third (shader-texture (getf tx_soft +canvas_pixmap 0))))
;a pixel of the quad, x and y of 4 to 27, is the picture's at (x - 3.5) / 3
;across and (y - 3.5) / 6 down, never nearer than a sixth to the edge of a
;pixel of the picture, and a byte of it is the byte
(assert-true "each pixel of the quad is the one of the picture it is over"
	(not (some! (lambda () (defq x (% (!) 32) y (/ (!) 32))
				(/= (get-uint tx_want (* (!) 4))
					(if (and (<= 4 x 27) (<= 4 y 27))
						(tx-color (+ (/ (- (* 2 x) 7) 6) (* 8 (/ (- (* 2 y) 7) 12)))) 0))) '() :nil 0 1024)))

;the text of the other back ends
(defq tx_glsl (shader-glsl tx_prog) tx_msl (shader-msl tx_prog)
	tx_pair (shader-msl-pair tx_vert tx_pix))
(assert-list-eq "GLSL: a sampler, and a read of it, MSL: a texture and a sampler are members, and it is sampled, MSL: they come to the fragment function at number 0, and are handed to the shader, MSL: the vertex function has none" '(:t :t :t :t) (list
	(and (found? tx_glsl "uniform sampler2D pic;") (found? tx_glsl "texture2D(pic, ") :t)
	(and (found? tx_msl "texture2d<float> pic_;") (found? tx_msl "sampler pic_s;") (found? tx_msl "pic_.sample(pic_s, ") :t)
	(and (found? (second tx_pair) "texture2d<float> tex_0 [[texture(0)]], sampler smp_0 [[sampler(0)]]")
		(found? (second tx_pair) "s.pic_ = tex_0;") (found? (second tx_pair) "s.pic_s = smp_0;") :t)
	(not (found? (first tx_pair) "texture2d"))))

;SPIR-V, the words of the module
(defun tx-insts (module)
	;the instructions, each (opcode operand ...)
	(defq words (map! (# (logand (code module 4 (* (!) 4)) 0xffffffff)) '() 0 (/ (length module) 4))
		insts (list) i 5)
	(while (< i (length words))
		(defq len (max 1 (>> (elem-get words i) 16)))
		(push insts (cat (list (logand (elem-get words i) 0xffff)) (slice words (inc i) (min (length words) (+ i len)))))
		(setq i (+ i len)))
	insts)

(defun tx-has (insts op)
	;the instructions of that opcode
	(filter (# (= (first %0) op)) insts))

(defq tx_spv (tx-insts (second (shader-spirv-pair tx_vert tx_pix)))
	tx_image (first (tx-has tx_spv 25)) tx_sampled (first (tx-has tx_spv 27)))
(assert-list-eq "SPIR-V: a 2D image of floats, that is sampled, SPIR-V: and the type of it read with a place" '(:t :t) (list
	(and tx_image (eql (str (slice tx_image 3 -1)) "(1 0 0 0 1 0)") :t)
	(and tx_sampled (= (third tx_sampled) (second tx_image)) :t)))
(defq tx_var (some (# (and (= (length %0) 4) (= (elem-get %0 3) 0) (third %0))) (tx-has tx_spv 59)))
(assert-list-eq "SPIR-V: a variable of it, a constant of the module, SPIR-V: at set 2, binding 0, where SDL's GPU interface looks, SPIR-V: it is read the once, at a place, SPIR-V: the vertex module has none" '(:t :t 1 :t) (list
	(if tx_var :t)
	(and (some (# (eql (str (rest %0)) (str (list tx_var 34 2)))) (tx-has tx_spv 71))
		(some (# (eql (str (rest %0)) (str (list tx_var 33 0)))) (tx-has tx_spv 71)) :t)
	(length (tx-has tx_spv 87))
	(empty? (tx-has (tx-insts (first (shader-spirv-pair tx_vert tx_pix))) 25))))

;a picture read filtered, (deftexture name :mip): the GPU blends it from
;its copies each half the size, the nodes with no GPU the four pixels round
;a place, all four bytes in one register, each weighed of 256
(assert-list-eq "a texture read filtered is a bit of the mask, by where it is, none read filtered, no bits, known from the head of a file alone, the textures are as they were" '(2 0 1 ((pic))) (list
	(shader-texture-mips (tx-src "(deftexture pic)" "(deftexture more :mip)"
		"(defun main :vec4 (:vec2 frag) (+ (texture pic frag) (texture more frag)))"))
	(shader-texture-mips tx_prog)
	(shader-texture-mips (shader-compile (shader-read (string-stream
		"(deftexture pic :mip) (defun main :vec4 (:vec2 frag) (texture pic frag))")) :t))
	(shader-textures (tx-src "(deftexture pic :mip)" "(defun main :vec4 (:vec2 frag) (texture pic frag))"))))
(assert-error "only :mip after the name" (tx-src "(deftexture pic :blur)" "(defun main :vec4 (:vec2 frag) (texture pic frag))") {Shader, wrong number of args !})
(assert-error "no more textures than the host binds to a pair"
	(apply (const tx-src) (cat (map! (# (cat "(deftexture t" (str (!)) ")")) '() 0 (inc +shader_textures_most))
		(list "(defun main :vec4 (:vec2 frag) (vec4 1.0))"))) {Shader, too many textures !})

;a picture of 2 by 2, its left column black and its right white, read at a
;place across: half way between the two pixels' middles, at one's middle,
;and at the left edge, which is half way round to the right column
(defq tx_two (Canvas 2 2))
(.-> tx_two (:set_color 0xff000000) (:plot 0 0) (:plot 0 1) (:set_color 0xffffffff) (:plot 1 0) (:plot 1 1))
(defun tx-at (prog u)
	; (tx-at prog u) -> doubles
	;the color the program reads at u across, a third of the way down
	(defq native (shader-vp prog))
	(first (shader-vp-pixels native (shader-vp-frame prog native
		(list (list 'at (list u 0.33)) (list 'pic (getf tx_two +canvas_pixmap 0)))) 0 0 1 1)))
(defq tx_filtered (tx-src "(definput :vec2 at)" "(deftexture pic :mip)" "(defun main :vec4 (:vec2 frag) (texture pic at))")
	tx_nearest (tx-src "(definput :vec2 at)" "(deftexture pic)" "(defun main :vec4 (:vec2 frag) (texture pic at))")
	tx_grey (tx-byte 127) tx_black (tx-byte 0) tx_white (tx-byte 255))
(assert-list-eq "filtered, half way between black and white is grey, its alpha all there, at the middle of a pixel, that pixel, at the edge it goes round, half the right column, read the one pixel, half way is the pixel it is in" (list (str (doubles tx_grey tx_grey tx_grey tx_white)) (str (doubles tx_black tx_black tx_black tx_white)) (str (doubles tx_grey tx_grey tx_grey tx_white)) (str (doubles tx_white tx_white tx_white tx_white))) (list
	(str (tx-at tx_filtered 0.5))
	(str (tx-at tx_filtered 0.25))
	(str (tx-at tx_filtered 0.0))
	(str (tx-at tx_nearest 0.5))))
(assert-true "MSL and SPIR-V read it as any texture, the GPU's sampler does the rest"
	(and (found? (shader-msl tx_filtered) "pic_.sample(pic_s, ")
		(= 1 (length (tx-has (tx-insts (second (shader-spirv-pair tx_vert (tx-src "(deftexture pic :mip)" "(defvarying :vec2 uv)"
			"(defun main :vec4 (:vec2 frag) (texture pic uv))")))) 87)))))
