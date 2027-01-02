;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, GLSL text back end.
; The text is a fragment shader that GLSL ES 1.00 and GLSL 1.20
; both take, but that of a program with buffers is GLSL 4.30's, and
; the bit operators are of GLSL 1.30 and ES 3.00 on. Each input is a
; uniform of the same name.
; A vertex shader and a pixel shader that go together are a vertex
; shader and a fragment shader of the same two, (shader-glsl-pair).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shader.inc")

(defun glsl-type (type)
	(rest (str type)))

(defun glsl-name (name)
	;its - is _0, as (msl-name)'s
	(if (eql name 'main) "shader_main"
		(apply (const cat) (map (# (case %0 ("-" "_0") ("?" "_1") (:t %0))) (str name)))))

(defun glsl-num (val)
	(if (eql (first (setq val (str val))) "-") (cat "(" val ")") val))

(defun glsl-expr (node)
	(sh-fold node (lambda (node args)
			(bind '(type tag a &optional b) node)
			(case tag
				(:lit (cond
						((eql type :bool) (if a "true" "false"))
						((glsl-num a))))
				(:var (glsl-name a))
				(:tex (glsl-name a))
				(:buf (glsl-name a))
				(:swz (cat (first args) "." (apply (const cat) (map (# (elem-get "xyzw" %0)) a))))
				(:user (cat (glsl-name a) "(" (join args ", ") ")"))
				(:t (cond
						((and (eql a '*) (eql type :vec3) (eql (first (first b)) :mat4))
							;matrices, then a vec3, which is turned by the 3 by 3
							(cat "sh_mul3(" (join (slice args 0 -2) " * ") ", " (last args) ")"))
						((defq i (find a '(+ - * / < <= > >= = /= and or)))
							(if (= (length args) 1)
								(cat "(-" (first args) ")")
								(cat "(" (join args (elem-get
											'(" + " " - " " * " " / " " < " " <= " " > " " >= " " == " " != " " && " " || ") i)) ")")))
						((eql a 'not) (cat "(!" (first args) ")"))
						((eql a 'elem-get) (cat (first args) "[" (second args) "]"))
						((defq i (find a '(logand logior logxor << >>)))
							(cat "(" (join args (elem-get '(" & " " | " " ^ " " << " " >> ") i)) ")"))
						;a picture is a sampler of its name
						((eql a 'texture) (cat "texture2D(" (first args) ", " (second args) ")"))
						;GL draws no sub-frames, the frame is never moved
						((eql a 'jitter) "vec2(0.0)")
						((and (eql a 'mod) (eql type :int)) (cat "((" (first args) " % " (second args) " + " (second args) ") % " (second args) ")"))
						((eql a 'bits-float) (cat "intBitsToFloat(" (first args) ")"))
						((eql a 'unpack-unorm) (cat "unpackUnorm4x8(uint(" (first args) "))"))
						;atan of two is atan2
						((eql a 'atan2) (cat "atan(" (join args ", ") ")"))
						((cat (str a) "(" (join args ", ") ")"))))))))

(defun glsl-decls (program)
	;the inputs as uniforms, the constants, the globals and the functions
	;of a program, onto the lines of whoever calls
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	(each (lambda ((name type &ignore))
			(push lines (cat "uniform " (glsl-type type) " " (glsl-name name) ";"))) inputs)
	(each (lambda ((name))
			(push lines (cat "uniform sampler2D " (glsl-name name) ";"))) (shader-textures program))
	(each (lambda ((name type &ignore))
			(push lines (cat "layout(std430, binding = " (str (!)) ") readonly buffer " (glsl-name name) "_block { "
					(glsl-type type) " " (glsl-name name) "[]; };"))) (shader-buffers program))
	(push lines "")
	(each (lambda ((name type e))
			(push lines (cat "const " (glsl-type type) " " (glsl-name name) " = " (glsl-expr e) ";"))) consts)
	(push lines "")
	(each (lambda ((name type e))
			(push lines (cat (glsl-type type) " " (glsl-name name) ";"))) globals)
	(each (lambda ((name type params block))
			(task-slice)
			(push lines "" (cat (glsl-type type) " " (glsl-name name) "("
					(join (map (# (cat (glsl-type (second %0)) " " (glsl-name (first %0)))) params) ", ") ")") "{")
			(sh-text-block block 1 glsl-type glsl-name glsl-expr)
			(push lines "}")) funcs)
	globals)

(defun glsl-head (program)
	;the lines a program starts with that say which GLSL it is: one with
	;buffers is of 4.30, any other of whatever is there
	(if (empty? (shader-buffers program)) '() '("#version 430 compatibility")))

(defun shader-glsl (program)
	; (shader-glsl program) -> str
	(sh-pixel-only program "GLSL")
	(defq lines (cat (glsl-head program) '("#ifdef GL_ES" "precision highp float;" "#endif" ""))
		globals (glsl-decls program))
	;the globals are set from the inputs, then main is called
	(push lines "" "void main()" "{")
	(each (lambda ((name type e))
			(push lines (cat "\t" (glsl-name name) " = " (glsl-expr e) ";"))) globals)
	(push lines "\tgl_FragColor = shader_main(gl_FragCoord.xy);" "}" "")
	(join lines "\n"))

(defq *glsl_pair_head* '("#ifdef GL_ES" "precision highp float;" "#endif" ""
		"vec3 sh_mul3(mat4 m, vec3 v) { return mat3(m[0].xyz, m[1].xyz, m[2].xyz) * v; }" ""))

(defun shader-glsl-pair (vertex pixel)
	; (shader-glsl-pair vertex pixel) -> (vertex_text fragment_text)
	;a vertex shader and a pixel shader that go together, to draw
	;triangles with, as a vertex shader and a fragment shader of GLSL.
	;
	;The vertex shader has each attr of a vertex as an attribute, and each
	;of its varyings as a varying, of the same names, and its inputs as
	;uniforms. A varying it does not set is 0. Where it puts a vertex is
	;gl_Position as it is, z of -1 to 1 in view is what GL has.
	;
	;The fragment shader has the varyings the pixel shader reads, by name,
	;and its inputs as uniforms. The frag coord is GL's own, y up. A pixel
	;whose alpha is under 1 in 255 is not drawn. The color leaves with its
	;alpha multiplied in, for a target that is blended that way.
	;
	;An input the two both have, of the one name, is the one uniform, as
	;GL links them, and both are given the same precision so that it can.
	(shader-pair vertex pixel)
	(defq lines (cat *glsl_pair_head*) varyings (shader-varyings vertex))
	(each (lambda ((name type))
			(push lines (cat "attribute " (glsl-type type) " " (glsl-name name) ";"))) (shader-attrs vertex))
	(each (lambda ((name type))
			(push lines (cat "varying " (glsl-type type) " " (glsl-name name) ";"))) varyings)
	(push lines "")
	(defq globals (glsl-decls vertex))
	(push lines "" "void main()" "{")
	(each (lambda ((name type))
			(push lines (cat "\t" (glsl-name name) " = " (glsl-type type) "(0.0);"))) varyings)
	(each (lambda ((name type e))
			(push lines (cat "\t" (glsl-name name) " = " (glsl-expr e) ";"))) globals)
	(push lines "\tgl_Position = shader_main();" "}" "")
	(defq vertex_text (join lines "\n") lines (cat (glsl-head pixel) *glsl_pair_head*))
	(each (lambda ((name type))
			(push lines (cat "varying " (glsl-type type) " " (glsl-name name) ";"))) (shader-varyings pixel))
	(push lines "")
	(setq globals (glsl-decls pixel))
	(push lines "" "void main()" "{")
	(each (lambda ((name type e))
			(push lines (cat "\t" (glsl-name name) " = " (glsl-expr e) ";"))) globals)
	(push lines "\tvec4 c = clamp(shader_main(gl_FragCoord.xy), 0.0, 1.0);"
		"\tif (c.a < 0.003921568627) discard;"
		"\tgl_FragColor = vec4(c.rgb * c.a, c.a);" "}" "")
	(list vertex_text (join lines "\n")))
