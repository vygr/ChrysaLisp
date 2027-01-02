;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, Metal Shading Language text back end.
; The text is a fragment shader for Metal. The inputs are one
; uniform buffer, at [[buffer(0)]], laid out as the inputs block.
; A vertex shader and a pixel shader that go together are a vertex
; function and a fragment function, (shader-msl-pair). A kernel is
; a kernel function, (shader-msl-kernel), its buffers after the
; inputs, those it reads then those it writes, as SDL binds them.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shader.inc")

;MSL has no globals that can be set, and a function can not see the
;uniforms of the entry point. So the shader is a struct, the inputs,
;constants and globals are its members, and the functions its methods.

(defun msl-type (type)
	(case type
		(:vec2 "float2") (:vec3 "float3") (:vec4 "float4") (:mat4 "float4x4")
		(:t (rest (str type)))))

(defun msl-name (name)
	;a name is given a trailing _ so it can not be a word of MSL, half say.
	;Its - is _0, not _, and its ? is _1, so a function shadow-at and a local shadow_at
	;are two names there as well
	(if (eql name 'main) "shader_main"
		(cat (apply (const cat) (map (# (case %0 ("-" "_0") ("?" "_1") (:t %0))) (str name))) "_")))

(defun msl-num (val)
	(if (eql (first (setq val (str val))) "-") (cat "(" val ")") val))

(defun msl-four (nodes args)
	; (msl-four nodes args) -> :nil | str
	;four floats of a buffer that are next to one another, as shaders write a vec4 of them, had by the one read: the
	;compiler of Metal makes four of them, and where a buffer is read for most of the time that is a twentieth or more
	(and (= (length args) 4) (every (# (and (eql (second %0) :op) (eql (third %0) 'elem-get) (eql (first %0) :float))) nodes)
		;the first is a buffer, and where in it in brackets
		(defq one (first args) from (find "[" one) buffer (slice one 0 from) at (slice one (inc from) -2))
		(every (# (eql %0 (if (= (!) 0) (cat buffer "[" at "]") (cat buffer "[(" at " + " (str (!)) ")]")))) args)
		(cat "float4(*(device const packed_float4 *)(" buffer " + " at "))")))

(defun msl-expr (node)
	(sh-fold node (lambda (node args)
			(bind '(type tag a &optional b) node)
			(case tag
				(:lit (cond
						((eql type :bool) (if a "true" "false"))
						((msl-num a))))
				(:var (msl-name a))
				(:tex (msl-name a))
				(:buf (msl-name a))
				(:swz (cat (first args) "." (apply (const cat) (map (# (elem-get "xyzw" %0)) a))))
				(:user (cat (msl-name a) "(" (join args ", ") ")"))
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
						;a picture is two members, the texture and how it is read
						((eql a 'texture) (cat (first args) ".sample(" (first args) "s, " (second args) ")"))
						((eql a 'jitter) "sh_jitter")
						((and (eql a 'mod) (eql type :int)) (cat "((" (first args) " % " (second args) " + " (second args) ") % " (second args) ")"))
						((eql a 'bits-float) (cat "as_type<float>(" (first args) ")"))
						((eql a 'unpack-unorm) (cat "unpack_unorm4x8_to_float(uint(" (first args) "))"))
						((and (eql a 'vec4) (msl-four b args)))
						((find a '(vec2 vec3 vec4)) (cat (msl-type type) "(" (join args ", ") ")"))
						((find a '(min max mod clamp mix))
							;a float that goes with a vector is made a vector
							(cat (if (eql a 'mod) "sh_mod" (str a)) "(" (join (map (# (if (and (shader-dim type)
													(eql (first %1) :float)) (cat (msl-type type) "(" %0 ")") %0)) args b) ", ") ")"))
						((cat (str a) "(" (join args ", ") ")"))))))))

(defun msl-inputs (program lines)
	;the inputs block, packed types and pad words give the std140 offsets.
	;A matrix is on a 16 byte boundary as it is, and is its columns
	(defq offset 0 pads 0)
	(push lines "struct Inputs" "{")
	;the layout but for its first, the size of the block
	(each! (lambda ((name type at))
			(while (< offset at)
				(push lines (cat "\tfloat pad_" (str (++ pads)) ";"))
				(setq offset (+ offset 4)))
			(push lines (cat "\t" (if (shader-dim type) (cat "packed_" (msl-type type)) (msl-type type))
					" " (msl-name name) ";"))
			(setq offset (+ offset (* (shader-size type) 4)))) (list (shader-layout program)) 1)
	;a kernel's range is two ints after the inputs, on a 4 byte boundary
	(when (eql (shader-stage program) :kernel)
		(while (< offset (sh-range-at program))
			(push lines (cat "\tfloat pad_" (str (++ pads)) ";"))
			(setq offset (+ offset 4)))
		(push lines "\tint range_from;" "\tint range_to;"))
	;a block with nothing in it is still a block
	(and (empty? (elem-get program +program_inputs)) (nql (shader-stage program) :kernel) (push lines "\tfloat pad_0;"))
	(push lines "};" ""))

(defun msl-struct (program lines)
	;the shader as a struct. The inputs, the globals, the attrs and the
	;varyings are members, the constants are members with a value, and the
	;functions are methods
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	(push lines "struct Shader" "{" "\tfloat2 sh_jitter;")
	(each (lambda ((name type &ignore))
			(push lines (cat "\t" (msl-type type) " " (msl-name name) ";")))
		(cat inputs globals (shader-attrs program) (shader-varyings program)))
	(each (lambda ((name))
			(push lines (cat "\ttexture2d<float> " (msl-name name) ";") (cat "\tsampler " (msl-name name) "s;")))
		(shader-textures program))
	(each (lambda ((name type access))
			(push lines (cat "\tdevice " (if (eql access :read) "const " "") (msl-type type) " *" (msl-name name) ";")))
		(shader-buffers program))
	(each (lambda ((name type e))
			(push lines (cat "\t" (msl-type type) " " (msl-name name) " = " (msl-expr e) ";"))) consts)
	(each (lambda ((name type params block))
			(task-slice)
			(push lines "" (cat "\t" (msl-type type) " " (msl-name name) "("
					(join (map (# (cat (msl-type (second %0)) " " (msl-name (first %0)))) params) ", ") ")") "\t{")
			(sh-text-block block 2 msl-type msl-name msl-expr)
			(push lines "\t}")) funcs)
	;the globals are set from the inputs, then main is called
	(push lines "" "\tvoid shader_init()" "\t{")
	(each (lambda ((name type e))
			(push lines (cat "\t\t" (msl-name name) " = " (msl-expr e) ";"))) globals)
	(push lines "\t}" "};" ""))

(defun msl-set-inputs (program lines)
	;the members that are inputs, from the block, and the jitter, none
	;but where the target says, (jitter)
	(push lines "\ts.sh_jitter = float2(0.0);")
	(each (lambda ((name type &ignore))
			(push lines (cat "\ts." (msl-name name) " = " (if (shader-dim type)
						(cat (msl-type type) "(inputs." (msl-name name) ")")
						(cat "inputs." (msl-name name))) ";"))) (elem-get program +program_inputs)))

(defun msl-texture-params (program)
	;the textures of a pixel shader as they come to its fragment function,
	;each a texture and a sampler at the same number, -> text to go after
	;the other parameters
	(apply (const cat) (cat (list "") (map (lambda ((name))
					(cat ", texture2d<float> tex_" (str (!)) " [[texture(" (str (!)) ")]], sampler smp_" (str (!))
						" [[sampler(" (str (!)) ")]]")) (shader-textures program)))))

(defun msl-set-textures (program lines)
	;the members that are textures, from the parameters
	(each (lambda ((name))
			(push lines (cat "\ts." (msl-name name) " = tex_" (str (!)) ";")
				(cat "\ts." (msl-name name) "s = smp_" (str (!)) ";"))) (shader-textures program)))

(defun msl-buffer-params (program from)
	;the buffers of a kernel or a pixel shader as they come to its
	;function, from that number on, -> text to go after the other parameters
	(apply (const cat) (cat (list "") (map (lambda ((name type access))
					(cat ", device " (if (eql access :read) "const " "") (msl-type type) " *buf_" (str (!))
						" [[buffer(" (str (+ (!) from)) ")]]")) (sh-buffer-order program)))))

(defun msl-set-buffers (program lines)
	;the members that are buffers, from the parameters
	(each (lambda ((name &ignore)) (push lines (cat "\ts." (msl-name name) " = buf_" (str (!)) ";")))
		(sh-buffer-order program)))

(defq *msl_head* '("#include <metal_stdlib>" "using namespace metal;" ""
		"template<typename T, typename U> static inline T sh_mod(T x, U y) { return x - y * floor(x / y); }" "")
	;a pair has matrices, a matrix times a vec3 is by its 3 by 3
	*msl_pair_head* (cat *msl_head* '(
			"static inline float3 sh_mul3(float4x4 m, float3 v) { return float3x3(m[0].xyz, m[1].xyz, m[2].xyz) * v; }" "")))

(defun shader-msl (program)
	; (shader-msl program) -> str
	;the entry point is fragment_main
	(sh-pixel-only program "MSL")
	(defq lines (cat *msl_head*))
	(msl-inputs program lines)
	(msl-struct program lines)
	(push lines
		"struct VertexOut" "{" "\tfloat4 position [[position]];" "\tfloat2 frag;" "};" ""
		(cat "fragment float4 fragment_main(VertexOut in [[stage_in]], constant Inputs &inputs [[buffer(0)]]"
			(msl-texture-params program) (msl-buffer-params program 1) ")")
		"{" "\tShader s;")
	(msl-set-inputs program lines)
	(msl-set-textures program lines)
	(msl-set-buffers program lines)
	(push lines "\ts.shader_init();" "\treturn s.shader_main(in.frag);" "}" "")
	(join lines "\n"))

(defun shader-msl-kernel (program)
	; (shader-msl-kernel program) -> str
	;the entry point is kernel_main, a thread for each index of the range
	;of the block, from the first, those past its end do nothing
	(unless (eql (shader-stage program) :kernel) (sh-err "not a kernel" 'main))
	(defq lines (cat *msl_head*))
	(msl-inputs program lines)
	(msl-struct program lines)
	(push lines (cat "kernel void kernel_main(constant Inputs &inputs [[buffer(0)]]"
			(msl-buffer-params program 1) ", uint gid [[thread_position_in_grid]])")
		"{" "\tint i = inputs.range_from + int(gid);" "\tif (i >= inputs.range_to) return;" "\tShader s;")
	(msl-set-inputs program lines)
	(msl-set-buffers program lines)
	(push lines "\ts.shader_init();" "\ts.shader_main(i);" "}" "")
	(join lines "\n"))

;a product, on a GPU that has Metal's matrices of 8 by 8, Apple's own: the 32 threads that go together are a block, that has
;what (left) and (right) give of so many k at a time in the memory it shares, each number worked out the once for all that
;are multiplied by it. Each thread has a row and a part of a line to get. More k at a time, or more rows, and there are no
;registers for it
(defq +msl_product_threads 32 +msl_product_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	const int SOME = 32, upto = min(COUNT, UPTO);"
	"	threadgroup float left[LINES * SOME];"
	"	threadgroup float right[ROWS * SOME];"
	"	simdgroup_matrix<float, 8, 8> sums[ROWS / 8];"
	"	for (int j = 0; j < ROWS / 8; j++) sums[j] = make_filled_simdgroup_matrix<float, 8, 8>(0.0f);"
	"	for (int k = 0; k < upto; k += SOME)"
	"	{"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		for (int n = li; n < LINES * (SOME / 4); n += THREADS)"
	"			*(threadgroup float4 *)(left + n * 4) = s.left_(block, n / (SOME / 4), k + n % (SOME / 4) * 4);"
	"		for (int n = 0; n < SOME; n += 4) *(threadgroup float4 *)(right + li * SOME + n) = s.right_(block, li, k + n);"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		for (int n = 0; n < SOME; n += 8)"
	"		{"
	"			simdgroup_matrix<float, 8, 8> a, b;"
	"			simdgroup_load(a, left + n, SOME);"
	"			for (int j = 0; j < ROWS / 8; j++)"
	"			{"
	"				simdgroup_load(b, right + j * 8 * SOME + n, SOME, ulong2(0), true);"
	"				simdgroup_multiply_accumulate(sums[j], a, b, sums[j]);"
	"			}"
	"		}"
	"	}"
	"	threadgroup_barrier(mem_flags::mem_threadgroup);"
	"	for (int j = 0; j < ROWS / 8; j++) simdgroup_store(sums[j], left + j * 8, ROWS);"
	"	threadgroup_barrier(mem_flags::mem_threadgroup);"
	"	for (int n = li; n < LINES * ROWS; n += THREADS)"
	"	{"
	"		int at = s.place_(block, n / ROWS, n % ROWS);"
	"		if (at >= 0) s.BUFFER[at] = left[n] + START;"
	"	}"
	"}" ""))

;and one by a matrix of bytes, the 32 threads that go together a block: each has 16 of the 64 bytes of a row to get at a
;time, by the one read, the lines are had from where they are, and all of them multiply. What is asked of the source is asked
;before anything is written, so that the compiler sees what of it is the same and has it the once
(defq +msl_bytes_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	threadgroup float right[ROWS * RUN];"
	"	simdgroup_matrix<float, 8, 8> sums = make_filled_simdgroup_matrix<float, 8, 8>(0.0f);"
	"	int row = li >> 2, part = (li & 3) * (RUN / 16), lines = s.left_(block, 0), apart = s.left_(block, 1) - lines, bytes = s.right_(block, row);"
	"	float much[COUNT / RUN], lean[COUNT / RUN];"
	"	for (int g = 0; g < COUNT / RUN; g++) { much[g] = s.scale_(block, row, g) * 255.0f; lean[g] = s.bias_(block, row, g); }"
	"	for (int k = 0; k < COUNT; k += RUN)"
	"	{"
	"		int4 some = int4(*(device const packed_int4 *)(s.BYTES + bytes + k / 4 + part));"
	"		for (int n = 0; n < 4; n++)"
	"			*(threadgroup float4 *)(right + row * RUN + part * 4 + n * 4) = unpack_unorm4x8_to_float(uint(some[n])) * much[k / RUN] + lean[k / RUN];"
	"		simdgroup_barrier(mem_flags::mem_threadgroup);"
	"		for (int n = 0; n < RUN; n += 8)"
	"		{"
	"			simdgroup_matrix<float, 8, 8> a, b;"
	"			simdgroup_load(a, right + n, RUN);"
	"			simdgroup_load(b, s.FLOATS + lines + k + n, apart, ulong2(0), true);"
	"			simdgroup_multiply_accumulate(sums, a, b, sums);"
	"		}"
	"		simdgroup_barrier(mem_flags::mem_threadgroup);"
	"	}"
	"	simdgroup_store(sums, right, LINES);"
	"	simdgroup_barrier(mem_flags::mem_threadgroup);"
	"	for (uint n = li; n < LINES * ROWS; n += THREADS)"
	"	{"
	"		int at = s.place_(block, n % LINES, n / LINES);"
	"		if (at >= 0) s.BUFFER[at] = right[n];"
	"	}"
	"}" ""))

;and of many lines: four times 32 threads, that have the bytes of +product_rows rows in the memory they share, each worked
;out the once, and each 32 of them 16 of the lines by all of those. With more lines or rows to each there are no registers
;for it, and it is five times as slow
(defq +msl_many_threads 128 +msl_many_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	threadgroup float right[ROWS * RUN];"
	"	threadgroup float answers[LINES * ROWS];"
	"	simdgroup_matrix<float, 8, 8> sums[2][ROWS / 8];"
	"	for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) sums[i][j] = make_filled_simdgroup_matrix<float, 8, 8>(0.0f);"
	"	int row = li >> 2, part = (li & 3) * (RUN / 16), first = s.left_(block, 0), apart = s.left_(block, 1) - first, bytes = s.right_(block, row);"
	"	int lines = first + int(sg) * 16 * apart;"
	"	bool any = int(sg) * 16 < THERE;"
	"	for (int k = 0; k < COUNT; k += RUN)"
	"	{"
	"		float much = s.scale_(block, row, k / RUN) * 255.0f, lean = s.bias_(block, row, k / RUN);"
	"		int4 some = int4(*(device const packed_int4 *)(s.BYTES + bytes + k / 4 + part));"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		for (int n = 0; n < 4; n++)"
	"			*(threadgroup float4 *)(right + row * RUN + part * 4 + n * 4) = unpack_unorm4x8_to_float(uint(some[n])) * much + lean;"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		if (any) for (int n = 0; n < RUN; n += 8)"
	"		{"
	"			simdgroup_matrix<float, 8, 8> a[2], b[ROWS / 8];"
	"			for (int i = 0; i < 2; i++) simdgroup_load(a[i], s.FLOATS + lines + i * 8 * apart + k + n, apart);"
	"			for (int j = 0; j < ROWS / 8; j++) simdgroup_load(b[j], right + j * 8 * RUN + n, RUN, ulong2(0), true);"
	"			for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) simdgroup_multiply_accumulate(sums[i][j], a[i], b[j], sums[i][j]);"
	"		}"
	"	}"
	"	for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) simdgroup_store(sums[i][j], answers + (int(sg) * 16 + i * 8) * ROWS + j * 8, ROWS);"
	"	threadgroup_barrier(mem_flags::mem_threadgroup);"
	"	for (uint n = li; n < LINES * ROWS; n += THREADS)"
	"	{"
	"		int at = s.place_(block, n / ROWS, n % ROWS);"
	"		if (at >= 0) s.BUFFER[at] = answers[n];"
	"	}"
	"}" ""))

(defun msl-product-threads (program)
	;how many threads a block of a product is
	(if (= (third (shader-product program)) +product_many) +msl_many_threads +msl_product_threads))

(defun shader-msl-product (program)
	; (shader-msl-product program) -> str
	;a kernel that is a product, (defproduct), as Apple's GPUs are quickest at it. The entry point is kernel_main, a group of
	;(msl-product-threads) for each block
	(unless (shader-product program) (sh-err "not a product" 'main))
	(bind '(count buffer block_lines block_rows &optional lines_in bytes_in) (shader-product program))
	(defq lines (cat *msl_head*))
	(msl-inputs program lines)
	(msl-struct program lines)
	(each (# (push lines (cat "#define " (first %0) " " (str (second %0)))))
		(list (list "LINES" block_lines) (list "ROWS" block_rows) (list "THREADS" (msl-product-threads program)) (list "RUN" +product_run) (list "COUNT" count)
			(list "FLOATS" (if lines_in (msl-name lines_in) "")) (list "BYTES" (if bytes_in (msl-name bytes_in) ""))
			(list "BUFFER" (msl-name buffer)) (list "WANTED" (if (some (# (eql (first %0) 'wanted)) (shader-funcs program)) "s.wanted_(block)" "true"))
			(list "THERE" (if (some (# (eql (first %0) 'lines)) (shader-funcs program)) "s.lines_(block)" "LINES"))
			(list "START" (if (some (# (eql (first %0) 'start)) (shader-funcs program)) "s.start_(block, n / ROWS, n % ROWS)" "0.0f"))
			(list "UPTO" (if (some (# (eql (first %0) 'upto)) (shader-funcs program)) "s.upto_(block)" "COUNT"))))
	(push lines (cat "kernel void kernel_main(constant Inputs &inputs [[buffer(0)]]" (msl-buffer-params program 1)
			", uint3 tg [[threadgroup_position_in_grid]], uint li [[thread_index_in_threadgroup]], uint sg [[simdgroup_index_in_threadgroup]])"))
	(push lines "{" "	Shader s;")
	(msl-set-inputs program lines)
	(msl-set-buffers program lines)
	(push lines "	s.shader_init();")
	(each! (# (push lines %0)) (list (cond ((= block_lines +product_many) +msl_many_body) (bytes_in +msl_bytes_body) (+msl_product_body))) 1)
	(join lines "\n"))

(defun shader-msl-pair (vertex pixel &optional flat)
	; (shader-msl-pair vertex pixel [flat]) -> (vertex_text fragment_text)
	;a vertex shader and a pixel shader that go together, to draw
	;triangles with. The entry points are vertex_main and fragment_main.
	;A pixel that is clear is thrown away, so it is not in the depth
	;buffer; of a flat pair, which has none, it is drawn, clear.
	;
	;The vertex function takes the attrs of a vertex as [[attribute(n)]],
	;in the order the shader has them, and its inputs at [[buffer(0)]].
	;What it hands on is each of its varyings, [[user(locn n)]]. Where it
	;puts a vertex has z of -1 to 1 in view, a GPU of this kind has 0 to
	;1, so z is moved as it leaves.
	;
	;The fragment function takes the varyings the pixel shader reads, by
	;the place each has in the vertex shader's list, its inputs at
	;[[buffer(0)]], and the size of the target at [[buffer(1)]], from
	;which, and where the pixel is, comes the frag coord, y up, and after
	;it the jitter of the frame, (jitter). A pixel
	;whose alpha is under 1 in 255 is not drawn. The color leaves with its
	;alpha multiplied in, for a target that is blended that way.
	(shader-pair vertex pixel)
	(defq lines (cat *msl_pair_head*) varyings (shader-varyings vertex))
	(msl-inputs vertex lines)
	(msl-struct vertex lines)
	(push lines "struct VertexIn" "{")
	(each (lambda ((name type))
			(push lines (cat "\t" (msl-type type) " " (msl-name name) " [[attribute(" (str (!)) ")]];")))
		(shader-attrs vertex))
	(push lines "};" "" "struct VertexOut" "{" "\tfloat4 position [[position]];")
	(each (lambda ((name type))
			(push lines (cat "\t" (msl-type type) " " (msl-name name) " [[user(locn" (str (!)) ")]];")))
		varyings)
	(push lines "};" ""
		"vertex VertexOut vertex_main(VertexIn in [[stage_in]], constant Inputs &inputs [[buffer(0)]])"
		"{" "\tShader s;")
	(msl-set-inputs vertex lines)
	(each (lambda ((name type))
			(push lines (cat "\ts." (msl-name name) " = in." (msl-name name) ";"))) (shader-attrs vertex))
	(each (lambda ((name type))
			(push lines (cat "\ts." (msl-name name) " = " (msl-type type) "(0.0);"))) varyings)
	;its depth -1 to 1 made 0 to 1, or as it is if it is reversed,
	;(shader-reversed)
	(push lines "\ts.shader_init();" "\tfloat4 p = s.shader_main();" "\tVertexOut out;"
		(if (shader-reversed vertex) "\tout.position = p;"
			"\tout.position = float4(p.x, p.y, (p.z + p.w) * 0.5, p.w);"))
	(each (lambda ((name type))
			(push lines (cat "\tout." (msl-name name) " = s." (msl-name name) ";"))) varyings)
	(push lines "\treturn out;" "}" "")
	(defq vertex_text (join lines "\n") lines (cat *msl_pair_head*))
	(msl-inputs pixel lines)
	(msl-struct pixel lines)
	(push lines "struct FragmentIn" "{" "\tfloat4 position [[position]];")
	(each (lambda ((name type))
			(push lines (cat "\t" (msl-type type) " " (msl-name name) " [[user(locn"
					(str (some (# (if (eql (first %0) name) (!))) varyings)) ")]];")))
		(shader-varyings pixel))
	(push lines "};" "" "struct Target" "{" "\tpacked_float2 size;" "\tpacked_float2 jitter;" "};" ""
		(cat "fragment float4 fragment_main(FragmentIn in [[stage_in]], constant Inputs &inputs [[buffer(0)]],"
			" constant Target &target [[buffer(1)]]" (msl-texture-params pixel) (msl-buffer-params pixel 2) ")")
		"{" "\tShader s;")
	(msl-set-inputs pixel lines)
	(push lines "\ts.sh_jitter = float2(target.jitter);")
	(msl-set-textures pixel lines)
	(msl-set-buffers pixel lines)
	(each (lambda ((name type))
			(push lines (cat "\ts." (msl-name name) " = in." (msl-name name) ";"))) (shader-varyings pixel))
	(push lines "\ts.shader_init();"
		"\tfloat4 c = clamp(s.shader_main(float2(in.position.x, float2(target.size).y - in.position.y)), 0.0, 1.0);")
	(unless flat (push lines "\tif (c.w < 0.003921568627) discard_fragment();"))
	(push lines "\treturn float4(c.xyz * c.w, c.w);" "}" "")
	(list vertex_text (join lines "\n")))

(defun shader-msl-vertex ()
	; (shader-msl-vertex) -> str
	;the vertex shader that goes with every fragment shader, one triangle
	;that covers the target. Its uniform is the size of the target, and it
	;gives each pixel its frag coord, with y up. The entry point is vertex_main.
	(join '("#include <metal_stdlib>" "using namespace metal;" ""
			"struct VertexOut" "{" "\tfloat4 position [[position]];" "\tfloat2 frag;" "};" ""
			"struct Target" "{" "\tpacked_float2 size;" "};" ""
			"vertex VertexOut vertex_main(uint vid [[vertex_id]], constant Target &target [[buffer(0)]])"
			"{"
			"\tfloat2 p = float2(float((vid << 1) & 2), float(vid & 2));"
			"\tVertexOut out;"
			"\tout.position = float4(p * 2.0 - 1.0, 0.0, 1.0);"
			"\tout.frag = p * float2(target.size);"
			"\treturn out;"
			"}" "") "\n"))
