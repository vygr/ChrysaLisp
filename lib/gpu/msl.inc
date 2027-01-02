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

;a product, on a GPU that has Metal's matrices of 8 by 8, Apple's own: the 32 threads that go together are a block, and have
;no need of the memory they share. Each has two numbers of one of these matrices in its registers, side by side in a row,
;and so can put there what it was given itself. Which column of the matrices is which k is no matter if both have it the
;same, so it is picked for each thread to have four k that go together of what it asks for, two lines and a row's two
(defq +msl_product_threads 32 +msl_product_step ''(
	"	#define STEP(SUMS, ONE, TWO, THREE, FOUR) *(thread float2 *)&p = float2(ONE, TWO); *(thread float2 *)&q = float2(THREE, FOUR); simdgroup_multiply_accumulate(SUMS, p, q, SUMS);"
	"	int pair = int(li & 1) + int((li >> 3) & 1) * 2, part = int((li >> 1) & 3) + int(li >> 4) * 4;"
	"	simdgroup_matrix<float, 8, 8> p, q;")
	+msl_product_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	const int SOME = 32, upto = min(COUNT, UPTO);"
	"	simdgroup_matrix<float, 8, 8> sums[ROWS / 8];"
	"	for (int j = 0; j < ROWS / 8; j++) *(thread float2 *)&sums[j] = 0.0f;"
	"	for (int k = 0; k < upto; k += SOME)"
	"	{"
	"		float4 a = s.left_(block, pair * 2, k + part * 4), b = s.left_(block, pair * 2 + 1, k + part * 4);"
	"		for (int j = 0; j < ROWS / 8; j++)"
	"		{"
	"			float4 f = s.right_(block, j * 8 + part, k + pair * 8), g = s.right_(block, j * 8 + part, k + pair * 8 + 4);"
	"			STEP(sums[j], f.x, g.x, a.x, b.x) STEP(sums[j], f.y, g.y, a.y, b.y) STEP(sums[j], f.z, g.z, a.z, b.z) STEP(sums[j], f.w, g.w, a.w, b.w)"
	"		}"
	"	}"
	"	for (int j = 0; j < ROWS / 8; j++)"
	"	{"
	"		float2 out = *(thread float2 *)&sums[j];"
	"		for (int n = 0; n < 2; n++)"
	"		{"
	"			int line = pair * 2 + n, row = j * 8 + part, at = s.place_(block, line, row);"
	"			if (at >= 0) s.BUFFER[at] = out[n] + START;"
	"		}"
	"	}"
	"}" ""))

;and one by a matrix of bytes, the 32 threads that go together a block, with nothing in the memory they share either: a
;thread reads 16 of the 64 bytes of a row at a time, and 8 numbers of each of two lines, and the columns are picked so that
;each of those is the one read. Of one or two lines a matrix of 8 would mostly be for nobody, so those are added up as they
;are: the threads are side by side along 512 of a row, each at 16 of them, of one row after another. Where a thing is is
;asked the once and before anything is written, as an ask may read, and the loops have only to add. Each begins at a 0
;that is written, or one that goes round the once is still a loop, and a sixth slower
(defq +msl_bytes_half "	#define HALF(AT) as_type<float>(((AT) & 1) ? int(uint(s.BYTES[(AT) >> 1]) & 0xffff0000u) : (s.BYTES[(AT) >> 1] << 16))" +msl_bytes_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	int bytes = s.right_(block, 0), next_bytes = s.right_(block, 1) - bytes;"
	"	int scales = s.scale_(block, 0), next_scales = s.scale_(block, 1) - scales, biases = s.bias_(block, 0), next_biases = s.bias_(block, 1) - biases;"
	"	if (COUNT % 512 == 0 && THERE <= 2)"
	"	{"
	"		int one = s.left_(block, 0), two = THERE == 2 ? s.left_(block, 1) : one;"
	"		float2 sums[ROWS];"
	"		for (int r = 0; r < ROWS; r++) sums[r] = 0.0f;"
	"		for (int k = 0; k < COUNT; k += 512)"
	"		{"
	"			device const packed_float4 *x = (device const packed_float4 *)(s.FLOATS + one + k + int(li) * 16), *y = (device const packed_float4 *)(s.FLOATS + two + k + int(li) * 16);"
	"			float4 a0 = float4(x[0]), a1 = float4(x[1]), a2 = float4(x[2]), a3 = float4(x[3]), b0 = float4(y[0]), b1 = float4(y[1]), b2 = float4(y[2]), b3 = float4(y[3]);"
	"			for (int r = 0; r < ROWS; r++)"
	"			{"
	"				int4 some = int4(*(device const packed_int4 *)(s.BYTES + bytes + r * next_bytes + k / 4 + int(li) * 4));"
	"				float much = HALF(scales + r * next_scales + k / RUN + int(li) / 4) * 255.0f, lean = HALF(biases + r * next_biases + k / RUN + int(li) / 4);"
	"				float4 f0 = unpack_unorm4x8_to_float(uint(some.x)) * much + lean, f1 = unpack_unorm4x8_to_float(uint(some.y)) * much + lean;"
	"				float4 f2 = unpack_unorm4x8_to_float(uint(some.z)) * much + lean, f3 = unpack_unorm4x8_to_float(uint(some.w)) * much + lean;"
	"				sums[r] += float2(dot(f0, a0) + dot(f1, a1) + dot(f2, a2) + dot(f3, a3), dot(f0, b0) + dot(f1, b1) + dot(f2, b2) + dot(f3, b3));"
	"			}"
	"		}"
	"		for (int r = 0; r < ROWS; r++) sums[r] = simd_sum(sums[r]);"
	"		for (int n = int(li); n < ROWS * 2; n += THREADS)"
	"		{"
	"			int at = s.place_(block, n & 1, n >> 1);"
	"			if (at >= 0) s.BUFFER[at] = sums[n >> 1][n & 1];"
	"		}"
	"		return;"
	"	}"
	"	int first = s.left_(block, 0), apart = s.left_(block, 1) - first;"
	"	bytes += part * next_bytes + pair * 4; scales += part * next_scales; biases += part * next_biases;"
	"	simdgroup_matrix<float, 8, 8> sums;"
	"	*(thread float2 *)&sums = 0.0f;"
	"	for (int k = 0; k < COUNT; k += RUN)"
	"	{"
	"		device const packed_float4 *x = (device const packed_float4 *)(s.FLOATS + first + pair * 2 * apart + part * 8 + k);"
	"		device const packed_float4 *y = (device const packed_float4 *)(s.FLOATS + first + (pair * 2 + 1) * apart + part * 8 + k);"
	"		float4 a0 = float4(x[0]), a1 = float4(x[1]), b0 = float4(y[0]), b1 = float4(y[1]);"
	"		int4 some = int4(*(device const packed_int4 *)(s.BYTES + bytes + k / 4));"
	"		float much = HALF(scales + k / RUN) * 255.0f, lean = HALF(biases + k / RUN);"
	"		float4 f0 = unpack_unorm4x8_to_float(uint(some.x)) * much + lean, f1 = unpack_unorm4x8_to_float(uint(some.y)) * much + lean;"
	"		float4 f2 = unpack_unorm4x8_to_float(uint(some.z)) * much + lean, f3 = unpack_unorm4x8_to_float(uint(some.w)) * much + lean;"
	"		STEP(sums, f0.x, f2.x, a0.x, b0.x) STEP(sums, f0.y, f2.y, a0.y, b0.y) STEP(sums, f0.z, f2.z, a0.z, b0.z) STEP(sums, f0.w, f2.w, a0.w, b0.w)"
	"		STEP(sums, f1.x, f3.x, a1.x, b1.x) STEP(sums, f1.y, f3.y, a1.y, b1.y) STEP(sums, f1.z, f3.z, a1.z, b1.z) STEP(sums, f1.w, f3.w, a1.w, b1.w)"
	"	}"
	"	float2 out = *(thread float2 *)&sums;"
	"	for (int n = 0; n < 2; n++)"
	"	{"
	"		int at = s.place_(block, pair * 2 + n, part);"
	"		if (at >= 0) s.BUFFER[at] = out[n];"
	"	}"
	"}" ""))

;and of many lines: four times 32 threads, that have the bytes of some rows in the memory they share, each worked out the
;once, and each 32 of them 16 of the lines by +product_rows of those. With more lines or rows to each there are no
;registers for it, and it is twice as slow or worse. Where there are no more than 32 lines, or 16, some would have none, and
;they hold their registers all the same: so of blocks that are beside each other the first does two, or four, and the
;rest nothing. What they share is small, as a core has room for so much of it and no more: the sums go where the bytes were,
;and those are worked out half a run at a time. As 16 bit floats they would be half of that, and quicker, and the next word
;another: what a byte stands for is a small part of its scale times it and its bias
(defq +msl_many_threads 128 +msl_many_body ''(
	"{"
	"	uint block = uint(inputs.range_from) / (LINES * ROWS) + tg.x;"
	"	if (block >= uint(inputs.range_to) / (LINES * ROWS) || !WANTED) return;"
	"	const int TURN = RUN / 2;"
	"	int there = THERE, bands = SHARE == 1 || there > LINES / 2 ? 4 : there > LINES / 4 ? 2 : 1, more = 4 / bands;"
	"	if (int(BESIDE) % more != 0) return;"
	"	threadgroup float answers[LINES * ROWS > ROWS * SHARE * TURN ? LINES * ROWS : ROWS * SHARE * TURN];"
	"	threadgroup float *right = answers;"
	"	int at = int(li) * 8 * more, row = at / TURN, part = at % TURN, band = int(sg) % bands, top = int(sg) / bands * ROWS;"
	"	int first = s.left_(block, 0), apart = s.left_(block, 1) - first, lines = first + band * 16 * apart;"
	"	int bytes = s.right_(block, row) + part / 4, scales = s.scale_(block, row), biases = s.bias_(block, row);"
	"	bool any = band * 16 < there;"
	"	simdgroup_matrix<float, 8, 8> sums[2][ROWS / 8];"
	"	for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) sums[i][j] = make_filled_simdgroup_matrix<float, 8, 8>(0.0f);"
	"	for (int k = 0; k < COUNT; k += TURN)"
	"	{"
	"		float much = float(HALF(scales + k / RUN) * 255.0f), lean = float(HALF(biases + k / RUN));"
	"		int2 some[SHARE];"
	"		for (int m = 0; m < SHARE; m++) if (m < more) some[m] = int2(*(device const packed_int2 *)(s.BYTES + bytes + k / 4 + m * 2));"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		for (int m = 0; m < SHARE; m++) if (m < more) for (int n = 0; n < 2; n++)"
	"			*(threadgroup float4 *)(right + at + m * 8 + n * 4) = unpack_unorm4x8_to_float(uint(some[m][n])) * much + lean;"
	"		threadgroup_barrier(mem_flags::mem_threadgroup);"
	"		if (any) for (int n = 0; n < TURN; n += 8)"
	"		{"
	"			simdgroup_matrix<float, 8, 8> a[2];"
	"			simdgroup_matrix<float, 8, 8> b[ROWS / 8];"
	"			for (int i = 0; i < 2; i++) simdgroup_load(a[i], s.FLOATS + lines + i * 8 * apart + k + n, apart);"
	"			for (int j = 0; j < ROWS / 8; j++) simdgroup_load(b[j], right + (top + j * 8) * TURN + n, TURN, ulong2(0), true);"
	"			for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) simdgroup_multiply_accumulate(sums[i][j], a[i], b[j], sums[i][j]);"
	"		}"
	"	}"
	"	threadgroup_barrier(mem_flags::mem_threadgroup);"
	"	if (!any) return;"
	"	threadgroup float *mine = answers + sg * 16 * ROWS;"
	"	for (int i = 0; i < 2; i++) for (int j = 0; j < ROWS / 8; j++) simdgroup_store(sums[i][j], mine + i * 8 * ROWS + j * 8, ROWS);"
	"	simdgroup_barrier(mem_flags::mem_threadgroup);"
	"	for (int n = int(li) & 31; n < 16 * ROWS; n += 32)"
	"	{"
	"		int to = s.place_(block, band * 16 + n / ROWS, top + n % ROWS);"
	"		if (to >= 0) s.BUFFER[to] = mine[n];"
	"	}"
	"}" ""))

;runs of numbers changed by turns, (defturns): 32 threads have as many as fill their registers, each of them some of each run,
;and the sums are over the threads. Nothing is read twice, and it is written at the end
(defq +msl_turns_body ''(
	"{"
	"	const int FOURS = COUNT / (LANES * 4);"
	"	int base = inputs.range_from + int(tg.x) * TEAM, team = min(TEAM, inputs.range_to - base), turns = TURNS, mine = int(li) % TEAM;"
	"	if (team <= 0) return;"
	"	float4 x[TEAM][FOURS], by[FOURS];"
	"	float2 sums[TEAM];"
	"	for (int f = 0; f < FOURS; f++) { int k = (f * LANES + int(li)) * 4, t = 0; by[f] = BY; }"
	"	for (int c = 0; c < TEAM; c++)"
	"	{"
	"		int i = base + min(c, team - 1), at = s.place_(i);"
	"		sums[c] = 0.0f;"
	"		for (int f = 0; f < FOURS; f++)"
	"		{"
	"			int k = (f * LANES + int(li)) * 4;"
	"			x[c][f] = HAD;"
	"			sums[c] += s.term_(i, 0, x[c][f], k, by[f]);"
	"		}"
	"		KEPT"
	"	}"
	"	for (int c = 0; c < TEAM; c++) sums[c] = simd_sum(sums[c]);"
	"	for (int t = 0; t < turns; t++)"
	"	{"
	"		TELL"
	"		float2 change = s.change_(base + min(mine, team - 1), t, sums[mine]), changes[TEAM];"
	"		for (int c = 0; c < TEAM; c++) changes[c] = simd_broadcast(change, c);"
	"		float4 was[FOURS];"
	"		for (int f = 0; f < FOURS; f++) { was[f] = by[f]; int k = (f * LANES + int(li)) * 4; { int t_ = t; int t = t_ + 1; if (MORE) by[f] = BY; } }"
	"		for (int c = 0; c < TEAM; c++)"
	"		{"
	"			int i = base + min(c, team - 1);"
	"			sums[c] = 0.0f;"
	"			for (int f = 0; f < FOURS; f++)"
	"			{"
	"				int k = (f * LANES + int(li)) * 4;"
	"				x[c][f] = s.next_(i, t, x[c][f], k, was[f], changes[c]);"
	"				if (MORE) sums[c] += s.term_(i, t + 1, x[c][f], k, by[f]);"
	"			}"
	"		}"
	"		if (MORE) for (int c = 0; c < TEAM; c++) sums[c] = simd_sum(sums[c]);"
	"	}"
	"	{ int t = turns; TELL }"
	"	for (int c = 0; c < team; c++)"
	"	{"
	"		int at = s.place_(base + c);"
	"		for (int f = 0; f < FOURS; f++) *(device packed_float4 *)(s.BUFFER + at + (f * LANES + int(li)) * 4) = packed_float4(x[c][f]);"
	"	}"
	"}" ""))

(defun shader-msl-turns (program)
	; (shader-msl-turns program) -> str
	;a kernel that is runs of numbers, (defturns), with sums over threads. The entry point is kernel_main, a group of
	;+turns_lanes for each few runs
	(bind '(count buffer team & & told) (shader-product program))
	(defq lines (cat *msl_head*) has (lambda (name) (some (# (eql (first %0) name)) (shader-funcs program))))
	(msl-inputs program lines)
	(msl-struct program lines)
	(each (# (push lines (cat "#define " (first %0) " " (str (second %0)))))
		(list (list "COUNT" count) (list "LANES" +turns_lanes) (list "TEAM" team) (list "BUFFER" (msl-name buffer))
			(list "HAD" (if (has 'had) "s.had_(i, k)" "float4(*(device packed_float4 *)(s.BUFFER + at + k))"))
			(list "KEPT" (if (has 'kept) "if (c < team) for (int f = 0; f < FOURS; f++) *(device packed_float4 *)(s.BUFFER + s.kept_(i) + (f * LANES + int(li)) * 4) = packed_float4(x[c][f]);" ""))
			(list "BY" (if (has 'by) "s.by_(base, t, k)" "0.0f"))
			(list "TURNS" (if (has 'turns) "s.turns_(base)" "1")) (list "MORE" (if told "true" "t + 1 < turns"))
			(list "TELL" (if told (cat "if (int(li) < team) { int to = s.tell_(base + int(li), t); if (to >= 0) s." (msl-name told) "[to] = sums[li].x; }") ""))))
	(push lines (cat "kernel void kernel_main(constant Inputs &inputs [[buffer(0)]]" (msl-buffer-params program 1)
			", uint3 tg [[threadgroup_position_in_grid]], uint li [[thread_index_in_threadgroup]])"))
	(push lines "{" "	Shader s;")
	(msl-set-inputs program lines)
	(msl-set-buffers program lines)
	(push lines "	s.shader_init();")
	(each! (# (push lines %0)) (list +msl_turns_body) 1)
	(join lines "\n"))

(defun msl-lanes-kernel ()
	; (msl-lanes-kernel) -> str
	;which two numbers of a matrix each thread has is not in Apple's book, only so on every one of its GPUs so far: each
	;thread puts in its two what they are to be, and the matrix is written out, 0 to 63 in order if that is right
	(join (cat *msl_head* '("kernel void kernel_main(device float *out [[buffer(0)]], uint li [[thread_index_in_threadgroup]])" "{")
		+msl_product_step '("	*(thread float2 *)&p = float2(part * 8 + pair * 2, part * 8 + pair * 2 + 1);" "	simdgroup_store(p, out, 8);" "}" "")) "\n"))

(defun msl-product-threads (program)
	;how many threads a block of a product is
	(if (= (third (shader-product program)) +product_many) +msl_many_threads +msl_product_threads))

(defun shader-msl-product (program)
	; (shader-msl-product program) -> str
	;a kernel that is a product, (defproduct), as Apple's GPUs are quickest at it. The entry point is kernel_main, a group of
	;(msl-product-threads) for each block
	(unless (shader-product program) (sh-err "not a product" 'main))
	(bind '(count buffer block_lines block_rows &optional lines_in bytes_in) (shader-product program))
	(defq lines (cat *msl_head*) has (lambda (name) (some (# (eql (first %0) name)) (shader-funcs program))))
	(msl-inputs program lines)
	(msl-struct program lines)
	(each (# (push lines (cat "#define " (first %0) " " (str (second %0)))))
		(list (list "LINES" block_lines) (list "ROWS" block_rows) (list "THREADS" (msl-product-threads program)) (list "RUN" +product_run) (list "COUNT" count)
			(list "FLOATS" (if lines_in (msl-name lines_in) "")) (list "BYTES" (if bytes_in (msl-name bytes_in) ""))
			(list "BUFFER" (msl-name buffer)) (list "WANTED" (if (has 'wanted) "s.wanted_(block)" "true"))
			(list "THERE" (if (has 'lines) "s.lines_(block)" "LINES"))
			(list "SHARE" (if (has 'beside) +product_beside 1)) (list "BESIDE" (if (has 'beside) "s.beside_(block)" "0"))
			(list "START" (if (has 'start) "s.start_(block, line, row)" "0.0f"))
			(list "UPTO" (if (has 'upto) "s.upto_(block)" "COUNT"))))
	(push lines (cat "kernel void kernel_main(constant Inputs &inputs [[buffer(0)]]" (msl-buffer-params program 1)
			", uint3 tg [[threadgroup_position_in_grid]], uint li [[thread_index_in_threadgroup]], uint sg [[simdgroup_index_in_threadgroup]])"))
	(push lines "{" "	Shader s;")
	(msl-set-inputs program lines)
	(msl-set-buffers program lines)
	(push lines "	s.shader_init();")
	(if bytes_in (push lines +msl_bytes_half))
	(unless (= block_lines +product_many) (each (# (push lines %0)) +msl_product_step))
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
