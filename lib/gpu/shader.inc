;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, s-expression source to a checked, typed tree.
; The tree is what the back ends take, see glsl.inc and vp.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././crypto/sha256.inc")
(import "././collections/collections.inc")
(import "././class/struct.inc")
(import "gui/pixmap/struct.inc")
(import "gui/pixmap/lisp.inc")

(ffi "lib/gpu/inputs_moved" inputs-moved)
; (inputs-moved had vals) -> :nil | nums
;which of the inputs of a draw, each (name value), do not have the very
;object for a value that those before had, the last first, and with each
;those before it of its name; :nil if they are not of the same names in the
;same order. In VP, ./lisp.vp

;a program is (inputs consts globals funcs stage key text plan),
;+program. key is a hash of the source, and text the source, of a program
;from a file that has only had its head read, see (shader-load) and
;(shader-full), plan what packs its inputs, (sh-pack-plan)
;	input, (name type default min max)
;	const and global, (name type expr)
;	func, (name type ((name type) ...) block)
;	stage, (kind attrs varyings textures buffers instances mips seen
;	reversed exact), +stage,
;	kind is
;	:pixel, :vertex, :func or :kernel, an attr and a varying are (name
;	type), a texture is (name), a buffer is (name type access), access
;	:read or :write, instances how many of the attrs, the last, are
;	each instance's, not each vertex's, (definstance), and mips a bit
;	for each texture read filtered, (deftexture name :mip), seen :t for
;	a pixel shader seen through, (defseen), reversed :t for a vertex
;	shader whose depth is reversed, (defreversed), and exact :t for a
;	pixel shader whose colour is a number, (defexact), and product (count
;	name) of a kernel that is a product, (shader-product)
;
;a file with no main is not a shader, it is functions, kind :func. Each
;can be made into a native function that Lisp calls, with numbers,
;vectors and matrices as its args and its value, (shader-vp-func). It is
;not Lisp compiled. It is a way in to what the machine has that the
;language can not reach by itself, for work that is all numbers. Such a
;file has no inputs, attrs or varyings, a function of it can take a
;matrix and give one, and one that does is for Lisp to call, not another
;function.
;
;there are two kinds of shader, each a file of its own. A pixel shader
;gives the color of a pixel, its main takes the frag coord. A vertex
;shader gives where a vertex is, its main takes nothing, it reads the
;attrs of the vertex, and what it sets its varyings to is what a pixel
;shader that has varyings of those names reads, spread over the triangle.
;Any vertex shader goes with any pixel shader whose varyings it has.
;
;a file with a buffer it writes is a kernel, compute. Its main takes an index,
;(defun main :void (:int i) ...), and is run once for each of a range of
;them, reading and writing its buffers, (elem-get buf i) and (elem-set buf
;i val), arrays of 32 bit floats or ints. Its inputs are a block of
;uniforms. It gives nothing back, :void is the type of no value, and is
;for the main of a kernel alone. A pixel shader may have buffers too,
;that it only reads, whatever is no picture: a tree, a list of lights
;
;(jitter), a vec2, is how far the frame being drawn is moved, a part of
;a pixel, x right and y up, a sub-frame of lib/gpu/sub_frames.inc: the
;GPU moves all of it so, and a pixel shader that reads a picture made
;for the frame, a sun's map, may read it moved the same, its edges
;smoothed as the frame's are. 0 0 for a frame not moved, and always on
;the CPU, which draws no sub-frames
;an expr is (type tag ...)
;	(type :lit value), a float value is a str of the decimal number
;	(type :var name kind), kind is :input :const :global :param :local :loop
;		:attr :varying
;	(type :swz (idx ...) expr)
;	(type :user name (expr ...))
;	(type :op name (expr ...))
;	(:texture :tex name index), a texture, only ever the first arg of
;		the op texture
;	(:fbuf or :ibuf :buf name index), a buffer of floats or ints, only ever
;		the first arg of the op elem-get
;a block is a list of statements
;	(:defq name expr)
;	(:setq name expr)
;	(:setsw name (idx ...) expr)
;	(:if expr block block)
;	(:for name expr expr block)
;	(:break)
;	(:return expr), or (:return) in the main of a kernel
;	(:elemset name expr expr), a buffer's element at an index given a value

; these lists are not + constants, a prebound list would be run as a form
;the most pictures a pixel shader reads, as many as the host binds to a
;pair, max_pair_textures of src/host/gpu_sdl3.cpp
(defq +shader_textures_most 16)
;and how many buffers a shader or a kernel can read, and how many a kernel
;can write, as SDL's GPU interface binds them
(defq +shader_buffers_most 8)

;which triangles of a draw are left out: none, those that face away, their
;back to us, or those that face us. As a strip, the native code and the
;host's pair, src/host/gpu_sdl3.cpp, are given it. And flat, a strip's alone:
;none, and no depth either, (shader-gpu-pair)
(enums +cull 0
	(enum none back front flat))

(defq *sh_types* '(:float :int :bool :vec2 :vec3 :vec4 :mat4)
	*sh_input_types* '(:float :int :vec2 :vec3 :vec4 :mat4)
	*sh_vertex_types* '(:float :vec2 :vec3 :vec4)
	*sh_arith* '(+ - * /)
	*sh_order* '(< <= > >=)
	*sh_equal* '(= /=)
	*sh_logic* '(and or)
	*sh_ctors* '(vec2 vec3 vec4)
	*sh_gen1* '(sin cos sqrt floor fract abs exp log tanh asin acos atan)
	*sh_gen2* '(min max mod)
	*sh_others* '(not float int bits-float unpack-unorm pow atan2 clamp mix dot cross length normalize reflect texture elem-get jitter)
	;of ints, and >> keeps the sign, as a GPU's does
	*sh_bits* '(logand logior logxor << >>)
	*sh_words* '(defq enums bits definput defconst defglobal defattr definstance defvarying deftexture defbuffer defseen defreversed defexact defproduct defturns defun
		defq setq if when cond progn for break return elem-set))

(enums +program 0
	(enum inputs consts globals funcs stage key text plan))
(enums +stage 0
	(enum kind attrs varyings textures buffers instances mips seen reversed exact product))
;what a name is known as, as a program is read, (sh-find): its type, its
;kind, as an expr has it, or :texture or :buffer, then which of those it
;is, or of a local yet to have a type its :defq, and a buffer's :read or
;:write, or of an :enum, a name of an (enums) or a (bits), its number
(enums +known 0
	(enum name type kind val access))

(defun sh-err (msg form)
	(throw (cat "Shader, " msg " !") form))

(defun shader-dim (type)
	; (shader-dim type) -> :nil | 2 | 3 | 4
	(case type (:vec2 2) (:vec3 3) (:vec4 4) (:t :nil)))

(defun shader-size (type)
	; (shader-size type) -> 1 | 2 | 3 | 4 | 16
	;how many numbers a value of the type is
	(cond ((eql type :mat4) 16) ((shader-dim type)) (1)))

(defun shader-stage-of (program field)
	; (shader-stage-of program field) -> val
	;a field of what a program is, +stage
	(elem-get (elem-get program +program_stage) field))

(defun shader-stage (program)
	; (shader-stage program) -> :pixel | :vertex | :func | :kernel
	(shader-stage-of program +stage_kind))

(defun shader-funcs (program)
	; (shader-funcs program) -> ((name type ((name type) ...)) ...)
	;the functions of a program, what each gives and takes
	(map (# (slice %0 0 3)) (elem-get program +program_funcs)))

(defun shader-func (program name)
	; (shader-func program name) -> (name type ((name type) ...))
	;a function of a program that Lisp can call
	(unless (eql (shader-stage program) :func) (sh-err "not functions for Lisp, it has a main" name))
	(unless (defq f (some (# (if (eql (first %0) name) %0)) (shader-funcs program)))
		(sh-err "no such function" name))
	f)

(defun shader-attrs (program)
	; (shader-attrs program) -> ((name type) ...)
	;what a vertex shader reads of each vertex, and then of each instance,
	;(definstance)
	(shader-stage-of program +stage_attrs))

(defun shader-instances (program)
	; (shader-instances program) -> ((name type) ...)
	;what a vertex shader reads of each instance it is drawn as, the last
	;of its attrs, (definstance): a draw of it is of a mesh and a mesh of
	;its instances, each drawn as all of the mesh, (gpu-draw-frame)
	(defq attrs (shader-attrs program))
	(slice attrs (- (length attrs) (ifn (shader-stage-of program +stage_instances) 0)) -1))

(defun shader-vertex-attrs (program)
	; (shader-vertex-attrs program) -> ((name type) ...)
	;what a vertex shader reads of each vertex, its attrs that are not its
	;instances', (definstance)
	(defq attrs (shader-attrs program))
	(slice attrs 0 (- (length attrs) (ifn (shader-stage-of program +stage_instances) 0))))

(defun shader-varyings (program)
	; (shader-varyings program) -> ((name type) ...)
	;what a vertex shader sets for the pixel shader, or a pixel shader reads
	(shader-stage-of program +stage_varyings))

(defun shader-textures (program)
	; (shader-textures program) -> ((name) ...)
	;the pictures a pixel shader reads from, in the order it has them
	(shader-stage-of program +stage_textures))

(defun shader-texture-mips (program)
	; (shader-texture-mips program) -> mask
	;a bit for each picture a pixel shader reads filtered, by where it is
	;in its textures, (deftexture name :mip): the GPU reads it blended
	;from its pixels round a place and from the copies of it each half
	;the size before, as many as it is far off, so it is as fine far off
	;as near and never shimmers; the nodes with no GPU blend its four
	;pixels round a place. The rest are read the one pixel a place is in
	(shader-stage-of program +stage_mips))

(defun shader-exact (program)
	; (shader-exact program) -> :t | :nil
	;is a pixel shader's colour a number, (defexact), how far off a thing
	;is packed in a map of the shade say: the GPU draws it a sample a
	;pixel, hidden by what is nearer as ever, and puts it there as it is,
	;never the mean of four, which of a near thing and a far one is
	;neither. All of a frame or a pass is so, or none of it
	(shader-stage-of program +stage_exact))

(defun shader-seen (program)
	; (shader-seen program) -> :t | :nil
	;is a pixel shader seen through, (defseen): on the GPU what it draws is
	;hidden by what is nearer, drawn before, but hides nothing drawn after
	;it, so specks seen through, a trail, blend whichever order they are
	;drawn in, back to front or front to back
	(shader-stage-of program +stage_seen))

(defun shader-reversed (program)
	; (shader-reversed program) -> :t | :nil
	;is a vertex shader's depth reversed, (defreversed): what it gives as
	;z over w is 1 at the near plane and 0 at the far, (view-lens) with
	;:reversed, and is handed on as it is, so a float depth buffer keeps
	;near the same share of a distance near and far, where the other way
	;round, -1 near to 1 far, leaves far off with steps of centimetres.
	;Nearer is greater, the depth buffer starts at 0, and every pair of a
	;frame that is drawn by depth is the one way or every the other
	(shader-stage-of program +stage_reversed))

(defun shader-buffers (program)
	; (shader-buffers program) -> ((name type access) ...)
	;the buffers of a kernel or a pixel shader, in the order it has them. A
	;GPU binds those it reads and then those it writes, (sh-buffer-order)
	(shader-stage-of program +stage_buffers))

(defun shader-texture (pixmap)
	; (shader-texture pixmap) -> (width height pixels)
	;a picture as the Lisp back end reads one, its pixels a str, row by
	;row, the top row first, each a 32 bit argb as the pixmap has them
	(defq w (getf pixmap +pixmap_width 0) h (getf pixmap +pixmap_height 0) stream (memory-stream))
	(pixmap-write pixmap stream 32)
	(stream-seek stream 0 +from_start)
	(defq data (read-blk stream (+ (* w h 4) 4096)))
	(list w h (slice data (- (length data) (* w h 4)) -1)))

(defun sh-vec (n)
	(elem-get '(:float :float :vec2 :vec3 :vec4) n))

(defun sh-float? (type)
	(or (eql type :float) (shader-dim type)))

(defun sh-op? (name)
	(some (# (find name %0)) (list *sh_arith* *sh_order* *sh_equal* *sh_logic*
			*sh_ctors* *sh_gen1* *sh_gen2* *sh_others* *sh_bits*)))

(defun sh-find (name)
	(some (# (if (eql (first %0) name) %0)) syms))

(defun sh-func (name)
	(some (# (if (eql (first %0) name) %0)) funcs))

(defun sh-name (name form)
	;a new name must be a plain symbol, and must not hide anything
	(cond
		((not (sym? name)) (sh-err "name is not a symbol" form))
		((find (first name) ":_+") (sh-err "name starts with a reserved character" form))
		((or (sh-op? name) (find name *sh_words*)) (sh-err "name is a reserved word" form))
		((or (sh-find name) (sh-func name)) (sh-err "name is already in use" form)))
	name)

(defun sh-shares ()
	; (sh-shares) -> ((name ...) (num ...))
	;the names shared with Lisp so far, and what each is there
	(defq had (filter (# (eql (third %0) :enum)) syms))
	(list (map (const first) had) (map (# (if (str? (defq val (last %0))) (str-to-num val) val)) had)))

(defun sh-enums (form)
	; (sh-enums form)
	;the names of an (enums) or a (bits), as Lisp has them, each its number
	;wherever it is met: so a file of them is imported by a shader and by the
	;Lisp that fills its buffers, and neither writes a number. The macro itself
	;makes them, under a name no one has, so those of an app that calls this
	;are not in its way
	(bind '(op name &optional base &ignore) form)
	(unless (and (sym? name) (starts-with "+" name) base) (sh-err "a set has a name that begins with +, and a base" form))
	;those before it are there for its base and its counts
	(defq goes_on (eql base (sym (cat name "_size"))))
	(bind (first (defq had (sh-shares))) (second had))
	(bind '(& (& names) (& vals)) (macroexpand (cat (list op (sym (cat ":sh" name))) (slice form 2 -1))))
	(each (lambda (field val)
			(defq field (sym (slice field 3 -1)) was (sh-find field))
			(cond
				((not was) (push syms (list field :int :enum val)))
				;a set that goes on has a new end
				((and goes_on (eql field base)) (elem-set was +known_val val))
				((sh-err "name is already in use" form)))) names vals))

(defun sh-type (type form)
	(unless (find type *sh_types*) (sh-err "unknown type" form))
	type)

(defun sh-params (params form)
	; (sh-params params form) -> ((name type) ...)
	;a function's params, each type then the names of that type,
	;(:vec3 p n :float by)
	(defq out (list) type :nil)
	(each (lambda (p)
			(cond
				((find p *sh_types*) (setq type p))
				((not type) (sh-err "a parameter's type comes before it" form))
				((push out (list p type)))))
		params)
	out)

(defun sh-op-type (op types)
	;result type of a built in op, or :nil if the types are wrong
	(defq n (length types) a (first types) b (second types) c (third types))
	(cond
		((find :mat4 types)
			;a matrix times a matrix is a matrix, times a vec4 is a vec4,
			;the vector on the right. Times a vec3 is a vec3, by the 3 by
			;3 of the matrix, so a direction is turned and not moved.
			;That is all a matrix does
			(and (eql op '*) (> n 1)
				(some! (# (eql %0 :mat4)) (list types) :t 0 -2)
				(if (find (last types) '(:mat4 :vec4 :vec3)) (last types))))
		((find op *sh_arith*)
			(and (> n (if (eql op '-) 0 1))
				(or (sh-float? a) (eql a :int))
				(reduce (# (cond
							((not %0) :nil)
							((eql %0 %1) %0)
							((and (shader-dim %0) (eql %1 :float)) %0)
							((and (eql %0 :float) (shader-dim %1)) %1))) types)))
		((find op *sh_order*)
			(and (= n 2) (eql a b) (find a '(:float :int)) :bool))
		((find op *sh_equal*)
			(and (= n 2) (eql a b) (find a '(:float :int :bool)) :bool))
		((find op *sh_logic*)
			(and (> n 1) (every (# (eql %0 :bool)) types) :bool))
		((find op *sh_bits*)
			(and (if (find op '(<< >>)) (= n 2) (> n 1)) (every (# (eql %0 :int)) types) :int))
		;an element of a buffer, at an int
		((eql op 'elem-get)
			(and (= n 2) (eql b :int) (case a (:fbuf :float) (:ibuf :int))))
		((eql op 'not)
			(and (= n 1) (eql a :bool) :bool))
		((eql op 'float)
			(and (= n 1) (find a '(:float :int)) :float))
		((eql op 'int)
			(and (= n 1) (find a '(:float :int)) :int))
		;a float of the bits an int has
		((eql op 'bits-float)
			(and (= n 1) (eql a :int) :float))
		;the four bytes of an int, the lowest first, each 0 to 1
		((eql op 'unpack-unorm)
			(and (= n 1) (eql a :int) :vec4))
		((find op *sh_ctors*)
			(defq d (+ (find op *sh_ctors*) 2)
				s (reduce (# (if %0 (cond
								((find %1 '(:float :int)) (inc %0))
								((shader-dim %1) (+ %0 (shader-dim %1)))))) types 0))
			(and s (> n 0) (or (= s d) (and (= n 1) (= s 1))) (sh-vec d)))
		((find op *sh_gen1*)
			(and (= n 1) (sh-float? a) a))
		((find op *sh_gen2*)
			;of ints too, mod with the sign of what it is by, as it is of floats
			(and (= n 2) (or (and (eql a :int) (eql b :int)) (and (sh-float? a) (or (eql a b) (eql b :float)))) a))
		((find op '(pow atan2))
			(and (= n 2) (sh-float? a) (eql a b) a))
		((eql op 'clamp)
			(and (= n 3) (sh-float? a)
				(or (and (eql a b) (eql a c)) (and (eql b :float) (eql c :float))) a))
		((eql op 'mix)
			(and (= n 3) (sh-float? a) (eql a b) (or (eql a c) (eql c :float)) a))
		((eql op 'dot)
			(and (= n 2) (shader-dim a) (eql a b) :float))
		((eql op 'cross)
			(and (= n 2) (eql a :vec3) (eql b :vec3) a))
		((eql op 'length)
			(and (= n 1) (sh-float? a) :float))
		((eql op 'normalize)
			(and (= n 1) (shader-dim a) a))
		((eql op 'reflect)
			(and (= n 2) (shader-dim a) (eql a b) a))
		;the color of a picture at a place, the place a vec2
		((eql op 'texture)
			(and (= n 2) (eql a :texture) (eql b :vec2) :vec4))
		;how far the frame is moved, a part of a pixel
		((eql op 'jitter)
			(and (= n 0) :vec2))))

(defun sh-swizzle (name type form)
	;component indices of a swizzle like :xyz or :rgb
	(defq d (shader-dim type) idxs (map! (# (cond
					((defq i (find %0 "xyzw")) i)
					((defq i (find %0 "rgba")) i)
					((sh-err "unknown component" form)))) (list name) 1))
	(unless d (sh-err "components of a value that is not a vector" form))
	(unless (<= 1 (length idxs) 4) (sh-err "wrong number of components" form))
	(unless (every (# (< %0 d)) idxs) (sh-err "component out of range" form))
	idxs)

(defun sh-decimal (form)
	;a number with a point, 0.5, is a 16.16 fixed to the Lisp reader, good to
	;4 decimal places, so that is what it is rounded to. One that needs more
	;is a float, 3.1415927f, its own digits, or if it is to have more than a
	;float has, for the CPU, a str, taken as it stands
	(cond
		((str? form)
			(unless (and (nempty? form) (every (# (find %0 "0123456789.-")) form)
					(<= (length (split form ".")) 2) (not (find "-" (rest form))))
				(sh-err "not a number" form))
			(if (find "." form) form (cat form ".0")))
		;a float, or a double shared with Lisp: every back end reads 1.0e-6
		((double? form)
			(unless (find (last (defq text (most (str form)))) "0123456789") (sh-err "not a number" form))
			text)
		;the whole apart from the rest, a fixed of a big number times 10000 is
		;past what it can hold
		(:t (defq whole (n2i (abs form)) n (+ (* whole 10000) (n2i (+ (* (- (abs form) (n2q whole)) 10000.0) 0.5))))
			(cat (if (< form 0) "-" "") (str (/ n 10000)) "."
				(pad (str (% n 10000)) 4 "0000")))))

(defun sh-shared (form)
	; (sh-shared form)
	;the names of a (defq) outside any function, as Lisp has them, for a file
	;that is imported by both: each a number, whole an int and with a point a
	;float, that may be worked out of the names before it
	(unless (and (> (length form) 1) (odd? (length form))) (sh-err "wrong number of args, a name then its value, in pairs" form))
	(each (lambda ((field expr))
			(unless (and (sym? field) (starts-with "+" field)) (sh-err "a number shared with Lisp has a name that begins with +" form))
			(if (sh-find field) (sh-err "name is already in use" form))
			(bind (first (defq had (sh-shares))) (second had))
			(unless (or (num?? (defq val (eval expr))) (fixed? val)) (sh-err "a number shared with Lisp is whole, or has a point" form))
			(push syms (if (fixed? val) (list field :float :enum (sh-decimal val)) (list field :int :enum val))))
		(partition (slice form 1 -1) 2)))

(defun sh-expr (form)
	;an expression, checked and typed. One can have others in it to any
	;depth, and no function here calls itself: what is still to be done is
	;a list, the next thing last, an expression or the making of one whose
	;args are done, and what has been made so far is another
	(defq stack (list (list :expr form)) vs (list))
	(while (defq item (pop stack))
		(bind '(kind form &optional op f) item)
		(case kind
			(:swz (defq arg (pop vs) idxs (sh-swizzle op (first arg) form))
				(push vs (list (sh-vec (length idxs)) :swz idxs arg)))
			(:user (defq n (dec (length form)) args (slice vs (- (length vs) n) -1))
				(times n (pop vs))
				(unless (and (= (length args) (length (third f)))
						(every (# (eql (first %0) (second %1))) args (third f)))
					(sh-err "wrong args to function" form))
				;a matrix is never in registers, so is not handed on
				(if (or (eql (second f) :mat4) (some (# (eql (second %0) :mat4)) (third f)))
					(sh-err "a function with a matrix is for Lisp to call" form))
				(push vs (list (second f) :user op args)))
			(:op (defq n (dec (length form)) args (slice vs (- (length vs) n) -1))
				(times n (pop vs))
				(unless (defq type (sh-op-type op (map (const first) args)))
					(sh-err "wrong types" form))
				(push vs (list type :op op args)))
			(:t (cond
					((double?? form) (sh-err "a double, a shader's numbers are floats, 0.5f or 0.5" form))
					((fixed? form) (push vs (list :float :lit (sh-decimal form))))
					;an int is 32 bits, one written as its bits, 0xff000000, is
					;taken as them
					((num? form)
						(unless (<= -0x80000000 form 0xffffffff) (sh-err "int out of range" form))
						(push vs (list :int :lit (if (> form 0x7fffffff) (- form 0x100000000) form))))
					((eql form :t) (push vs (list :bool :lit :t)))
					((eql form :nil) (push vs (list :bool :lit :nil)))
					((and (str? form) (not (sym? form))) (push vs (list :float :lit (sh-decimal form))))
					((sym? form)
						(unless (defq e (sh-find form)) (sh-err "unknown name" form))
						(enum-bind +known e type kind)
						(unless type (sh-err "an if or progn each way of which leaves gives no value" form))
						(and const_only (not (find kind '(:const :enum)))
							(sh-err "not a constant" form))
						(push vs (case kind
								(:enum (list type :lit (elem-get e +known_val)))
								(:texture (list :texture :tex form (elem-get e +known_val)))
								(:buffer (list (if (eql type :float) :fbuf :ibuf) :buf form (elem-get e +known_val)))
								(:t (list type :var form kind)))))
					((nand (list? form) (nempty? form) (sym? (defq op (first form))))
						(sh-err "not an expression" form))
					((eql (first op) ":")
						(unless (= (length form) 2) (sh-err "wrong number of args" form))
						(push stack (list :swz form op) (list :expr (second form))))
					;(neg x) is (- x), as Lisp has it
					((eql op 'neg)
						(unless (= (length form) 2) (sh-err "wrong number of args" form))
						(push stack (list :expr (list '- (second form)))))
					((find op '(if progn cond when))
						(sh-err "an if or progn gives a value only in the body of a function" form))
					((defq f (sh-func op))
						(if const_only (sh-err "not a constant" form))
						;the args are done first, in order, the first is put on last
						(push stack (list :user form op f))
						(each! (# (push stack (list :expr %0))) (list form) -1 1))
					((sh-op? op)
						(push stack (list :op form op))
						(each! (# (push stack (list :expr %0))) (list form) -1 1))
					((sh-err "unknown function" form))))))
	(first vs))

(defun sh-const-int (form)
	;a loop bound, an int literal or an int constant
	(defq e (sh-expr form))
	(unless (and (eql (first e) :int)
			(or (eql (second e) :lit) (eql (last e) :const)))
		(sh-err "loop bound is not a constant int" form))
	e)

(defun sh-pairs (form)
	(defq args (rest form))
	(if (or (empty? args) (odd? (length args)))
		(sh-err "wrong number of args" form))
	(partition args 2))

(defun sh-tails (form head &optional strict)
	; (sh-tails form head [strict]) -> form
	;the last form of what gives a value is that value, as in Lisp, and so
	;for the last form of each arm of an if that is last, and of a progn
	;that is last: each such form made the statement (head ... form), a
	;(return form) or a (setq name form). An arm can be an if again. Each
	;form that is to be looked at is a place, a list and where in it, on a
	;list of those still to do. strict, every way through must give a
	;value or leave: an if with no else, an empty progn, a when, a for or
	;a statement that sets something, last, is refused
	(defq top (list form) todo (list (list top 0)))
	(while (defq spot (pop todo))
		(bind '(held idx) spot)
		(defq form (elem-get held idx))
		(cond
			((nand (list? form) (nempty? form))
				(elem-set held idx (cat head (list form))))
			((eql (first form) 'if)
				(cond
					((and strict (/= (length form) 4))
						(sh-err "an if that gives a value has an else" form))
					((<= 3 (length form) 4)
						(elem-set held idx (defq arms (cat form)))
						(each! (lambda (&ignore) (push todo (list arms (!)))) (list arms) 2))))
			((eql (first form) 'progn)
				(cond
					((> (length form) 1)
						(elem-set held idx (defq arms (cat form)))
						(push todo (list arms (dec (length arms)))))
					(strict (sh-err "an empty progn gives no value" form))))
			((find (first form) '(break return)))
			((find (first form) '(defq setq when for elem-set))
				(if strict (sh-err "gives no value" form)))
			((elem-set held idx (cat head (list form))))))
	(first top))

(defun sh-tail (form)
	;the last form of a function is its value, as in Lisp, so if it is not
	;a statement it is returned. The back ends still see a return, they are
	;statement languages
	(sh-tails form '(return)))

(defun sh-zero (type)
	;a value of a type to start a local at, a vector of one 0.0
	(case type
		(:int (list :int :lit 0))
		(:bool (list :bool :lit :nil))
		(:float (list :float :lit "0.0"))
		(:t (list type :op (elem-get *sh_ctors* (- (shader-dim type) 2)) (list (list :float :lit "0.0"))))))

(defun sh-lift (form out)
	; (sh-lift form out) -> :nil | (form ...)
	;an if or a progn in an expr of a statement gives its value there, as
	;in Lisp, a cond too, made ifs. The statement is made statements that
	;do the same: that form first, its value put in a local, then the
	;statement with the local where the form was. The local is new, a name
	;no source can have, given its type by the first value put in it,
	;(sh-stmt), and its defq is onto out now, before them. A (return form)
	;or a (setq name form) is the form, each of its values returned or set
	;as it comes, no local. A defq or a setq of more than one pair is made
	;one of each first, as a later pair can use an earlier. Each expr is
	;looked through, the first such form in the order they are worked out
	;taken: the others are taken as the statements are done in turn.
	;:nil if there is none
	(when (and (list? form) (nempty? form))
		(defq op (first form) n (length form) todo (list) found :nil)
		(cond
			((find op '(defq setq)) (each! (lambda (&ignore) (if (even? (!)) (push todo (list form (!))))) (list form) -1 2))
			((find op '(if when return)) (if (> n 1) (push todo (list form 1))))
			((eql op 'elem-set) (if (= n 4) (push todo (list form 3) (list form 2)))))
		(while (and (not found) (defq spot (pop todo)))
			(bind '(held idx) spot)
			(and (list? (defq e (elem-get held idx))) (nempty? e) (sym? (defq head (first e)))
				(cond
					((find head '(if progn cond)) (setq found spot))
					((find head '(when for defq setq break return elem-set))
						(sh-err "gives no value" e))
					((each! (lambda (&ignore) (push todo (list e (!)))) (list e) -1 1)))))
		(when found
			(bind '(held idx) found)
			(defq e (elem-get held idx))
			(cond
				((and (find op '(defq setq)) (> n 3))
					(map (# (list op (first %0) (second %0))) (partition (rest form) 2)))
				((and (eql held form) (eql op 'return))
					(list (sh-tails e '(return) :t)))
				((and (eql held form) (eql op 'setq) (sym? (second form)))
					(list (sh-tails e (list 'setq (second form)) :t)))
				(:t (defq name (sym (cat "_v" (str (++ lifts)))) node (list :defq name :nil))
					(push syms (list name :nil :local node))
					(push out node)
					(elem-set held idx name)
					(list (sh-tails e (list 'setq name) :t) form))))))

(defun sh-stmt (form out frames)
	;a statement, checked and typed, onto out. One that has blocks in it
	;does not do them, a function that calls itself has no stack to spare.
	;It leaves each on frames for (sh-block) to do next, with what is to
	;be made of it when it is done
	(unless (and (list? form) (nempty? form)) (sh-err "not a statement" form))
	(defq op (first form) n (dec (length form)))
	(cond
		((eql op 'defq)
			(each (lambda ((name val))
					(sh-name name form)
					(defq e (sh-expr val))
					(if (eql (first e) :texture) (sh-err "a texture is only for (texture name uv)" form))
					(if (find (first e) '(:fbuf :ibuf)) (sh-err "a buffer is only for (elem-get buf i)" form))
					(push syms (list name (first e) :local))
					(push out (list :defq name e))) (sh-pairs form)))
		((eql op 'setq)
			(each (lambda ((name val))
					(defq idxs :nil e (sh-expr val))
					(and (list? name) (= (length name) 2)
						(setq idxs (first name) name (second name)))
					(unless (and (sym? name) (defq v (sh-find name)))
						(sh-err "unknown name" form))
					(unless (find (elem-get v +known_kind) '(:local :param :varying))
						(sh-err "can only set a local, a parameter or a varying" form))
					(if (eql (elem-get v +known_kind) :varying) (setq sets_varying :t))
					;a local made for a value, (sh-lift), takes the type of the
					;first put in it, its defq given a value of that type
					(unless (elem-get v +known_type)
						(unless (find (first e) '(:float :int :bool :vec2 :vec3 :vec4))
							(sh-err "an if or progn gives a number, a bool or a vector" form))
						(elem-set v +known_type (first e))
						;its (:defq name expr)
						(elem-set (elem-get v +known_val) -2 (sh-zero (first e))))
					(cond
						(idxs
							(setq idxs (sh-swizzle idxs (elem-get v +known_type) form))
							(unless (and (eql (first e) (sh-vec (length idxs)))
									(= (length (unique idxs)) (length idxs)))
								(sh-err "wrong types" form))
							(push out (list :setsw name idxs e)))
						((eql (first e) (elem-get v +known_type))
							(push out (list :setq name e)))
						((sh-err "wrong types" form)))) (sh-pairs form)))
		((find op '(if when))
			(unless (if (eql op 'if) (<= 2 n 3) (>= n 2))
				(sh-err "wrong number of args" form))
			(defq e (sh-expr (second form)))
			(unless (eql (first e) :bool) (sh-err "test is not a bool" form))
			(push frames (if (eql op 'if)
					(list (list (third form)) 0 (list) (length syms)
						(list :then e out (if (= n 3) (list (last form)))))
					(list (slice form 2 -1) 0 (list) (length syms) (list :then e out :nil)))))
		((eql op 'progn)
			(push frames (list (rest form) 0 (list) (length syms) (list :progn out))))
		((eql op 'for)
			(unless (and (>= n 1) (list? (defq head (second form)))
					(= (length head) 3))
				(sh-err "wrong loop header" form))
			(defq name (first head) mark (length syms)
				start (sh-const-int (second head)) end (sh-const-int (third head)))
			(sh-name name form)
			(push syms (list name :int :loop))
			(++ loop_depth)
			(push frames (list (slice form 2 -1) 0 (list) (length syms)
					(list :for out name start end mark))))
		((eql op 'break)
			(unless (and (= n 0) (> loop_depth 0)) (sh-err "break outside a loop" form))
			(push out (list :break)))
		((eql op 'return)
			(cond
				;the main of a kernel leaves early with nothing
				((eql ret_type :void)
					(unless (= n 0) (sh-err "a kernel's main returns nothing" form))
					(push out (list :return)))
				(:t (unless (= n 1) (sh-err "wrong number of args" form))
					(defq e (sh-expr (second form)))
					(unless (eql (first e) ret_type) (sh-err "wrong return type" form))
					(push out (list :return e)))))
		((eql op 'elem-set)
			;a value into an element of a buffer the kernel writes
			(unless (= n 3) (sh-err "wrong number of args" form))
			(unless (and (sym? (defq name (second form))) (defq v (sh-find name)) (eql (elem-get v +known_kind) :buffer))
				(sh-err "not a buffer" form))
			(unless (eql (elem-get v +known_access) :write) (sh-err "a buffer the kernel only reads" form))
			(defq i (sh-expr (third form)) e (sh-expr (elem-get form 3)))
			(unless (and (eql (first i) :int) (eql (first e) (elem-get v +known_type))) (sh-err "wrong types" form))
			(push out (list :elemset name i e)))
		((sh-err "unknown statement" form))))

(defun sh-block (forms)
	;statements in a scope of their own. A block can have blocks in it, and
	;they are done here one at a time, with a list as the stack of those
	;that are part done, as (flatten) does it. A frame is a block: its
	;forms, how far through them it is, its statements so far, how long
	;syms was when it began, and what is to be made of it when it is done
	(defq result :nil frames (list (list forms 0 (list) (length syms) (list :top))))
	(while (nempty? frames)
		(bind '(forms i out mark made) (defq frame (last frames)))
		(cond
			((and (< i (length forms)) (defq lifted (sh-lift (elem-get forms i) out)))
				;its next statement had a form in it that gives a value,
				;the statements that do the same in its place
				(elem-set frame 0 (cat (slice forms 0 i) lifted (slice forms (inc i) -1))))
			((< i (length forms))
				;its next statement, which may leave a block on frames
				(elem-set frame 1 (inc i))
				(sh-stmt (elem-get forms i) out frames))
			(:t ;the block is done, its names go, and it is put where it belongs
				(pop frames)
				(setq syms (slice syms 0 mark))
				(case (first made)
					(:top (setq result out))
					(:then (bind '(& e into other) made)
						;the one arm of an if. The other is done next, if it has one
						(if other
							(push frames (list other 0 (list) (length syms) (list :else e into out)))
							(push into (list :if e out (list)))))
					(:else (bind '(& e into arm) made)
						(push into (list :if e arm out)))
					(:progn (each (# (push (second made) %0)) out))
					(:for (bind '(& into name start end was) made)
						(-- loop_depth)
						(setq syms (slice syms 0 was))
						(push into (list :for name start end out)))))))
	result)

(defun sh-cond-if (form)
	;a cond as ifs: the first test's forms a progn, else an if of the next,
	;and so on, a :t clause, which must be the last, the else of them all
	(defq clauses (rest form) out :nil)
	(if (empty? clauses) (sh-err "a cond with no clauses" form))
	(reach (lambda (clause)
			(unless (and (list? clause) (> (length clause) 1))
				(sh-err "a cond clause is (test form ...)" form))
			(defq body (cat '(progn) (rest clause)))
			(setq out (cond
				((eql (first clause) :t)
					(if out (sh-err "the :t clause of a cond is its last" form))
					body)
				(out (list 'if (first clause) body out))
				((list 'if (first clause) body)))))
		clauses)
	out)

(defun sh-cond (forms)
	; (sh-cond forms) -> forms
	;each cond in the forms, at any depth, made the ifs it is, so a back
	;end sees only ifs. A walk, a place at a time, each form it goes into a
	;copy, as the source may be a constant
	(defq top (cat forms) todo (list))
	(each! (lambda (&ignore) (push todo (list top (!)))) (list top))
	(while (defq spot (pop todo))
		(bind '(held idx) spot)
		(when (and (list? (defq form (elem-get held idx))) (nempty? form))
			(if (eql (first form) 'cond) (setq form (sh-cond-if form)))
			(elem-set held idx (defq copy (cat form)))
			(each! (lambda (&ignore) (push todo (list copy (!)))) (list copy) 1)))
	top)

(defun sh-returns? (block)
	;does every path through the block end at a return ? The arms of an
	;if that is last are blocks to ask it of in turn, on a list
	(defq stack (list block) all :t)
	(while (and all (defq block (pop stack)))
		(cond
			((empty? block) (setq all :nil))
			(:t (case (first (defq s (last block)))
					(:return)
					(:if (push stack (third s) (last s)))
					(:t (setq all :nil))))))
	all)

(defun sh-fold (node fnc)
	; (sh-fold node fnc) -> value
	;what a back end makes of an expression, from the bottom up. fnc is
	;(lambda (node args) ...) -> value, called for each node with what was
	;made of those under it, in order. A back end's own function for an
	;expression then calls nothing that calls it, the walk is here, with a
	;list as the stack of what is still to do, as (flatten) does it
	(defq stack (list (list node :nil)) vs (list))
	(while (defq item (pop stack))
		(bind '(node done) item)
		(defq kids (case (second node) (:swz (list (last node))) ((:user :op) (last node)) (:t '())))
		(cond
			((or done (empty? kids))
				(defq n (length kids) args (slice vs (- (length vs) n) -1))
				(times n (pop vs))
				(push vs (fnc node args)))
			(:t (push stack (list node :t))
				(each! (# (push stack (list %0 :nil))) (list kids) -1 0))))
	(first vs))

(defun sh-text-block (block indent type name expr)
	; (sh-text-block block indent type name expr)
	;the lines of a block, for a back end of C like text, onto the lines
	;of whoever calls. type, name and expr are the back end's own, of a
	;type, a name and an expression. An if and a for have blocks in them:
	;what is still to come is a list, the next thing last, a statement and
	;how far in it is, or a line that closes what was opened before it
	(defq stack (rmap (# (list :stmt %0 indent)) block))
	(while (defq item (pop stack))
		(bind '(kind p0 &optional indent) item)
		(cond
			((eql kind :line) (push lines p0))
			(:t (defq tab (pad "" indent "\t\t\t\t\t\t\t\t\t\t\t\t\t\t\t\t"))
				(bind '(tag &optional a b c d) p0)
				(case tag
					(:defq (push lines (cat tab (type (first b)) " " (name a) " = " (expr b) ";")))
					(:setq (push lines (cat tab (name a) " = " (expr b) ";")))
					(:setsw (push lines (cat tab (name a) "."
								(apply (const cat) (map (# (elem-get "xyzw" %0)) b)) " = " (expr c) ";")))
					(:if (push lines (cat tab "if (" (expr a) ")") (cat tab "{"))
						(when (nempty? c)
							(push stack (list :line (cat tab "}")))
							(reach (# (push stack (list :stmt %0 (inc indent)))) c)
							(push stack (list :line (cat tab "{")) (list :line (cat tab "else"))))
						(push stack (list :line (cat tab "}")))
						(reach (# (push stack (list :stmt %0 (inc indent)))) b))
					(:for (defq i (name a))
						(push lines (cat tab "for (int " i " = " (expr b) "; " i " < " (expr c) "; " i "++)")
							(cat tab "{"))
						(push stack (list :line (cat tab "}")))
						(reach (# (push stack (list :stmt %0 (inc indent)))) d))
					(:break (push lines (cat tab "break;")))
					(:elemset (push lines (cat tab (name a) "[" (expr b) "] = " (expr c) ";")))
					(:return (push lines (cat tab (if a (cat "return " (expr a)) "return") ";"))))))))

(defun sh-literal (type val form)
	;default, min or max of an input
	(cond
		((not val) (if (eql type :float) 0.0 0))
		((eql type :int)
			(if (or (fixed? val) (not (num? val))) (sh-err "wrong input value" form))
			val)
		((and (eql type :float) (or (fixed?? val) (float?? val))) val)
		((sh-err "wrong input value" form))))

(defun shader-key (text)
	; (shader-key text) -> str
	;what a source is known by, a hash of it. The native code made from a
	;source is kept under its key, so a source that has been met before
	;is found again without a line of it being read
	(apply (const cat) (map! (# (byte-to-hex-str (code %0))) (list (sha256 text)) 0 16)))

(defun shader-make (files)
	; (shader-make files) -> str
	;which make of a back end this is, a hash of the files it is written
	;in, 8 hex digits. It is part of the name of all that a back end
	;keeps, so that a change to the back end is a change of name, and
	;what the old one made is not found. Worked out once by a task.
	(memoize (str files)
		(slice (shader-key (apply (const cat) (map (# (ifn (load %0) "")) files))) 0 8) 11))

(defun shader-sweep (letters makes)
	; (shader-sweep letters makes) -> :t
	;what a back end keeps in lib/gpu/jit/ is named a letter of its own,
	;its make, 8 hex digits, and then the program. Kept by another make
	;it is never found again, so it goes: every file of these letters
	;whose make is not one of these is removed. Once for a task for each
	;set of makes, the first time it is asked
	(memoize (cat letters (join makes " "))
		(progn
			(defq folder (cat (load-path) "lib/gpu/jit/"))
			(each! (lambda (name kind)
					(and (eql kind "f") (> (length name) 9) (find (first name) letters)
						(notany (# (eql (slice name 1 9) %0)) makes)
						(pii-remove (cat folder name))))
				(dir-list folder))
			:t) 11))

;a kernel that is the product of two matrices, (defproduct work count), says so and not how: (left block line k) gives
;four numbers of a line of the one from k on, (right block row k) four of a row of the other, and (place block line row)
;where in that buffer the sum over count of them all goes, less than 0 nowhere. (wanted block), if there is one, says if
;any of a block goes anywhere, so that one of which none does costs nothing. A block is so many lines by so many
;rows, and the kernel is run over all the sums of its blocks. Here it is made a main as any other, a sum an index, which
;every back end takes, and a back end that has a quicker way goes by the three. (upto block), if there is one, says how
;many of the count there are of those two: the rest is nothing, and is not gone through. (start block line row), if there is one, is
;what a sum begins with, a :float. Its blocks are of +product_few
;lines by +product_rows, as most often no more lines than that are by the same rows.
;
;(defproduct work count :bytes lines_in bytes_in) is of a few lines by a matrix of bytes, its blocks +product_few by
;+product_few, so that there are enough of them for all of a GPU, and with :many after that it is of many lines, its blocks
;+product_many of them by +product_rows. It says where things are, so that they can be read many
;at a time: (left block line) where in that buffer of floats a line is, all the lines of a block as far apart as its first
;two, (right block row) where in that buffer of ints a row's bytes are, four to an int. What a byte stands for is a scale
;times it and a bias, of the run of +product_run it is in, and (scale block row) and (bias block row) say where in the same
;buffer those of a row's first run are, one run after another: each is the top half of a float, two to an int, so where is
;counted in halves. The rows of a block are as far apart in each as its first two. All the lines and rows there could be are
;read, if (place) has a use for them or not. (lines block), if there is one, says how many lines of a block there are: with
;many, those after them cost little, and a few that are no more than two, which are then the first two, are done a way of
;their own that is quicker, in which lines need not be as far apart. With many, (beside block), if there is one, says how
;many blocks there are before this one of the same lines by the rows before its own, which are a whole number of
;+product_beside in all: a GPU may then do some of those of few lines as one
(defq +product_few 8 +product_many 64 +product_rows 32 +product_beside 4
	;a length is a whole number of these
	+product_run 64)

(defun sh-product-main (buffer wants upto start lines rows)
	;the main of a product that puts its sums in that buffer, of all its blocks or of those wanted, its names ones that a
	;source is not likely to have
	(defq size (* lines rows) line_mask (dec lines) row_mask (dec rows))
	`(defun main :void (:int product_i)
		(defq product_block (/ product_i ,size) product_line (logand (/ product_i ,rows) ,line_mask)
			product_row (logand product_i ,row_mask) product_at -1 product_sum 0.0)
		(when ,(if wants '(wanted product_block) :t) (setq product_at (place product_block product_line product_row)))
		(when (>= product_at 0)
			~(if start '((setq product_sum (start product_block product_line product_row))) '())
			(for (product_k 0 :product_fours)
				~(if upto '((when (>= (* product_k 4) (upto product_block)) (break))) '())
				(setq product_sum (+ product_sum (dot (left product_block product_line (* product_k 4)) (right product_block product_row (* product_k 4))))))
			(elem-set ,buffer product_at product_sum))))

(defun sh-product-bytes? (form)
	;is that a (defproduct) by a matrix of bytes
	(and (<= 6 (length form) 7) (eql (elem-get form 3) :bytes) (or (= (length form) 6) (eql (last form) :many))))

(defun sh-product-block (form)
	; (sh-product-block form) -> (lines rows)
	;how big a block of a (defproduct) is
	(cond ((not (sh-product-bytes? form)) (list +product_few +product_rows)) ((eql (last form) :many) (list +product_many +product_rows))
		((list +product_few +product_few))))

(defun sh-product-bytes-main (form wants)
	;the main of that one
	(bind '(buffer count & lines_in bytes_in &ignore) (slice form 1 -1))
	(bind '(lines rows) (sh-product-block form))
	(defq size (* lines rows) line_mask (dec lines) row_mask (dec rows))
	`(defun main :void (:int product_i)
		(defq product_block (/ product_i ,size) product_line (logand (/ product_i ,rows) ,line_mask)
			product_row (logand product_i ,row_mask) product_at -1 product_sum 0.0)
		(when ,(if wants '(wanted product_block) :t) (setq product_at (place product_block product_line product_row)))
		(when (>= product_at 0)
			(defq product_x (left product_block product_line) product_b (right product_block product_row))
			(for (product_g 0 :product_runs)
				(defq product_s (+ (scale product_block product_row) product_g) product_s2 (elem-get ,bytes_in (>> product_s 1))
					product_l (+ (bias product_block product_row) product_g) product_l2 (elem-get ,bytes_in (>> product_l 1))
					product_much (* (bits-float (if (= (logand product_s 1) 0) (<< product_s2 16) (logand product_s2 0xffff0000))) 255.0)
					product_lean (vec4 (bits-float (if (= (logand product_l 1) 0) (<< product_l2 16) (logand product_l2 0xffff0000)))))
				(for (product_k 0 ,(/ +product_run 4))
					(defq product_n (+ (* product_g ,(/ +product_run 4)) product_k) product_v (+ product_x (* product_n 4)))
					(setq product_sum (+ product_sum (dot (+ (* (unpack-unorm (elem-get ,bytes_in (+ product_b product_n))) product_much) product_lean)
						(vec4 (elem-get ,lines_in product_v) (elem-get ,lines_in (+ product_v 1)) (elem-get ,lines_in (+ product_v 2)) (elem-get ,lines_in (+ product_v 3))))))))
			(elem-set ,buffer product_at product_sum))))

;a kernel each of whose indices is a run of numbers that are changed together, (defturns run count) or (defturns run count
;told): a sum is made over all of them, each is changed by that, and so on by turns. It gives (place i) where in the buffer
;run its numbers are, (term i t four k by) a :vec2 of what is added up when t turns are done, of four of them from k on,
;(change i t sum) a :vec2 of what that sum comes to, and (next i t four k by change) what the four are after that turn. If
;there are, (by i t k) is four numbers that turn t goes by, which are read the once for +turns_team runs, so have to be the
;same for those, else they are 0, (had i k) is what four are to begin with, else what is there, (kept i) where in run those go as well, (turns i) how
;many turns there are, else one, and (tell i t) where in the buffer told the first of the sum after t turns goes, less than 0
;nowhere. Here it is a main as any other, which has the numbers in the buffer from turn to turn. On a GPU that has sums
;over threads they are in the registers of a few, and no thread waits for the memory but to begin with
(defq +turns_most 65536 +turns_lanes 32 +turns_team 4
	+turns_wants (cat "a run of turns has (place i) an :int, (term i t four k by) and (change i t sum) a :vec2, and (next i t four k by change) "
		"a :vec4, and may have (by i t k) and (had i k) a :vec4, and (kept i), (turns i) and (tell i t) an :int"))

(defun sh-turns-team (count)
	;how many runs go together there: short ones fill a thread's registers by a few
	(if (<= count (* +turns_lanes 4)) +turns_team 1))

(defun sh-turns? (product)
	;is what (shader-product) says of a kernel that is runs of numbers
	(and (> (length product) 4) (eql (elem-get product 4) :turns)))

(defun sh-turns-main (form has)
	;the main of that one, of those of its functions that there are, (has name)
	(bind '(& buffer count &optional told) form)
	(each (# (unless (has %0) (sh-err +turns_wants %0))) (cat '(place term change next) (if told '(tell) '())))
	(defq four `(vec4 (elem-get ,buffer turns_x) (elem-get ,buffer (+ turns_x 1)) (elem-get ,buffer (+ turns_x 2)) (elem-get ,buffer (+ turns_x 3)))
		by (lambda (turn) (if (has 'by) `(by turns_i ,turn (* turns_k 4)) '(vec4 0.0)))
		sets (lambda (at) `((elem-set ,buffer ,at (:x turns_four)) (elem-set ,buffer (+ ,at 1) (:y turns_four))
			(elem-set ,buffer (+ ,at 2) (:z turns_four)) (elem-set ,buffer (+ ,at 3) (:w turns_four)))))
	`(defun main :void (:int turns_i)
		(defq turns_at (place turns_i) turns_all ,(if (has 'turns) '(turns turns_i) 1) turns_sum (vec2 0.0))
		(for (turns_k 0 :turns_fours)
			(defq turns_x (+ turns_at (* turns_k 4)) turns_four ,(if (has 'had) '(had turns_i (* turns_k 4)) four))
			~(if (has 'had) (sets 'turns_x) '())
			~(if (has 'kept) (sets '(+ (kept turns_i) (* turns_k 4))) '())
			(setq turns_sum (+ turns_sum (term turns_i 0 turns_four (* turns_k 4) ,(by 0)))))
		(for (turns_t 0 ,+turns_most)
			~(if told `((defq turns_to (tell turns_i turns_t)) (if (>= turns_to 0) (elem-set ,told turns_to (:x turns_sum)))) '())
			(when (>= turns_t turns_all) (break))
			(defq turns_change (change turns_i turns_t turns_sum))
			(setq turns_sum (vec2 0.0))
			(for (turns_k 0 :turns_fours)
				(defq turns_x (+ turns_at (* turns_k 4)) turns_four (next turns_i turns_t ,four (* turns_k 4) ,(by 'turns_t) turns_change))
				~(sets 'turns_x)
				(setq turns_sum (+ turns_sum (term turns_i (+ turns_t 1) turns_four (* turns_k 4) ,(by '(+ turns_t 1)))))))))

(defun shader-compile (forms &optional head_only)
	; (shader-compile forms [head_only]) -> program
	;with head_only only what a caller of a ready made function needs is
	;taken, the inputs, the attrs and varyings, the kind, and what each
	;function gives and takes. No body is read or checked, and the consts
	;and globals are :lazy. (shader-full) reads the rest when it is wanted.
	(defq syms (list) funcs (list) inputs (list) consts (list) globals (list)
		attrs (list) instances (list) varyings (list) textures (list) mips 0 seen :nil reversed :nil exact :nil product :nil buffers (list) sets_varying :nil
		const_only :nil ret_type :nil loop_depth 0 lifts 0)
	(when (defq form (some (# (if (list? %0) (if (eql (first %0) 'defproduct) %0))) forms))
		;it goes before the first of the functions, as they go by the size of its blocks, and may be of an import
		(defq others (filter (# (nql %0 form)) forms) at (some (# (if (list? %0) (if (eql (first %0) 'defun) (!)))) others))
		(defq start (some (# (if (list? %0) (and (eql (first %0) 'defun) (eql (second %0) 'start)))) forms)
			upto (some (# (if (list? %0) (and (eql (first %0) 'defun) (eql (second %0) 'upto)))) forms) wants (some (# (if (list? %0) (and (eql (first %0) 'defun) (eql (second %0) 'wanted)))) forms))
		(setq forms (cat (slice others 0 at) (list form) (slice others at -1) (list (if (sh-product-bytes? form) (sh-product-bytes-main form wants)
				(apply (const sh-product-main) (cat (list (second form) wants upto start) (sh-product-block form))))))))
	(when (defq form (some (# (if (list? %0) (if (eql (first %0) 'defturns) %0))) forms))
		(defq others (filter (# (nql %0 form)) forms) at (some (# (if (list? %0) (if (eql (first %0) 'defun) (!)))) others))
		(setq forms (cat (slice others 0 at) (list form) (slice others at -1)
			(list (sh-turns-main form (lambda (fn) (some (# (if (list? %0) (and (eql (first %0) 'defun) (eql (second %0) fn)))) others)))))))
	(each (lambda (form)
			;a big one takes a while, the node's other tasks have their turns
			(task-slice)
			(unless (and (list? form) (nempty? form)) (sh-err "not a declaration" form))
			(defq op (first form) n (dec (length form)) name (second form))
			(cond
				;an import is read in its place before this, (shader-text)
				((eql op 'import))
				((find op '(enums bits)) (unless head_only (sh-enums form)))
				((eql op 'defq) (unless head_only (sh-shared form)))
				((eql op 'definput)
					;the type, then the names of that type, or one name and its
					;default, and the least and most it may be
					(unless (>= n 2) (sh-err "wrong number of args" form))
					(unless (find (defq type name) *sh_input_types*)
						(sh-err "wrong input type" form))
					(defq rest (slice form 2 -1))
					(cond
						((every (# (and (sym? %0) (not (starts-with ":" %0)))) rest)
							(each (lambda (name)
									(sh-name name form)
									(push inputs (list name type (sh-literal type :nil form) :nil :nil))
									(push syms (list name type :input)))
								rest))
						(:t (unless (<= (length rest) 4) (sh-err "wrong number of args" form))
							(bind '(name &optional val lo hi) rest)
							(sh-name name form)
							(and (> (shader-size type) 1) val
								(sh-err "a vector or matrix input has no default" form))
							(push inputs (list name type (sh-literal type val form)
									(if lo (sh-literal type lo form)) (if hi (sh-literal type hi form))))
							(push syms (list name type :input)))))
				((find op '(defattr definstance defvarying))
					;the type, then the names of that type, each in turn: an
					;instance's is read as an attr is, and comes after them all
					(unless (>= n 2) (sh-err "wrong number of args, a type then its names" form))
					(unless (find (defq type name) *sh_vertex_types*)
						(sh-err "wrong type, a float or a vector" form))
					(each! (lambda (name)
							(sh-name name form)
							(push (case op (defattr attrs) (definstance instances) (:t varyings)) (list name type))
							(push syms (list name type (if (eql op 'defvarying) :varying :attr))))
						(list form) 2 -1))
				((eql op 'deftexture)
					;a picture the shader reads from, with (texture name uv). It
					;is given beside the inputs, and is not one: it is no number.
					;:mip after the name, it is read filtered, (shader-texture-mips).
					;No more than the host binds to a pair
					(unless (or (= n 1) (and (= n 2) (eql (third form) :mip))) (sh-err "wrong number of args" form))
					(sh-name name form)
					(if (>= (length textures) +shader_textures_most) (sh-err "too many textures" form))
					(if (= n 2) (setq mips (logior mips (<< 1 (length textures)))))
					(push syms (list name :texture :texture (length textures)))
					(push textures (list name)))
				((eql op 'defseen)
					;a pixel shader seen through, (shader-seen)
					(unless (= n 0) (sh-err "wrong number of args" form))
					(setq seen :t))
				((eql op 'defreversed)
					;a vertex shader whose depth is reversed, (shader-reversed)
					(unless (= n 0) (sh-err "wrong number of args" form))
					(setq reversed :t))
				((eql op 'defexact)
					;a pixel shader whose colour is a number, (shader-exact)
					(unless (= n 0) (sh-err "wrong number of args" form))
					(setq exact :t))
				((eql op 'defproduct)
					;a kernel that is a product, the buffer its sums go in, and how
					;many numbers each is of, (shader-product)
					(unless (or (= n 2) (sh-product-bytes? form)) (sh-err "wrong number of args" form))
					(if product (sh-err "a kernel is one product" form))
					(setq product :t)
					(unless head_only
						(unless (and (eql (second (defq e (sh-const-int (third form)))) :lit) (> (setq product (third e)) 0) (= (% product +product_run) 0))
							(sh-err "a product is of a whole number of 64s" form))
						;the size of a block is there by name
						(push syms (list :product_fours :int :enum (/ product 4)) (list :product_runs :int :enum (/ product +product_run)) (list (sym "+product_count") :int :enum product)
							(list (sym "+product_lines") :int :enum (first (sh-product-block form)))
							(list (sym "+product_rows") :int :enum (second (sh-product-block form))))
						(setq product (cat (list product name) (sh-product-block form) (if (sh-product-bytes? form) (slice form 4 6) '())))))
				((eql op 'defturns)
					;a kernel of runs of numbers, (shader-product): how many of them a group of threads has, by one
					(unless (<= 2 n 3) (sh-err "wrong number of args" form))
					(if product (sh-err "a kernel is one product" form))
					(setq product :t)
					(unless head_only
						(unless (and (eql (second (defq e (sh-const-int (third form)))) :lit) (> (setq product (third e)) 0) (= (% product (* +turns_lanes 4)) 0))
							(sh-err "a run is of a whole number of 128s" form))
						(push syms (list :turns_fours :int :enum (/ product 4)))
						(setq product (list product name (sh-turns-team product) 1 :turns (if (= n 3) (last form))))))
				((eql op 'defbuffer)
					;an array of a kernel, of 32 bit floats or ints, that it reads,
					;or reads and writes, given beside the inputs, or of a pixel
					;shader, that it reads
					(unless (= n 3) (sh-err "wrong number of args" form))
					(sh-name name form)
					(unless (find (defq type (third form)) '(:float :int)) (sh-err "a buffer is of :float or :int" form))
					(unless (find (defq access (elem-get form 3)) '(:read :write)) (sh-err "a buffer is :read or :write" form))
					(if (>= (length (filter (# (eql (third %0) access)) buffers)) +shader_buffers_most)
						(sh-err "too many buffers" form))
					(push syms (list name type :buffer (length buffers) access))
					(push buffers (list name type access)))
				((and head_only (find op '(defconst defglobal))))
				((and head_only (eql op 'defun))
					(unless (and (>= n 3) (list? (elem-get form 3))) (sh-err "wrong function header" form))
					(push funcs (list name (third form) (sh-params (elem-get form 3) form))))
				((find op '(defconst defglobal))
					;a name and its value, as many pairs as there are, as defq
					;has them, each in turn so a value can use the names before it
					(unless (and (>= n 2) (= (logand n 1) 0)) (sh-err "wrong number of args, a name then its value, in pairs" form))
					(each (lambda ((name expr))
							(sh-name name form)
							(setq const_only (eql op 'defconst))
							(defq e (sh-expr expr))
							(setq const_only :nil)
							(push (if (eql op 'defconst) consts globals) (list name (first e) e))
							(push syms (list name (first e) (if (eql op 'defconst) :const :global))))
						(partition (slice form 1 -1) 2)))
				((eql op 'defun)
					(unless (and (>= n 3) (list? (defq params (elem-get form 3))))
						(sh-err "wrong function header" form))
					(setq params (sh-params params form))
					(sh-name name form)
					;:void is the main of a kernel's, and no other function's
					(setq ret_type (if (and (eql name 'main) (eql (third form) :void)) :void (sh-type (third form) form)))
					(defq mark (length syms))
					(each (# (unless (and (list? %0) (= (length %0) 2))
								(sh-err "wrong parameter" form))
							(sh-name (first %0) form)
							(sh-type (second %0) form)
							(push syms (list (first %0) (second %0) :param))) params)
					(defq body (sh-cond (slice form 4 -1)))
					(and (nempty? body) (nql ret_type :void)
						(setq body (cat (slice body 0 -2) (list (sh-tail (last body))))))
					(defq block (sh-block body))
					(setq syms (slice syms 0 mark))
					(and (nql ret_type :void) (not (sh-returns? block)) (sh-err "function does not return" form))
					(push funcs (list name ret_type params block)))
				((sh-err "unknown declaration" form)))) forms)
	;main says which kind it is, a pixel shader's takes the frag coord, a
	;vertex shader's takes nothing. With no main it is functions for Lisp
	;to call
	;an instance's attrs after the vertex's
	(defq instance_count (length instances) attrs (cat attrs instances))
	;a kernel writes a buffer, or its main gives nothing
	(defq f (sh-func 'main) kernel (and (nempty? buffers) (or (some (# (eql (third %0) :write)) buffers) (and f (eql (second f) :void)))))
	(cond
		(kernel
			;a kernel, its main takes the index and gives nothing
			(unless (and f (eql (second f) :void) (lmatch? (map (const second) (third f)) '(:int)))
				(sh-err "no (defun main :void (:int i) ...) of a kernel" 'main))
			(if (or (nempty? attrs) (nempty? varyings) (nempty? textures))
				(sh-err "a kernel has no attrs, varyings or textures" 'main)))
		((and f (eql (second f) :void))
			(sh-err "only a kernel's main is :void, it has buffers" 'main))
		((not f)
			(if (empty? funcs) (sh-err "no functions" 'main))
			(if (or (nempty? inputs) (nempty? attrs) (nempty? varyings))
				(sh-err "functions for Lisp have no inputs, attrs or varyings, they have args" 'main)))
		(:t (unless (and (eql (second f) :vec4)
					(or (empty? (third f)) (lmatch? (map (const second) (third f)) '(:vec2))))
				(sh-err "no (defun main :vec4 (:vec2 frag) ...), or (defun main :vec4 () ...) for a vertex shader" 'main))
			;a matrix is an input, a global or a local of a shader, it
			;is not handed to a function or back from one
			(each (lambda ((name type params &ignore))
					(if (eql type :mat4) (sh-err "a function can not give a matrix" name))
					(if (some (# (eql (second %0) :mat4)) params)
						(sh-err "a function can not take a matrix" name))) funcs)))
	(defq kind (cond (kernel :kernel) ((not f) :func) ((empty? (third f)) :vertex) (:pixel)))
	(and (nempty? textures) (nql kind :pixel)
		(sh-err "only a pixel shader has textures" (first (first textures))))
	(and (nempty? buffers) (not (find kind '(:kernel :pixel)))
		(sh-err "only a kernel or a pixel shader has buffers" (first (first buffers))))
	(when (eql kind :pixel)
		(if (nempty? attrs) (sh-err "a pixel shader has no attrs" (first (first attrs))))
		(if sets_varying (sh-err "a pixel shader can not set a varying" 'main)))
	(and seen (nql kind :pixel) (sh-err "only a pixel shader is seen through" 'defseen))
	(and reversed (nql kind :vertex) (sh-err "only a vertex shader has its depth reversed" 'defreversed))
	(and exact (nql kind :pixel) (sh-err "only a pixel shader is exact" 'defexact))
	(and product (not head_only) (sh-turns? product)
		(each (lambda ((name type args must))
				(defq f (sh-func name))
				(if (if f (nand (eql (second f) type) (lmatch? (map (const second) (third f)) args)) must)
					(sh-err +turns_wants name)))
			`((place :int (:int) :t) (term :vec2 (:int :int :vec4 :int :vec4) :t) (change :vec2 (:int :int :vec2) :t) (next :vec4 (:int :int :vec4 :int :vec4 :vec2) :t)
				(by :vec4 (:int :int :int) :nil) (had :vec4 (:int :int) :nil) (kept :int (:int) :nil) (turns :int (:int) :nil) (tell :int (:int :int) ,(last product)))))
	(and product (not head_only) (not (sh-turns? product))
		(each (lambda ((name type args))
				(unless (and (defq f (sh-func name)) (eql (second f) type) (lmatch? (map (const second) (third f)) args))
					(sh-err (cat "a product has (left block line k) and (right block row k), a :vec4, and (place block line row), an :int, and "
						"one by bytes (left block line) and (right block row), (scale block row) and (bias block row), each an :int") name)))
			(if (> (length product) 4)
				'((left :int (:int :int)) (right :int (:int :int)) (scale :int (:int :int)) (bias :int (:int :int)) (place :int (:int :int :int)))
				'((left :vec4 (:int :int :int)) (right :vec4 (:int :int :int)) (place :int (:int :int :int)))))
		(and (defq f (sh-func 'start)) (nand (eql (second f) :float) (lmatch? (map (const second) (third f)) '(:int :int :int)))
			(sh-err "a product's (start block line row) is a :float" 'start))
		(and (defq f (sh-func 'upto)) (nand (eql (second f) :int) (lmatch? (map (const second) (third f)) '(:int)))
			(sh-err "a product's (upto block) is an :int" 'upto))
		(and (defq f (sh-func 'lines)) (nand (eql (second f) :int) (lmatch? (map (const second) (third f)) '(:int)))
			(sh-err "a product's (lines block) is an :int" 'lines))
		(and (defq f (sh-func 'beside)) (nand (eql (second f) :int) (lmatch? (map (const second) (third f)) '(:int)))
			(sh-err "a product's (beside block) is an :int" 'beside))
		(and (defq f (sh-func 'wanted)) (nand (eql (second f) :bool) (lmatch? (map (const second) (third f)) '(:int)))
			(sh-err "a product's (wanted block) is a :bool" 'wanted)))
	(if head_only
		(list inputs :lazy :lazy funcs (list kind attrs varyings textures buffers instance_count mips seen reversed exact product) :nil :nil :nil)
		(list inputs consts globals funcs (list kind attrs varyings textures buffers instance_count mips seen reversed exact product) (shader-key (str forms)) :nil :nil)))

(defun shader-read (stream)
	; (shader-read stream) -> forms
	(defq forms (list) next (ascii-code " "))
	(while (/= next -1)
		(bind '(form next) (read stream next))
		(task-slice)
		(unless (and (= next -1) (not form)) (push forms form)))
	forms)

(defun shader-full (program)
	; (shader-full program) -> program
	;a program with all of it there. One that was loaded with only its
	;head has the rest read and checked now, into the same program
	(when (eql (elem-get program +program_consts) :lazy)
		(defq full (shader-compile (shader-read (string-stream (elem-get program +program_text)))))
		;all before its key, which is that of the source it was loaded from
		(times +program_key (elem-set program (!) (elem-get full (!)))))
	program)

(defun shader-product (program)
	; (shader-product program) -> :nil | (num name num num [name name])
	;of a kernel that is a product, (defproduct), how many numbers each sum is of, the buffer they go in, and the lines and
	;the rows of a block. Of one by a matrix of bytes the buffers of its lines and its bytes too. Of one that is runs of numbers,
	;(defturns), how long one is, its buffer, how many go together, 1, :turns and the buffer of what is told or :nil
	(shader-stage-of (shader-full program) +stage_product))

(defun shader-const (program name)
	; (shader-const program name) -> :nil | num | str
	;what a constant of a program is, if it is a number written there: an
	;int a num, a float the str of its decimal
	(and (defq c (some (# (if (eql (first %0) name) %0)) (elem-get (shader-full program) +program_consts)))
		(eql (second (defq e (third c))) :lit) (third e)))

(defun sh-pixel-only (program back_end)
	;for a back end that has not got the vertex stage yet. It has only
	;pixel shaders with no varyings and no matrix in them
	(if (eql (shader-stage program) :func)
		(sh-err (cat "the " back_end " back end has no functions for Lisp yet") 'main))
	(if (eql (shader-stage program) :kernel)
		(sh-err (cat "a kernel is not a shader, of the " back_end " back end or any") 'main))
	(when (or (eql (shader-stage program) :vertex) (nempty? (shader-varyings program))
			(some (# (eql (second %0) :mat4)) (elem-get program +program_inputs)))
		(sh-err (cat "the " back_end " back end has no vertex stage, varyings or matrix yet") 'main)))

(defun shader-pair (vertex pixel)
	; (shader-pair vertex pixel) -> (vertex pixel)
	;a vertex shader and a pixel shader that go together. Every varying
	;the pixel shader reads must be one the vertex shader has, of the same
	;type. The vertex shader may have more, they are not used.
	(unless (eql (shader-stage vertex) :vertex) (sh-err "not a vertex shader" 'main))
	(unless (eql (shader-stage pixel) :pixel) (sh-err "not a pixel shader" 'main))
	(each (lambda ((name type))
			(unless (some (# (and (eql (first %0) name) (eql (second %0) type)))
					(shader-varyings vertex))
				(sh-err "the vertex shader has no such varying" name)))
		(shader-varyings pixel))
	(list vertex pixel))

(enums +sh_gather 0
	(enum file text forms at heading lib))

(defun sh-gather-open (file lib &optional as)
	; (sh-gather-open file lib [as]) -> a file on its way, +sh_gather
	;as the name it is imported under, each @ of it that name
	(unless (defq text (load file)) (sh-err "no such file" file))
	(if as (setq text (join (split text "@") as)))
	(list file text (shader-read (string-stream text)) 0 :t lib))

(defun sh-gather (file out)
	;the text of each file a file imports, and of what they import, before
	;its own, onto out, each file once, or once a name it is imported as,
	;(import path name), each @ of it that name, so one reader of a map is
	;as many as there are maps. A file of a library, lib, has only
	;functions, consts and globals and no main. todo is the files that are
	;on their way, each importing the next
	(defq todo (list (sh-gather-open file :nil)) seen (list file))
	(while (nempty? todo)
		(bind '(at_file text forms at heading lib) (last todo))
		(cond
			((>= at (length forms))
				(push out text)
				(pop todo))
			(:t (elem-set (last todo) +sh_gather_at (inc at))
				(defq form (elem-get forms at))
				(cond
					((and (list? form) (eql (first form) 'import))
						(unless heading (sh-err "an import comes before any other declaration" form))
						(unless (and (<= 2 (length form) 3) (str? (second form)) (or (= (length form) 2) (sym? (third form)))) (sh-err "wrong import" form))
						(defq path (second form) as (if (third form) (str (third form))))
						(if (starts-with "./" path)
							(setq path (cat (slice at_file 0 (ifn (rfind "/" at_file) 0)) (slice path 2 -1))))
						(if (some (# (eql (first %0) path)) todo) (sh-err "a loop of imports" form))
						(unless (find (defq key (if as (cat path " " as) path)) seen)
							(push seen key)
							(push todo (sh-gather-open path :t as))))
					(:t (elem-set (last todo) +sh_gather_heading :nil)
						(when lib
							;a texture too, so a library of functions that read one, the
							;shade's, lib/gpu/shaders/shadow_slot.shader, has it with them,
							;and a buffer, of one that reads a tree; and inputs, that
							;the library's own Lisp gives, so a shader that imports
							;the shade of its maps, ./shaders/shadows.shader, hands
							;it none of them
							(unless (and (list? form) (find (first form) '(defq enums bits definput defconst defglobal deftexture defbuffer defun)))
								(sh-err "an imported file has only functions, consts, enums, bits, shared numbers, inputs, globals, textures and buffers" form))
							(if (eql (second form) 'main) (sh-err "an imported file has no main" form)))))))))

(defun shader-text (file)
	; (shader-text file) -> str
	;the source of a shader as it is read: the files it imports, (import
	;path), and those they import, each once, before its own. A path is
	;from the root, or with ./ from the folder of the file. Its hash is
	;its key, so a change to a file it imports is a change of key
	(defq out (list))
	(sh-gather file out)
	(defq text (first out))
	(each! (# (setq text (cat text "\n" %0))) (list out) 1)
	text)

(defun shader-from-text (text)
	; (shader-from-text str) -> program
	;as (shader-load), from the text of a file that imports nothing, one
	;read from wherever it is, by @Source say
	(defq program (shader-compile (shader-read (string-stream text)) :t))
	(elem-set program +program_key (shader-key text))
	(elem-set program +program_text text)
	program)

;;;;;;;;;;;;;;;;;;
; the inputs block
;;;;;;;;;;;;;;;;;;

;the values of the inputs for a frame travel as one block of bytes, laid
;out by the std140 rules of a GPU uniform block. A float is 32 bits, an
;int is 32 bits, and a vector is 2, 3 or 4 floats, a vec2 on an 8 byte
;boundary, a vec3 or vec4 on a 16 byte boundary. A mat4 is its 4 columns,
;each a vec4. A matrix is given, and comes back, as ChrysaLisp has one, 16
;numbers a row at a time, as lib/math/matrix.inc makes them.

(defun shader-load (file)
	; (shader-load file) -> program
	;a program from a file, and what it imports, (shader-text). Only its
	;head is read, and a hash of it taken, which is what its native code
	;is kept under. The rest is read and checked when a back end has to
	;make something from it, (shader-full), so a file whose native code is
	;there already costs a hash and a few lines
	(shader-from-text (shader-text file)))

(defun shader-layout (program)
	; (shader-layout program) -> (size (name type offset) ...)
	(defq offset 0 fields (map (lambda ((name type &ignore))
				(defq d (shader-size type) a (if (= d 16) 16 (elem-get '(0 4 8 16 16) d)))
				(setq offset (+ (defq o (align offset a)) (* d 4)))
				(list name type o)) (elem-get program +program_inputs)))
	;a kernel's range, from and to, is two ints after the inputs
	(if (eql (shader-stage program) :kernel) (setq offset (+ offset 8)))
	(cat (list (align offset 16)) fields))

(defun sh-range-at (program)
	;the offset of a kernel's range in the inputs block
	(defq at 0)
	(each! (lambda ((& type o)) (setq at (+ o (* (shader-size type) 4))))
		(list (shader-layout program)) 1)
	at)

;a GPU runs a kernel in groups of this many threads. The most a Raspberry
;Pi 4's GPU takes, and there the time of a kernel goes as one over it: the
;surface shader's frame is 3.8s in groups of 16, 1.2s of 64, 0.57s of 256.
;On Metal a group is all on one core of many, and a kernel of a few thousand
;indices is not enough groups of 256 for all of them, so it is a few times
;the 32 its GPUs do at once: a chain of a thousand small kernels is a
;twentieth quicker so
(defq +sh_kernel_threads 256 +sh_metal_threads 64)

(defun sh-buffer-order (program)
	;a program's buffers as a GPU binds them, those it reads then those it
	;writes, each in the order the program has them
	(defq bufs (shader-buffers program))
	(cat (filter (# (eql (third %0) :read)) bufs) (filter (# (eql (third %0) :write)) bufs)))

(defun shader-range (program block from to)
	; (shader-range program block from to) -> block
	;the range of a kernel's run, its first index and the one past its last
	(defq at (sh-range-at program))
	(set-int block at from)
	(set-int block (+ at 4) to)
	block)

(defun shader-double (val)
	; (shader-double num) -> double
	;a fixed is rounded as a float literal of the language is
	(cond
		((double?? val) val)
		((float? val) (n2d val))
		((fixed? val) (str-to-double (sh-decimal val)))
		((n2d val))))

(defun sh-float (val)
	; (sh-float num) -> float
	;the nearest float, of a double, a float, a fixed rounded as a float
	;literal of the language is, or an int
	(n2f (shader-double val)))

(defun sh-double-to-float (val)
	; (sh-double-to-float num) -> num
	;the bits of the nearest float, as a number, for a constant of the code
	(get-uint (set-float (str-alloc 4) 0 (sh-float val)) 0))

(defun sh-float-to-double (val)
	; (sh-float-to-double num) -> double
	;a double from the bits of a float
	(n2d (get-float (set-int (str-alloc 4) 0 val) 0)))

;the bytes of a matrix of noughts, a floats
(defq +sh_zeros (fill (floats) 16 0f))

(defun sh-pack-val (block name type offset val)
	;a value into a block, where its input is. A vector of doubles or of
	;floats goes in whole, made floats by the one call, (nums-convert), and
	;written by one; of any other kind a number at a time, a fixed rounded
	;as a literal of the language is. A matrix is a row at a time, the block
	;has it a column at a time
	(cond
		((eql type :int) (set-int block offset (n2i val)))
		((eql type :float) (set-float block offset (sh-float val)))
		((not (seq? val)))
		((/= (length val) (shader-size type))
			(sh-err "wrong size of vector input" name))
		((eql type :mat4)
			(cond
				((or (defq whole (doubles?? val)) (floats?? val))
					(bind '(a b c d e f g h i j k l m n o p) val)
					(obj-set block (+ +str_data offset) 64 (if whole
						(nums-convert (doubles a e i m b f j n c g k o d h l p) (floats))
						(floats a e i m b f j n c g k o d h l p))))
				((each (# (set-float block (+ offset (* (+ (* (% (!) 4) 4) (/ (!) 4)) 4))
							(sh-float %0))) val))))
		((floats?? val) (obj-set block (+ +str_data offset) (* (length val) 4) val))
		((doubles?? val) (obj-set block (+ +str_data offset) (* (length val) 4) (nums-convert val (floats))))
		((each (# (set-float block (+ offset (* (!) 4)) (sh-float %0))) val))))

(defun sh-pack-plan (program)
	; (sh-pack-plan program) -> (defaults fields)
	;what packs the inputs of a program, made the first time and kept in
	;it: a block with the default of each input in it, and where each is
	;and of what type, by its name
	(unless (defq plan (elem-get program +program_plan))
		(bind '(size &rest fields) (shader-layout program))
		(defq block (pad "" size "\x00") names (Fmap 11))
		(each (lambda ((name type offset) (& & val &ignore))
				(. names :insert name (list type offset))
				(sh-pack-val block name type offset val))
			fields (elem-get program +program_inputs))
		(elem-set program +program_plan (setq plan (list block names))))
	plan)

(defun sh-pack-input (block names name val)
	;an input given into a block, by its name, if the program has it; a
	;vector given as no sequence is none, not its default
	(when (defq field (. names :find name))
		(bind '(type offset) field)
		(and (not (seq? val)) (nql type :int) (nql type :float)
			(obj-set block (+ +str_data offset) (* (shader-size type) 4) +sh_zeros))
		(sh-pack-val block name type offset val)))

(defun shader-pack (program &optional vals)
	; (shader-pack program [((name val) ...)]) -> block
	;a value not given is the default of the input. A float can be a
	;double, a fixed or an int, a vector is a sequence of them: a doubles
	;or a floats is the quickest. A name given twice is its first, so
	;they are gone through from the last; one the program has not is
	;passed over
	(bind '(defaults names) (sh-pack-plan program))
	(defq block (cat defaults))
	(if vals (each! (lambda ((name val &ignore)) (sh-pack-input block names name val))
		(list vals) (length vals) 0))
	block)

(defun shader-repack (program block had vals)
	; (shader-repack program block had vals) -> block
	;vals packed as (shader-pack) packs them, from the block had was packed
	;to: of the same names in the same order, only those whose value is not
	;the very same object packed, over a copy of the block, the block itself
	;if there are none, else packed whole. Draws one after another, as many rocks, most of whose inputs
	;are the very same, the view, the eye, are packed the quicker. An
	;input whose name is given again before it packed, the one before is
	;packed again, so the first still wins
	(cond
		((defq moved (inputs-moved had vals))
			(bind '(& names) (sh-pack-plan program))
			(if (nempty? moved) (setq block (cat block)))
			(each (lambda (at)
					(bind '(name val &ignore) (elem-get vals at))
					(sh-pack-input block names name val))
				moved)
			block)
		((shader-pack program vals))))

(defun shader-unpack (program block)
	; (shader-unpack program block) -> ((name val) ...)
	;a float comes back as a double, a vector as a doubles
	(map! (lambda ((name type offset))
			(list name (cond
					((eql type :int) (get-int block offset))
					((eql type :float) (n2d (get-float block offset)))
					((eql type :mat4)
						(reduce! (# (push %0 (n2d (get-float block
											(+ offset (* (+ (* (% (!) 4) 4) (/ (!) 4)) 4)))))) '() (cap 16 (doubles)) 0 16))
					((reduce! (# (push %0 (n2d (get-float block (+ offset (* (!) 4)))))) '() (cap (shader-dim type) (doubles)) 0 (shader-dim type)))))) (list (shader-layout program)) 1))
