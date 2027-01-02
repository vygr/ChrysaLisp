;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, SPIR-V binary back end.
; The module is a fragment shader for Vulkan, as SDL's GPU interface
; wants it. The inputs are one uniform block, set 3 binding 0, laid
; out as the inputs block. No compiler is called on, the words of the
; module are made here. A vertex shader and a pixel shader that go
; together are a vertex module and a fragment module, (shader-spirv-pair).
; A kernel is a compute module, (shader-spirv-kernel).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./shader.inc")

;the numbers of the SPIR-V specification that a module is made of, each by
;the name it has there. First the head of a module, its
;version 1.0
(defq +spv_magic 0x07230203 +spv_version 0x00010000
	+spv_capability_shader 1 +spv_addressing_logical 0 +spv_memory_glsl450 1)

;the bits of a number, an int that has a sign, and the bytes of a column
;of a matrix
(defq +spv_width 32 +spv_signed 1 +spv_column_size 16)

;an instruction, its opcode
(defq +spv_op_ext_inst_import 11 +spv_op_ext_inst 12 +spv_op_memory_model 14
	+spv_op_entry_point 15 +spv_op_execution_mode 16 +spv_op_capability 17
	+spv_op_type_void 19 +spv_op_type_bool 20 +spv_op_type_int 21
	+spv_op_type_float 22 +spv_op_type_vector 23 +spv_op_type_matrix 24
	+spv_op_type_image 25 +spv_op_type_sampled_image 27
	+spv_op_type_runtime_array 29 +spv_op_type_struct 30
	+spv_op_type_pointer 32 +spv_op_type_function 33 +spv_op_constant_true 41
	+spv_op_constant_false 42 +spv_op_constant 43 +spv_op_constant_null 46
	+spv_op_function 54 +spv_op_function_parameter 55 +spv_op_function_end 56
	+spv_op_function_call 57 +spv_op_variable 59 +spv_op_load 61
	+spv_op_store 62 +spv_op_access_chain 65 +spv_op_decorate 71
	+spv_op_member_decorate 72 +spv_op_vector_shuffle 79
	+spv_op_composite_construct 80 +spv_op_composite_extract 81
	+spv_op_composite_insert 82 +spv_op_image_sample_implicit_lod 87
	+spv_op_convert_f_to_s 110 +spv_op_convert_s_to_f 111 +spv_op_bitcast 124 +spv_op_s_negate 126
	+spv_op_f_negate 127 +spv_op_i_add 128 +spv_op_f_add 129 +spv_op_i_sub 130
	+spv_op_f_sub 131 +spv_op_i_mul 132 +spv_op_f_mul 133 +spv_op_s_div 135
	+spv_op_f_div 136 +spv_op_f_mod 141 +spv_op_matrix_times_vector 145
	+spv_op_matrix_times_matrix 146 +spv_op_dot 148 +spv_op_logical_equal 164
	+spv_op_logical_not_equal 165 +spv_op_logical_or 166
	+spv_op_logical_and 167 +spv_op_logical_not 168 +spv_op_i_equal 170
	+spv_op_i_not_equal 171 +spv_op_s_greater_than 173
	+spv_op_s_greater_than_equal 175 +spv_op_s_less_than 177
	+spv_op_s_less_than_equal 179 +spv_op_f_ord_equal 180
	+spv_op_f_unord_not_equal 183 +spv_op_f_ord_less_than 184
	+spv_op_f_ord_greater_than 186 +spv_op_f_ord_less_than_equal 188
	+spv_op_f_ord_greater_than_equal 190 +spv_op_shift_right_arithmetic 195
	+spv_op_shift_left_logical 196 +spv_op_bitwise_or 197
	+spv_op_bitwise_xor 198 +spv_op_bitwise_and 199 +spv_op_loop_merge 246
	+spv_op_selection_merge 247 +spv_op_label 248 +spv_op_branch 249
	+spv_op_branch_conditional 250 +spv_op_kill 252 +spv_op_return 253
	+spv_op_return_value 254)

;an instruction of the GLSL.std.450 set, (spv-ext)
(defq +spv_ext_f_abs 4 +spv_ext_floor 8 +spv_ext_fract 10 +spv_ext_sin 13
	+spv_ext_cos 14 +spv_ext_asin 16 +spv_ext_acos 17 +spv_ext_atan 18
	+spv_ext_tanh 21 +spv_ext_atan2 25 +spv_ext_pow 26 +spv_ext_exp 27
	+spv_ext_log 28 +spv_ext_sqrt 31 +spv_ext_f_min 37 +spv_ext_s_min 39 +spv_ext_s_max 42 +spv_ext_f_max 40
	+spv_ext_f_clamp 43 +spv_ext_f_mix 46 +spv_ext_unpack_unorm 64 +spv_ext_length 66 +spv_ext_cross 68
	+spv_ext_normalize 69 +spv_ext_reflect 71)

;what kind of module it is, the execution model of its entry point, and the
;modes of that
(defq +spv_model_vertex 0 +spv_model_fragment 4 +spv_model_gl_compute 5
	+spv_mode_origin_upper_left 7 +spv_mode_local_size 17)

;where a variable is, its storage class
(defq +spv_class_uniform_constant 0 +spv_class_input 1 +spv_class_uniform 2
	+spv_class_output 3 +spv_class_private 6 +spv_class_function 7)

;what is said of a variable or a member, its decoration, and which built in
;it is
(defq +spv_decor_block 2 +spv_decor_buffer_block 3 +spv_decor_col_major 5
	+spv_decor_array_stride 6 +spv_decor_matrix_stride 7 +spv_decor_built_in 11
	+spv_decor_non_writable 24 +spv_decor_location 30 +spv_decor_binding 33
	+spv_decor_descriptor_set 34 +spv_decor_offset 35
	+spv_builtin_position 0 +spv_builtin_frag_coord 15
	+spv_builtin_global_invocation_id 28 +spv_builtin_vertex_index 42)

;what a picture is, and an if, a loop and a function with nothing asked of
;the driver's compiler
(defq +spv_dim_2d 1 +spv_format_unknown 0
	+spv_selection_none 0 +spv_loop_none 0 +spv_function_none 0)

;the descriptor set SDL's GPU interface looks for each thing in: the inputs
;of a vertex and of a pixel shader, and a pixel shader's pictures and
;buffers; what a
;kernel reads, what it writes, and its inputs
(defq +spv_set_vertex 1 +spv_set_pixel 3 +spv_set_pictures 2
	+spv_set_reads 0 +spv_set_writes 1 +spv_set_kernel 2)

;a half, 1, 2 and 1 in 255, as the bits of a float
(defq +spv_float_half 0x3f000000 +spv_float_1 0x3f800000
	+spv_float_2 0x40000000 +spv_float_255th 0x3b808081)

;every value of a SPIR-V module has an id, and is made once. An input,
;a constant, a global, a parameter and a local are each a variable, read
;with a load and set with a store, the driver's compiler makes registers
;of them. Control flow is structured, an if has a merge block, a loop
;has a merge block and a continue block.

;the state of a module being made is bound by (spv-module-vars), and
;the functions here see it
(defmacro spv-module-vars ()
	'(defq spv_bound 0 spv_decor (list) spv_types (list) spv_code (list)
		spv_fvars (list) spv_body (list) spv_loops (list) spv_term :nil
		spv_tmap (Lmap) spv_gvars (Lmap) spv_lvars (Lmap) spv_fmap (Lmap)
		spv_glsl 1))

(defun spv-id ()
	(setq spv_bound (inc spv_bound)))

(defun spv-op (dest opcode &rest words)
	;an instruction, its first word has its length and its opcode
	(push dest (+ (<< (inc (length words)) 16) opcode))
	(each (# (push dest %0)) words)
	dest)

(defun spv-str (s)
	;the words of a string, it ends with a zero byte
	(setq s (cat s (slice (const (char 0 4)) 0 (- 4 (logand (length s) 3)))))
	(map! (# (logand (code s 4 (* (!) 4)) 0xffffffff)) '() 0 (/ (length s) 4)))

(defun spv-memo (key fnc)
	;the id of a type or a constant, made the first time it is asked for
	(or (. spv_tmap :find key)
		(progn (defq id (fnc)) (. spv_tmap :insert key id) id)))

(defun spv-type (type)
	;the id of a type, made the first time it is asked for. A vector is of
	;floats, and a matrix of vectors, its columns, and those are made here
	;if they are not there, this does not call itself for them. The ids
	;are given out in the order they always were, the float, then this
	;type, then the vector a matrix is of
	(or (. spv_tmap :find type)
		(progn
			(defq dim (shader-dim type)
				ft (if dim (or (. spv_tmap :find :float)
						(progn (defq fid (spv-id))
							(spv-op spv_types +spv_op_type_float fid +spv_width)
							(. spv_tmap :insert :float fid)
							fid)))
				id (spv-id))
			(case type
				(:void (spv-op spv_types +spv_op_type_void id))
				(:bool (spv-op spv_types +spv_op_type_bool id))
				(:int (spv-op spv_types +spv_op_type_int id +spv_width +spv_signed))
				(:float (spv-op spv_types +spv_op_type_float id +spv_width))
				;a matrix is its columns, 4 of vec4, and for a vec3, 3 of vec3
				((:mat4 :mat3)
					(defq vt (if (eql type :mat4) :vec4 :vec3)
						col (or (. spv_tmap :find vt)
							(progn (defq vid (spv-id))
								(spv-op spv_types +spv_op_type_vector vid ft (shader-dim vt))
								(. spv_tmap :insert vt vid)
								vid)))
					(spv-op spv_types +spv_op_type_matrix id col (if (eql type :mat4) 4 3)))
				(:t (spv-op spv_types +spv_op_type_vector id ft dim)))
			(. spv_tmap :insert type id)
			id)))

(defun spv-ptr (key type_id class)
	;a pointer type, class one of +spv_class
	(spv-memo (cat "ptr " (str key) " " (str class)) (lambda ()
			(defq id (spv-id))
			(spv-op spv_types +spv_op_type_pointer id class type_id)
			id)))

(defun spv-const (type bits)
	;a float is given as the bits of it
	(setq bits (logand bits 0xffffffff))
	(spv-memo (cat "const " (str type) " " (str bits)) (lambda ()
			(defq tid (spv-type type) id (spv-id))
			(if (eql type :bool)
				(spv-op spv_types (if (= bits 0) +spv_op_constant_false +spv_op_constant_true) tid id)
				(spv-op spv_types +spv_op_constant tid id bits))
			id)))

(defun spv-null (type)
	(spv-memo (cat "null " (str type)) (lambda ()
			(defq tid (spv-type type) id (spv-id))
			(spv-op spv_types +spv_op_constant_null tid id)
			id)))

(defun spv-ftype (type params)
	(spv-memo (cat "func " (str type) " " (join (map (const str) params) " ")) (lambda ()
			(defq tid (spv-type type) pids (map (const spv-type) params) id (spv-id))
			(apply (const spv-op) (cat (list spv_types +spv_op_type_function id tid) pids))
			id)))

(defun spv-global (name type)
	;a variable of the module
	(defq id (spv-id))
	(spv-op spv_types +spv_op_variable (spv-ptr type (spv-type type) +spv_class_private) id +spv_class_private)
	(. spv_gvars :insert name (list id type))
	id)

(defun spv-local (name type)
	;a variable of the function, they all go at its start
	(defq id (spv-id))
	(spv-op spv_fvars +spv_op_variable (spv-ptr type (spv-type type) +spv_class_function) id +spv_class_function)
	(. spv_lvars :insert name (list id type))
	id)

(defun spv-var (name)
	; (spv-var name) -> (id type)
	(or (. spv_lvars :find name) (. spv_gvars :find name)))

(defun spv-tex-type ()
	;the id of the type of a picture that is read with a place, a 2D image
	;of floats and how it is read, as the one thing. The image is no depth
	;buffer, no array, has a sample a pixel, and is read with a sampler
	(spv-memo "sampled image" (lambda ()
			(defq ft (spv-type :float) image (spv-id) id (spv-id))
			(spv-op spv_types +spv_op_type_image image ft +spv_dim_2d 0 0 0 1 +spv_format_unknown)
			(spv-op spv_types +spv_op_type_sampled_image id image)
			id)))

(defun spv-texture (name index)
	;a picture of a pixel shader, a variable of the module, at set 2, at
	;the binding that is its number, as SDL's GPU interface wants it
	(defq tid (spv-tex-type) id (spv-id))
	(spv-op spv_types +spv_op_variable (spv-ptr "sampled image" tid +spv_class_uniform_constant) id +spv_class_uniform_constant)
	(spv-op spv_decor +spv_op_decorate id +spv_decor_descriptor_set +spv_set_pictures)
	(spv-op spv_decor +spv_op_decorate id +spv_decor_binding index)
	(. spv_gvars :insert name (list id :texture))
	id)

(defun spv-emit (type opcode &rest args)
	;an instruction that gives a value of this type, to the block
	(defq tid (spv-type type) id (spv-id))
	(apply (const spv-op) (cat (list spv_body opcode tid id) args))
	id)

(defun spv-ext (type inst &rest args)
	;an instruction of the GLSL.std.450 set
	(apply (const spv-emit) (cat (list type +spv_op_ext_inst spv_glsl inst) args)))

(defun spv-splat (id from to)
	;a float that goes with a vector is made a vector
	(if (and (shader-dim to) (not (shader-dim from)))
		(apply (const spv-emit) (cat (list to +spv_op_composite_construct) (map! (lambda () id) '() 0 (shader-dim to))))
		id))

(defun spv-mod (a b)
	;the mod of two ints, of the sign of what it is by. By sums, as Vulkan says nothing of what
	;OpSMod gives for a negative: what is left of it, and that and b over again
	(defq left (lambda (x) (spv-emit :int +spv_op_i_sub x (spv-emit :int +spv_op_i_mul (spv-emit :int +spv_op_s_div x b) b))))
	(left (spv-emit :int +spv_op_i_add (left a) b)))

(defun spv-fold (type opcode ids types)
	;an op of two, over more than two
	(defq acc (spv-splat (first ids) (first types) type))
	(each! (lambda (id ty)
			(setq acc (spv-emit type opcode acc (spv-splat id ty type)))) (list ids types) 1)
	acc)

(defun spv-expr (node)
	; (spv-expr node) -> id
	(sh-fold node (lambda (node args)
			(bind '(type tag a &optional b) node)
			(case tag
				(:lit (cond
						((eql type :bool) (spv-const :bool (if a 1 0)))
						((eql type :int) (spv-const :int a))
						((spv-const :float (sh-double-to-float (str-to-double a))))))
				(:var (spv-emit type +spv_op_load (first (spv-var a))))
				;a buffer is the variable, an element of it is reached from that
				(:buf (first (spv-var a)))
				;a picture is loaded, as what it is, to be read from
				(:tex (defq id (spv-id))
					(spv-op spv_body +spv_op_load (spv-tex-type) id (first (spv-var a)))
					id)
				(:swz (defq v (first args))
					(if (= (length a) 1)
						(spv-emit type +spv_op_composite_extract v (first a))
						(apply (const spv-emit) (cat (list type +spv_op_vector_shuffle v v) a))))
				(:user (apply (const spv-emit) (cat (list type +spv_op_function_call (. spv_fmap :find a)) args)))
				(:t (defq types (map (const first) b) ids args
						ta (first types) ia (first ids) ib (second ids) ic (third ids) i :nil)
					(cond
						((find :mat4 types)
							;matrices, made the one, then times the vector, if it ends
							;with one. A vec3 is by the 3 by 3 of the matrix, its first
							;three columns, cut to three
							(defq m (reduce (# (spv-emit :mat4 +spv_op_matrix_times_matrix %0 %1))
									(if (eql type :mat4) ids (slice ids 0 -2))))
							(cond
								((eql type :mat4) m)
								((eql type :vec4) (spv-emit :vec4 +spv_op_matrix_times_vector m (last ids)))
								(:t (spv-emit :vec3 +spv_op_matrix_times_vector
										(apply (const spv-emit) (cat (list :mat3 +spv_op_composite_construct) (map (lambda (col)
														(defq c (spv-emit :vec4 +spv_op_composite_extract m col))
														(spv-emit :vec3 +spv_op_vector_shuffle c c 0 1 2)) '(0 1 2))))
										(last ids)))))
						((defq i (find a '(+ - * /)))
							(if (= (length ids) 1)
								(spv-emit type (if (eql type :int) +spv_op_s_negate +spv_op_f_negate) ia)
								(spv-fold type (elem-get (if (eql type :int)
											(list +spv_op_i_add +spv_op_i_sub +spv_op_i_mul +spv_op_s_div)
											(list +spv_op_f_add +spv_op_f_sub +spv_op_f_mul +spv_op_f_div)) i) ids types)))
						((defq i (find a '(< <= > >=)))
							(spv-emit :bool (elem-get (if (eql ta :int)
										(list +spv_op_s_less_than +spv_op_s_less_than_equal
											+spv_op_s_greater_than +spv_op_s_greater_than_equal)
										(list +spv_op_f_ord_less_than +spv_op_f_ord_less_than_equal
											+spv_op_f_ord_greater_than +spv_op_f_ord_greater_than_equal)) i) ia ib))
						((defq i (find a '(= /=)))
							(spv-emit :bool (elem-get (case ta
										(:int (list +spv_op_i_equal +spv_op_i_not_equal))
										(:bool (list +spv_op_logical_equal +spv_op_logical_not_equal))
										(:t (list +spv_op_f_ord_equal +spv_op_f_unord_not_equal))) i) ia ib))
						;both sides of an and and an or are worked out
						((eql a 'and) (spv-fold :bool +spv_op_logical_and ids types))
						((eql a 'or) (spv-fold :bool +spv_op_logical_or ids types))
						((eql a 'not) (spv-emit :bool +spv_op_logical_not ia))
						((eql a 'elem-get) (defq p (spv-id))
							(spv-op spv_body +spv_op_access_chain (spv-ptr type (spv-type type) +spv_class_uniform) p ia (spv-const :int 0) ib)
							(spv-emit type +spv_op_load p))
						((defq i (find a '(logand logior logxor)))
							(spv-fold :int (elem-get (list +spv_op_bitwise_and +spv_op_bitwise_or +spv_op_bitwise_xor) i) ids types))
						((defq i (find a '(<< >>)))
							(spv-emit :int (elem-get (list +spv_op_shift_left_logical +spv_op_shift_right_arithmetic) i) ia ib))
						((eql a 'float) (if (eql ta :int) (spv-emit :float +spv_op_convert_s_to_f ia) ia))
						((eql a 'bits-float) (spv-emit :float +spv_op_bitcast ia))
						((eql a 'unpack-unorm) (spv-ext type +spv_ext_unpack_unorm ia))
						((eql a 'int) (if (eql ta :float) (spv-emit :int +spv_op_convert_f_to_s ia) ia))
						((find a '(vec2 vec3 vec4))
							(defq parts (map (lambda (id ty)
										(if (eql ty :int) (spv-emit :float +spv_op_convert_s_to_f id) id)) ids types))
							(cond
								((> (length parts) 1) (apply (const spv-emit) (cat (list type +spv_op_composite_construct) parts)))
								((shader-dim ta) ia)
								((spv-splat (first parts) :float type))))
						((defq i (find a '(sin cos sqrt floor fract abs exp log tanh asin acos atan)))
							(spv-ext type (elem-get (list +spv_ext_sin +spv_ext_cos +spv_ext_sqrt
										+spv_ext_floor +spv_ext_fract +spv_ext_f_abs +spv_ext_exp +spv_ext_log
										+spv_ext_tanh +spv_ext_asin +spv_ext_acos +spv_ext_atan) i) ia))
						((defq i (find a '(min max)))
							(spv-ext type (elem-get (if (eql type :int) (list +spv_ext_s_min +spv_ext_s_max) (list +spv_ext_f_min +spv_ext_f_max)) i) ia (spv-splat ib (second types) type)))
						((eql a 'mod) (if (eql type :int) (spv-mod ia ib) (spv-emit type +spv_op_f_mod ia (spv-splat ib (second types) type))))
						((eql a 'pow) (spv-ext type +spv_ext_pow ia ib))
						((eql a 'atan2) (spv-ext type +spv_ext_atan2 ia ib))
						((eql a 'clamp) (spv-ext type +spv_ext_f_clamp ia
								(spv-splat ib (second types) type) (spv-splat ic (third types) type)))
						((eql a 'mix) (spv-ext type +spv_ext_f_mix ia ib (spv-splat ic (third types) type)))
						((eql a 'dot) (spv-emit type +spv_op_dot ia ib))
						((eql a 'cross) (spv-ext type +spv_ext_cross ia ib))
						((eql a 'length) (spv-ext type +spv_ext_length ia))
						((eql a 'normalize) (spv-ext type +spv_ext_normalize ia))
						((eql a 'reflect) (spv-ext type +spv_ext_reflect ia ib))
						((eql a 'texture) (spv-emit :vec4 +spv_op_image_sample_implicit_lod ia ib))
						((eql a 'jitter) (spv-emit :vec2 +spv_op_load (first (spv-var 'sh_jitter))))
						((sh-err "no SPIR-V for" a))))))))

(defun spv-block (block)
	;the statements of a block, up to the one that leaves it. An if and a
	;for have blocks in them, and no function here calls itself: what is
	;still to be done is a list, the next thing last, a statement, or what
	;comes after a block that was put there before it. A statement that
	;leaves, a break or a return, has the rest of its own block taken off
	(defq stack (rmap (# (list :stmt %0)) block))
	(while (defq item (pop stack))
		(bind '(kind p0 &optional p1 p2 p3) item)
		(case kind
			(:else ;the first block of an if is done, p0 its merge, p1 its else, p2 that block
				(unless spv_term (spv-op spv_body +spv_op_branch p0))
				(cond
					((nempty? p2)
						(spv-op spv_body +spv_op_label p1)
						(setq spv_term :nil)
						(push stack (list :endif p0))
						(reach (# (push stack (list :stmt %0))) p2))
					(:t (spv-op spv_body +spv_op_label p0)
						(setq spv_term :nil))))
			(:endif (unless spv_term (spv-op spv_body +spv_op_branch p0))
				(spv-op spv_body +spv_op_label p0)
				(setq spv_term :nil))
			(:next ;the block of a for is done, p0 its counter, p1 p2 p3 its labels
				(pop spv_loops)
				(unless spv_term (spv-op spv_body +spv_op_branch p2))
				(spv-op spv_body +spv_op_label p2)
				(spv-op spv_body +spv_op_store p0 (spv-emit :int +spv_op_i_add (spv-emit :int +spv_op_load p0) (spv-const :int 1)))
				(spv-op spv_body +spv_op_branch p1)
				(spv-op spv_body +spv_op_label p3)
				(setq spv_term :nil))
			(:t (bind '(tag &optional a b c d) p0)
				(case tag
					(:defq (defq v (spv-expr b))
						(spv-op spv_body +spv_op_store (spv-local a (first b)) v))
					(:setq (defq v (spv-expr b))
						(spv-op spv_body +spv_op_store (first (spv-var a)) v))
					(:setsw (bind '(p vt) (spv-var a))
						(defq n (shader-dim vt) old (spv-emit vt +spv_op_load p) v (spv-expr c))
						(spv-op spv_body +spv_op_store p (if (= (length b) 1)
								(spv-emit vt +spv_op_composite_insert v old (first b))
								(apply (const spv-emit) (cat (list vt +spv_op_vector_shuffle old v)
										(map! (lambda () (if (defq k (find (!) b)) (+ n k) (!))) '() 0 n))))))
					(:if (defq ci (spv-expr a) lt (spv-id) lm (spv-id) le (if (nempty? c) (spv-id) lm))
						(spv-op spv_body +spv_op_selection_merge lm +spv_selection_none)
						(spv-op spv_body +spv_op_branch_conditional ci lt le)
						(spv-op spv_body +spv_op_label lt)
						(push stack (list :else lm le c))
						(reach (# (push stack (list :stmt %0))) b))
					(:for (defq iv (spv-local a :int) lh (spv-id) lc (spv-id) lb (spv-id)
							ln (spv-id) lm (spv-id))
						(spv-op spv_body +spv_op_store iv (spv-expr b))
						(spv-op spv_body +spv_op_branch lh)
						(spv-op spv_body +spv_op_label lh)
						(spv-op spv_body +spv_op_loop_merge lm ln +spv_loop_none)
						(spv-op spv_body +spv_op_branch lc)
						(spv-op spv_body +spv_op_label lc)
						(defq cur (spv-emit :int +spv_op_load iv) lim (spv-expr c))
						(spv-op spv_body +spv_op_branch_conditional (spv-emit :bool +spv_op_s_less_than cur lim) lb lm)
						(spv-op spv_body +spv_op_label lb)
						(push spv_loops lm)
						(push stack (list :next iv lh ln lm))
						(reach (# (push stack (list :stmt %0))) d))
					(:break (spv-op spv_body +spv_op_branch (last spv_loops))
						(setq spv_term :t))
					(:elemset (defq v (spv-expr c) at (spv-expr b) p (spv-id))
						(spv-op spv_body +spv_op_access_chain (spv-ptr (first c) (spv-type (first c)) +spv_class_uniform) p
							(first (spv-var a)) (spv-const :int 0) at)
						(spv-op spv_body +spv_op_store p v))
					(:return (if a (spv-op spv_body +spv_op_return_value (spv-expr a)) (spv-op spv_body +spv_op_return))
						(setq spv_term :t)))
				;it left, the rest of its block is not done
				(when spv_term
					(while (and (nempty? stack) (eql (first (last stack)) :stmt)) (pop stack))))))
	spv_term)

(defun spv-function (id type ptypes fnc)
	;a function, fnc is given the ids of its parameters and makes its body
	(defq pids (map (lambda (&ignore) (spv-id)) ptypes) ftype (spv-ftype type ptypes))
	(spv-op spv_code +spv_op_function (spv-type type) id +spv_function_none ftype)
	(each (# (spv-op spv_code +spv_op_function_parameter (spv-type %0) %1)) ptypes pids)
	(spv-op spv_code +spv_op_label (spv-id))
	(setq spv_fvars (list) spv_body (list) spv_lvars (Lmap) spv_term :nil)
	(fnc pids)
	(each (# (push spv_code %0)) spv_fvars)
	(each (# (push spv_code %0)) spv_body)
	(spv-op spv_code +spv_op_function_end))

(defun spv-block-var (types offsets set &optional binding)
	;a uniform block of these members, -> (var_id ptr_type_id ...) the
	;pointer types are those of the members. A matrix is a column at a
	;time, each 16 bytes on from the last
	(defq tids (map (const spv-type) types) sid (spv-id) vid (spv-id))
	(apply (const spv-op) (cat (list spv_types +spv_op_type_struct sid) tids))
	(spv-op spv_decor +spv_op_decorate sid +spv_decor_block)
	(each (# (spv-op spv_decor +spv_op_member_decorate sid (!) +spv_decor_offset %0)
			(when (eql %1 :mat4)
				(spv-op spv_decor +spv_op_member_decorate sid (!) +spv_decor_col_major)
				(spv-op spv_decor +spv_op_member_decorate sid (!) +spv_decor_matrix_stride +spv_column_size))) offsets types)
	(spv-op spv_types +spv_op_variable (spv-ptr (cat "block " (str sid)) sid +spv_class_uniform) vid +spv_class_uniform)
	(spv-op spv_decor +spv_op_decorate vid +spv_decor_descriptor_set set)
	(spv-op spv_decor +spv_op_decorate vid +spv_decor_binding (ifn binding 0))
	(cat (list vid) (map (# (spv-ptr %0 %1 +spv_class_uniform)) types tids)))

(defun spv-buffers (program)
	;the buffers of a kernel, each a variable of a block of a run time
	;array, as SDL's GPU interface wants them, those it reads at set 0 and
	;those it writes at set 1, each at the binding that is its number there;
	;or of a pixel shader, that it reads, in the set of its pictures, at the
	;bindings after theirs
	(defq pixel (eql (shader-stage program) :pixel) reads (if pixel (length (shader-textures program)) 0) writes 0)
	(each (lambda ((name type access))
			(defq rt (spv-memo (cat "array " (str type)) (lambda ()
						(defq id (spv-id))
						(spv-op spv_types +spv_op_type_runtime_array id (spv-type type))
						(spv-op spv_decor +spv_op_decorate id +spv_decor_array_stride +int_size)
						id))
				sid (spv-id) id (spv-id))
			(spv-op spv_types +spv_op_type_struct sid rt)
			(spv-op spv_decor +spv_op_decorate sid +spv_decor_buffer_block)
			(spv-op spv_decor +spv_op_member_decorate sid 0 +spv_decor_offset 0)
			(if (eql access :read) (spv-op spv_decor +spv_op_member_decorate sid 0 +spv_decor_non_writable))
			(spv-op spv_types +spv_op_variable (spv-ptr (cat "buffer " (str sid)) sid +spv_class_uniform) id +spv_class_uniform)
			(spv-op spv_decor +spv_op_decorate id +spv_decor_descriptor_set
				(cond (pixel +spv_set_pictures) ((eql access :read) +spv_set_reads) (+spv_set_writes)))
			(spv-op spv_decor +spv_op_decorate id +spv_decor_binding (dec (if (eql access :read) (++ reads) (++ writes))))
			(. spv_gvars :insert name (list id :buffer))) (shader-buffers program)))

(defun spv-program (program)
	; (spv-program program) -> block
	;the inputs block of a program, a variable for each of its inputs,
	;constants and globals, and its functions
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	(defq layout (rest (shader-layout program)) block :nil stage (shader-stage program))
	;a kernel's block has its range after the inputs, from and to
	(cond
		((eql stage :kernel)
			(defq at (sh-range-at program))
			(setq block (spv-block-var (cat (map (const second) layout) '(:int :int))
					(cat (map (const third) layout) (list at (+ at +int_size))) +spv_set_kernel)))
		((nempty? layout)
			(setq block (spv-block-var (map (const second) layout) (map (const third) layout)
					(if (eql stage :vertex) +spv_set_vertex +spv_set_pixel)))))
	(each (lambda ((name type &ignore)) (spv-global name type)) (cat inputs consts globals))
	;the jitter, (jitter), none till the entry says
	(defq jid (spv-id))
	(spv-op spv_types +spv_op_variable (spv-ptr :vec2 (spv-type :vec2) +spv_class_private) jid +spv_class_private (spv-null :vec2))
	(. spv_gvars :insert 'sh_jitter (list jid :vec2))
	(each (lambda ((name)) (spv-texture name (!))) (shader-textures program))
	(spv-buffers program)
	(each (lambda ((name &ignore)) (. spv_fmap :insert name (spv-id))) funcs)
	(each (lambda ((name type params block))
			(task-slice)
			;check off, the type it is called with is the type this was
			(spv-function (. spv_fmap :find name) type (map (const second) params) (lambda (pids)
					(each (lambda ((pname ptype) pid)
							(spv-op spv_body +spv_op_store (spv-local pname ptype) pid)) params pids)
					(spv-block block)
					(unless spv_term
						(if (eql type :void) (spv-op spv_body +spv_op_return) (spv-op spv_body +spv_op_return_value (spv-null type)))))))
		funcs)
	block)

(defun spv-start (program block)
	;at the start of the entry point the inputs are copied from the block,
	;and the constants and the globals are set
	(bind '(inputs consts globals &ignore) program)
	(each (lambda ((name type &ignore))
			(defq p (spv-id))
			(spv-op spv_body +spv_op_access_chain (elem-get block (inc (!))) p (first block) (spv-const :int (!)))
			(spv-op spv_body +spv_op_store (first (spv-var name)) (spv-emit type +spv_op_load p))) inputs)
	(each (lambda ((name type e))
			(spv-op spv_body +spv_op_store (first (spv-var name)) (spv-expr e))) (cat consts globals)))

(defun spv-port (name type class decor value)
	;a variable that comes in to the module, class +spv_class_input, or
	;goes out, +spv_class_output, at a location, decor +spv_decor_location,
	;or as a built in, +spv_decor_built_in. A shader's name for it, if it
	;has one, reads and sets it as it is
	(defq id (spv-id))
	(spv-op spv_types +spv_op_variable (spv-ptr type (spv-type type) class) id class)
	(spv-op spv_decor +spv_op_decorate id decor value)
	(if name (. spv_gvars :insert name (list id type)))
	id)

(defun spv-module (model entry name interface)
	;the bytes of the module, model one of +spv_model
	(defq head (list) words (list +spv_magic +spv_version 0 (inc spv_bound) 0))
	(spv-op head +spv_op_capability +spv_capability_shader)
	(apply (const spv-op) (cat (list head +spv_op_ext_inst_import spv_glsl) (spv-str "GLSL.std.450")))
	(spv-op head +spv_op_memory_model +spv_addressing_logical +spv_memory_glsl450)
	(apply (const spv-op) (cat (list head +spv_op_entry_point model entry) (spv-str name) interface))
	;a fragment has its origin at the upper left, a compute module runs in
	;groups of so many
	(if (= model +spv_model_fragment) (spv-op head +spv_op_execution_mode entry +spv_mode_origin_upper_left))
	(if (= model +spv_model_gl_compute) (spv-op head +spv_op_execution_mode entry +spv_mode_local_size +sh_kernel_threads 1 1))
	(each (lambda (part) (each (# (push words %0)) part))
		(list head spv_decor spv_types spv_code))
	(join (map (# (char %0 4)) words) ""))

(defun shader-spirv (program)
	; (shader-spirv program) -> str
	;the entry point is fragment_main
	(sh-pixel-only program "SPIR-V")
	(spv-module-vars)
	(setq spv_glsl (spv-id))
	(defq entry (spv-id)
		frag_in (spv-port :nil :vec2 +spv_class_input +spv_decor_location 0) colour_out (spv-port :nil :vec4 +spv_class_output +spv_decor_location 0)
		block (spv-program program))
	;the inputs are copied from the block, the constants and the globals
	;are set, then main is called
	(spv-function entry :void (list) (lambda (pids)
			(spv-start program block)
			(spv-op spv_body +spv_op_store colour_out
				(spv-emit :vec4 +spv_op_function_call (. spv_fmap :find 'main) (spv-emit :vec2 +spv_op_load frag_in)))
			(spv-op spv_body +spv_op_return)))
	(spv-module +spv_model_fragment entry "fragment_main" (list frag_in colour_out)))

(defun shader-spirv-kernel (program)
	; (shader-spirv-kernel program) -> str
	;the entry point is kernel_main, a thread for each index of the range
	;of the block, from the first, those past its end do nothing. The
	;block is set 2 binding 0
	(unless (eql (shader-stage program) :kernel) (sh-err "not a kernel" 'main))
	(spv-module-vars)
	(setq spv_glsl (spv-id))
	(defq entry (spv-id) n (length (first (shader-full program)))
		ivec3 (spv-memo "ivec3" (lambda ()
				(defq id (spv-id))
				(spv-op spv_types +spv_op_type_vector id (spv-type :int) 3)
				id))
		gid_in (spv-id))
	(spv-op spv_types +spv_op_variable (spv-ptr "ivec3" ivec3 +spv_class_input) gid_in +spv_class_input)
	(spv-op spv_decor +spv_op_decorate gid_in +spv_decor_built_in +spv_builtin_global_invocation_id)
	(defq block (spv-program program))
	(spv-function entry :void (list) (lambda (pids)
			(spv-start program block)
			(defq gid (spv-id) pf (spv-id) pt (spv-id) lt (spv-id) lm (spv-id))
			(spv-op spv_body +spv_op_load ivec3 gid gid_in)
			(spv-op spv_body +spv_op_access_chain (elem-get block (inc n)) pf (first block) (spv-const :int n))
			(spv-op spv_body +spv_op_access_chain (elem-get block (+ n 2)) pt (first block) (spv-const :int (inc n)))
			(defq i (spv-emit :int +spv_op_i_add (spv-emit :int +spv_op_load pf) (spv-emit :int +spv_op_composite_extract gid 0))
				in (spv-emit :bool +spv_op_s_less_than i (spv-emit :int +spv_op_load pt)))
			(spv-op spv_body +spv_op_selection_merge lm +spv_selection_none)
			(spv-op spv_body +spv_op_branch_conditional in lt lm)
			(spv-op spv_body +spv_op_label lt)
			(spv-emit :void +spv_op_function_call (. spv_fmap :find 'main) i)
			(spv-op spv_body +spv_op_branch lm)
			(spv-op spv_body +spv_op_label lm)
			(spv-op spv_body +spv_op_return)))
	(spv-module +spv_model_gl_compute entry "kernel_main" (list gid_in)))

(defun shader-spirv-pair (vertex pixel &optional flat)
	; (shader-spirv-pair vertex pixel [flat]) -> (vertex_module fragment_module)
	;a vertex shader and a pixel shader that go together, to draw
	;triangles with. The entry points are vertex_main and fragment_main.
	;A pixel that is clear is thrown away, so it is not in the depth
	;buffer; of a flat pair, which has none, it is drawn, clear.
	;
	;The vertex module takes the attrs of a vertex at locations, in the
	;order the shader has them, and its inputs as a block, set 1 binding
	;0. It hands on each of its varyings, at a location. Where it puts a
	;vertex has z of -1 to 1 in view, a GPU of this kind has 0 to 1, so z
	;is moved as it leaves.
	;
	;The fragment module takes the varyings the pixel shader reads, at
	;the place each has in the vertex shader's list, its inputs as a
	;block, set 3 binding 0, and the size of the target, set 3 binding 1,
	;from which, and where the pixel is, comes the frag coord, y up, and
	;after it the jitter of the frame, (jitter). A
	;pixel whose alpha is under 1 in 255 is not drawn. The color leaves
	;with its alpha multiplied in, for a target that is blended that way.
	(shader-pair vertex pixel)
	(defq varyings (shader-varyings vertex))
	;the vertex module
	(spv-module-vars)
	(setq spv_glsl (spv-id))
	(defq entry (spv-id) ports (list)
		position_out (spv-port :nil :vec4 +spv_class_output +spv_decor_built_in +spv_builtin_position))
	(each (lambda ((name type)) (push ports (spv-port name type +spv_class_input +spv_decor_location (!)))) (shader-attrs vertex))
	(each (lambda ((name type)) (push ports (spv-port name type +spv_class_output +spv_decor_location (!)))) varyings)
	(defq block (spv-program vertex))
	(spv-function entry :void (list) (lambda (pids)
			(spv-start vertex block)
			;a varying that is not set is 0
			(each (lambda ((name type)) (spv-op spv_body +spv_op_store (first (spv-var name)) (spv-null type))) varyings)
			(defq p (spv-emit :vec4 +spv_op_function_call (. spv_fmap :find 'main))
				z (spv-emit :float +spv_op_composite_extract p 2) w (spv-emit :float +spv_op_composite_extract p 3)
				half (spv-const :float +spv_float_half))
			;its depth -1 to 1 made 0 to 1, or as it is if it is reversed,
			;(shader-reversed)
			(spv-op spv_body +spv_op_store position_out (if (shader-reversed vertex) p
				(spv-emit :vec4 +spv_op_composite_construct
					(spv-emit :float +spv_op_composite_extract p 0) (spv-emit :float +spv_op_composite_extract p 1)
					(spv-emit :float +spv_op_f_mul (spv-emit :float +spv_op_f_add z w) half) w)))
			(spv-op spv_body +spv_op_return)))
	(defq vertex_module (spv-module +spv_model_vertex entry "vertex_main" (cat (list position_out) ports)))
	;the fragment module
	(spv-module-vars)
	(setq spv_glsl (spv-id))
	(defq entry (spv-id) ports (list)
		coord_in (spv-port :nil :vec4 +spv_class_input +spv_decor_built_in +spv_builtin_frag_coord) colour_out (spv-port :nil :vec4 +spv_class_output +spv_decor_location 0))
	(each (lambda ((name type))
			(push ports (spv-port name type +spv_class_input +spv_decor_location (some (# (if (eql (first %0) name) (!))) varyings))))
		(shader-varyings pixel))
	(defq block (spv-program pixel) target (spv-block-var '(:vec2 :vec2) '(0 8) +spv_set_pixel 1))
	(spv-function entry :void (list) (lambda (pids)
			;the jitter, after the size of the target, before the globals
			;that may read it are set
			(defq jp (spv-id))
			(spv-op spv_body +spv_op_access_chain (third target) jp (first target) (spv-const :int 1))
			(spv-op spv_body +spv_op_store (first (spv-var 'sh_jitter)) (spv-emit :vec2 +spv_op_load jp))
			(spv-start pixel block)
			(defq coord (spv-emit :vec4 +spv_op_load coord_in) size (spv-id))
			(spv-op spv_body +spv_op_access_chain (second target) size (first target) (spv-const :int 0))
			(defq c (spv-emit :vec4 +spv_op_function_call (. spv_fmap :find 'main) (spv-emit :vec2 +spv_op_composite_construct
						(spv-emit :float +spv_op_composite_extract coord 0)
						(spv-emit :float +spv_op_f_sub (spv-emit :float +spv_op_composite_extract (spv-emit :vec2 +spv_op_load size) 1) (spv-emit :float +spv_op_composite_extract coord 1)))))
			;each part kept to 0 to 1. A pixel whose alpha is under 1 in 255
			;is not drawn, and the color leaves with its alpha multiplied in
			(defq f0 (spv-const :float 0) f1 (spv-const :float +spv_float_1)
				parts (map (# (spv-ext :float +spv_ext_f_clamp (spv-emit :float +spv_op_composite_extract c %0) f0 f1)) '(0 1 2 3))
				alpha (elem-get parts 3))
			(unless flat
				(defq lk (spv-id) lm (spv-id)
					thin (spv-emit :bool +spv_op_f_ord_less_than alpha (spv-const :float +spv_float_255th)))
				(spv-op spv_body +spv_op_selection_merge lm +spv_selection_none)
				(spv-op spv_body +spv_op_branch_conditional thin lk lm)
				(spv-op spv_body +spv_op_label lk)
				(spv-op spv_body +spv_op_kill)
				(spv-op spv_body +spv_op_label lm))
			(spv-op spv_body +spv_op_store colour_out (spv-emit :vec4 +spv_op_composite_construct
					(spv-emit :float +spv_op_f_mul (first parts) alpha) (spv-emit :float +spv_op_f_mul (second parts) alpha)
					(spv-emit :float +spv_op_f_mul (third parts) alpha) alpha))
			(spv-op spv_body +spv_op_return)))
	(list vertex_module (spv-module +spv_model_fragment entry "fragment_main" (cat (list coord_in colour_out) ports))))

(defun shader-spirv-vertex ()
	; (shader-spirv-vertex) -> str
	;the vertex shader that goes with every fragment shader, one triangle
	;that covers the target. Its uniform, set 1 binding 0, is the size of
	;the target, and it gives each pixel its frag coord, with y up. The
	;entry point is vertex_main.
	(spv-module-vars)
	(setq spv_glsl (spv-id))
	(defq entry (spv-id) index_in (spv-id) position_out (spv-id) frag_out (spv-id)
		block (spv-block-var '(:vec2) '(0) +spv_set_vertex))
	(spv-op spv_types +spv_op_variable (spv-ptr :int (spv-type :int) +spv_class_input) index_in +spv_class_input)
	(spv-op spv_decor +spv_op_decorate index_in +spv_decor_built_in +spv_builtin_vertex_index)
	(spv-op spv_types +spv_op_variable (spv-ptr :vec4 (spv-type :vec4) +spv_class_output) position_out +spv_class_output)
	(spv-op spv_decor +spv_op_decorate position_out +spv_decor_built_in +spv_builtin_position)
	(spv-op spv_types +spv_op_variable (spv-ptr :vec2 (spv-type :vec2) +spv_class_output) frag_out +spv_class_output)
	(spv-op spv_decor +spv_op_decorate frag_out +spv_decor_location 0)
	(spv-function entry :void (list) (lambda (pids)
			(defq two (spv-const :int 2) f2 (spv-const :float +spv_float_2)
				f1 (spv-const :float +spv_float_1) f0 (spv-const :float 0)
				vid (spv-emit :int +spv_op_load index_in)
				x (spv-emit :float +spv_op_convert_s_to_f (spv-emit :int +spv_op_bitwise_and (spv-emit :int +spv_op_shift_left_logical vid (spv-const :int 1)) two))
				y (spv-emit :float +spv_op_convert_s_to_f (spv-emit :int +spv_op_bitwise_and vid two))
				p (spv-id))
			(spv-op spv_body +spv_op_store position_out (spv-emit :vec4 +spv_op_composite_construct
					(spv-emit :float +spv_op_f_sub (spv-emit :float +spv_op_f_mul x f2) f1)
					(spv-emit :float +spv_op_f_sub (spv-emit :float +spv_op_f_mul y f2) f1) f0 f1))
			(spv-op spv_body +spv_op_access_chain (second block) p (first block) (spv-const :int 0))
			(spv-op spv_body +spv_op_store frag_out (spv-emit :vec2 +spv_op_f_mul
					(spv-emit :vec2 +spv_op_composite_construct x y) (spv-emit :vec2 +spv_op_load p)))
			(spv-op spv_body +spv_op_return)))
	(spv-module +spv_model_vertex entry "vertex_main" (list index_in position_out frag_out)))
