(import "lib/task/options.inc")
(import "lib/gpu/shader.inc")
(import "lib/gpu/glsl.inc")
(import "lib/gpu/msl.inc")
(import "lib/gpu/spirv.inc")
(import "lib/gpu/vp.inc")

(defq usage `(
(("-h" "--help")
"Usage: shader [options] file

    options:
        -h --help: this help info.
        -t --target name: what to show, default glsl.
            glsl    GLSL text, for OpenGL and WebGL.
            msl     Metal Shading Language text, for Apple.
            spirv   a SPIR-V module, for Vulkan, as a listing.
            vp      VP assembler source, the native code back end.
                    Of a pixel shader, a vertex shader, or each
                    function of a file of functions for Lisp.
            tree    the checked, typed tree the back ends are given.
        -v --vertex: the vertex shader that goes with every
            fragment shader, for msl and spirv.
        -p --pair file: the other shader of a pair, a vertex shader
            and a pixel shader that go together, in either order, for
            glsl, msl and spirv. Both halves are shown. With -o they
            are written to the file's name with .vert and .frag on.
        -o --out file: write it to a file. A spirv module is
            then written as the binary a driver, or spirv-dis,
            takes, not as a listing.

    Compiles a shader in the shader language, and shows what
    it is compiled to, or writes it to a file for use outside
    ChrysaLisp. See docs/ai_digest/shader_language.md.

    shader apps/demos/surface/surface.shader
    shader -t vp lib/gpu/shaders/mesh_vertex.shader
    shader -t msl -o surface.metal apps/demos/surface/surface.shader
    shader -t spirv -o surface.spv apps/demos/surface/surface.shader
    shader -p lib/gpu/shaders/mesh_lit.shader lib/gpu/shaders/mesh_vertex.shader")
(("-t" "--target") ,(opt-str 'opt_t))
(("-v" "--vertex") ,(opt-flag 'opt_v))
(("-p" "--pair") ,(opt-str 'opt_p))
(("-o" "--out") ,(opt-str 'opt_o))
))

;the names of the SPIR-V instructions the back end makes
(defq *spv_names* (scatter (Fmap 31)
		+spv_op_ext_inst_import "OpExtInstImport" +spv_op_ext_inst "OpExtInst"
		+spv_op_memory_model "OpMemoryModel" +spv_op_entry_point "OpEntryPoint"
		+spv_op_execution_mode "OpExecutionMode" +spv_op_capability "OpCapability"
		+spv_op_type_void "OpTypeVoid" +spv_op_type_bool "OpTypeBool"
		+spv_op_type_int "OpTypeInt" +spv_op_type_float "OpTypeFloat"
		+spv_op_type_vector "OpTypeVector" +spv_op_type_struct "OpTypeStruct"
		+spv_op_type_pointer "OpTypePointer" +spv_op_type_function "OpTypeFunction"
		+spv_op_constant_true "OpConstantTrue"
		+spv_op_constant_false "OpConstantFalse" +spv_op_constant "OpConstant"
		+spv_op_constant_null "OpConstantNull" +spv_op_function "OpFunction"
		+spv_op_function_parameter "OpFunctionParameter"
		+spv_op_function_end "OpFunctionEnd" +spv_op_function_call "OpFunctionCall"
		+spv_op_variable "OpVariable" +spv_op_load "OpLoad" +spv_op_store "OpStore"
		+spv_op_access_chain "OpAccessChain" +spv_op_decorate "OpDecorate"
		+spv_op_member_decorate "OpMemberDecorate"
		+spv_op_vector_shuffle "OpVectorShuffle"
		+spv_op_composite_construct "OpCompositeConstruct"
		+spv_op_composite_extract "OpCompositeExtract"
		+spv_op_composite_insert "OpCompositeInsert"
		+spv_op_convert_f_to_s "OpConvertFToS"
		+spv_op_convert_s_to_f "OpConvertSToF" +spv_op_s_negate "OpSNegate"
		+spv_op_f_negate "OpFNegate" +spv_op_i_add "OpIAdd" +spv_op_f_add "OpFAdd"
		+spv_op_i_sub "OpISub" +spv_op_f_sub "OpFSub" +spv_op_i_mul "OpIMul"
		+spv_op_f_mul "OpFMul" +spv_op_s_div "OpSDiv" +spv_op_f_div "OpFDiv"
		+spv_op_f_mod "OpFMod" +spv_op_dot "OpDot"
		+spv_op_logical_equal "OpLogicalEqual"
		+spv_op_logical_not_equal "OpLogicalNotEqual"
		+spv_op_logical_or "OpLogicalOr" +spv_op_logical_and "OpLogicalAnd"
		+spv_op_logical_not "OpLogicalNot" +spv_op_i_equal "OpIEqual"
		+spv_op_i_not_equal "OpINotEqual" +spv_op_s_greater_than "OpSGreaterThan"
		+spv_op_s_greater_than_equal "OpSGreaterThanEqual"
		+spv_op_s_less_than "OpSLessThan"
		+spv_op_s_less_than_equal "OpSLessThanEqual"
		+spv_op_f_ord_equal "OpFOrdEqual"
		+spv_op_f_unord_not_equal "OpFUnordNotEqual"
		+spv_op_f_ord_less_than "OpFOrdLessThan"
		+spv_op_f_ord_greater_than "OpFOrdGreaterThan"
		+spv_op_f_ord_less_than_equal "OpFOrdLessThanEqual"
		+spv_op_f_ord_greater_than_equal "OpFOrdGreaterThanEqual"
		+spv_op_shift_left_logical "OpShiftLeftLogical"
		+spv_op_bitwise_and "OpBitwiseAnd" +spv_op_loop_merge "OpLoopMerge"
		+spv_op_selection_merge "OpSelectionMerge" +spv_op_label "OpLabel"
		+spv_op_branch "OpBranch" +spv_op_branch_conditional "OpBranchConditional"
		+spv_op_return "OpReturn" +spv_op_return_value "OpReturnValue"))

(defun spirv-operands (op args)
	;the words of an instruction as text. The two instructions the back
	;end makes that hold a name have it shown as the name.
	(defq at (case op (+spv_op_ext_inst_import 1) (+spv_op_entry_point 2) (:t :nil)))
	(cond
		(at (defq text (apply (const cat) (map! (# (char %0 4)) (list args) at))
				end (find "\x00" text)
				used (inc (/ end 4)))
			;the words before the name, the name, the words after, into the
			;one list
			(map! (const str) (list args) (+ at used) -1
				(push (map! (const str) (list args) 0 at)
					(cat "\q" (slice text 0 end) "\q"))))
		((map (const str) args))))

(defun spirv-listing (module)
	;an instruction to a line, its name and its words. It is a plain
	;listing, the ids are not named, spirv-dis does that from the binary
	(defq words (map! (# (logand (code module 4 (* (!) 4)) 0xffffffff)) '() 0 (/ (length module) 4))
		lines (list (cat "; SPIR-V, " (str (length module)) " bytes, "
				(str (dec (elem-get words 3))) " ids")) i 5 n (length words))
	(while (< i n)
		(defq len (max 1 (>> (elem-get words i) 16)) op (logand (elem-get words i) 0xffff))
		(push lines (join (cat (list (ifn (. *spv_names* :find op) (cat "Op" (str op))))
					(spirv-operands op (slice words (inc i) (+ i len)))) " "))
		(setq i (+ i len)))
	(join lines "\n"))

(defun tree-listing (program)
	;the program, a declaration to a line
	(bind '(inputs consts globals funcs &ignore) (shader-full program))
	;each kind collected into the one list, the inputs' made by a map
	(defq lines (map (# (cat "input " (str %0))) inputs))
	(map! (# (cat "const " (str %0))) (list consts) 0 -1 lines)
	(map! (# (cat "global " (str %0))) (list globals) 0 -1 lines)
	(each (lambda ((name type params block))
			(push lines "" (cat "func " (str name) " " (str type) " " (str params)))
			(map! (# (cat "\t" (str %0))) (list block) 0 -1 lines)) funcs)
	(join lines "\n"))

(defun vp-listing (program)
	;the VP source of the native code of a program, whatever kind it is.
	;A vertex shader places vertices. A pixel shader that reads varyings
	;fills triangles, one that reads none shades a tile. A file of
	;functions is a native function for each, one after another
	(defq name "lib/gpu/jit/shader" stage (shader-stage program))
	(cond
		((eql stage :vertex) (first (sv-vertex-source program name)))
		((eql stage :func)
			(join (map (lambda ((fname &ignore))
						(sv-func-source program fname (cat name "_" (str fname))))
					(shader-funcs program)) "\n"))
		((nempty? (shader-varyings program)) (first (sv-fill-source program name)))
		((first (sv-source program name)))))

(defun main ()
	;initialize pipe details and command args, abort on error
	(and
		(defq stdio (create-stdio))
		(defq opt_t "glsl" opt_v :nil opt_p :nil opt_o :nil args (options stdio usage))
		(cond
			((and opt_p (= (length args) 2))
				;a pair, the two files in either order
				(defq one (shader-load (second args)) two (shader-load opt_p) target (sym opt_t)
					vertex (if (eql (shader-stage one) :vertex) one two)
					pixel (if (eql (shader-stage one) :vertex) two one)
					pair (cond
						((eql target 'glsl) (shader-glsl-pair vertex pixel))
						((eql target 'msl) (shader-msl-pair vertex pixel))
						((eql target 'spirv) (shader-spirv-pair vertex pixel))))
				(cond
					((not pair) (print (second (first usage))))
					(opt_o (save (first pair) (cat opt_o ".vert")) (save (second pair) (cat opt_o ".frag")))
					((eql target 'spirv)
						(print "; the vertex module") (print (spirv-listing (first pair)))
						(print "; the fragment module") (print (spirv-listing (second pair))))
					(:t (print "// the vertex shader") (print (first pair))
						(print "// the fragment shader") (print (second pair)))))
			((and (not opt_v) (/= (length args) 2))
				(print (second (first usage))))
			(:t (defq program (if (> (length args) 1) (shader-load (second args)))
					target (sym opt_t)
					out (cond
						((eql target 'glsl) (shader-glsl program))
						((eql target 'msl)
							(if opt_v (shader-msl-vertex) (shader-msl program)))
						((eql target 'spirv)
							(defq module (if opt_v (shader-spirv-vertex) (shader-spirv program)))
							(if opt_o module (spirv-listing module)))
						((eql target 'vp) (vp-listing program))
						((eql target 'tree) (tree-listing program))))
				(cond
					((not out) (print (second (first usage))))
					(opt_o (save out opt_o))
					((print out)))))))
