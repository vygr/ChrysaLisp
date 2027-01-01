;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Shader language, triangles on the GPU of this node.
; A pair, a vertex shader and a pixel shader, made for the GPU the node
; has, MSL or SPIR-V as (gpu-format) says, to draw meshes with,
; (gpu-draw) of lib/gpu/compute.inc. The CPU draws the same pair with
; (shader-vp-draw-tris), lib/gpu/vp.inc.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./msl.inc")
(import "./spirv.inc")
(import "./compute.inc")

;what a back end makes of a pair of files for the GPU is kept, under the
;hash of the files and of the back end, as native code is. So a pair that
;has been met before is handed to the driver with nothing of it read
(defq +render_msl_by ''("lib/gpu/msl.inc" "lib/gpu/shader.inc")
	+render_spirv_by ''("lib/gpu/spirv.inc" "lib/gpu/shader.inc"))

(defun shader-pair-text (vertex pixel by ext make &optional kind)
	; (shader-pair-text vertex pixel by ext make [kind]) -> (vertex_stage fragment_stage)
	;the two stages of a pair, kept, both made if either is not there.
	;The fragment stage is written last, so if it is there both are. What
	;is kept of another make goes, the first time. kind is a word for a
	;pair made another way of the same two shaders, kept beside it
	(shader-sweep "gp" (list (shader-make +render_msl_by) (shader-make +render_spirv_by)))
	(defq name (cat "p" (shader-make by) (ifn kind "") "_" (elem-get vertex +program_key) "_" (elem-get pixel +program_key))
		path (cat (load-path) "lib/gpu/jit/" name))
	(cond
		((and (defq fragment (load (cat path ".f" ext))) (defq vertex_stage (load (cat path ".v" ext))))
			(list vertex_stage fragment))
		(:t (defq both (make))
			(save (first both) (cat path ".v" ext))
			(save (second both) (cat path ".f" ext))
			both)))

(defun shader-gpu-pair (vertex pixel &optional cull flat)
	; (shader-gpu-pair vertex pixel [cull flat]) -> :nil | pair
	;a vertex shader and a pixel shader that this node's GPU can draw
	;triangles with, (gpu-draw). :nil if it has none. With cull a triangle
	;that faces away is left out, :front those that face us, and a cull of
	;:flat is none and flat. A flat pair
	;has no depth buffer and puts what it draws where it goes, not over
	;what is there: for a frame that is all a pixel shader, which can then
	;be drawn some rows at a time, and it is a sample a pixel: a long shader of
	;a pair that is not flat may be run for each of its four, on an M4 four times
	;as slow. A pixel shader seen through, (defseen),
	;is hidden by what is nearer but hides nothing, (shader-seen). A vertex
	;shader whose depth is reversed, (defreversed), has nearer greater,
	;(shader-reversed). A pixel shader whose colour is a number, (defexact),
	;is a sample a pixel, (shader-exact). A pixel shader that reads buffers, (defbuffer), is
	;for a host that can, :nil on one too old. The host builds it on a thread of its own. It is let go of with
	;(gpu-pair-free)
	(defq flat (or flat (eql cull :flat)) layout (cat (char (length (shader-attrs vertex)) 1)
			(char (+ (cond ((or (not cull) (eql cull :flat)) +cull_none) ((eql cull :front) +cull_front) (+cull_back))
				(if flat +gpu_way_flat 0) (if (shader-seen pixel) +gpu_way_seen 0)
				(if (shader-reversed vertex) +gpu_way_reversed 0) (if (shader-exact pixel) +gpu_way_exact 0)) 1)
			(apply (const cat) (map (# (char (shader-size (second %0)) 1)) (shader-attrs vertex)))
			(char (length (shader-textures pixel)) 1)
			;how many of the attrs, the last, are an instance's
			(char (length (shader-instances vertex)) 1)
			;a bit for each picture read filtered, (shader-texture-mips)
			(char (shader-texture-mips pixel) 2)
			;how many buffers it reads, an older host has not looked for them
			(char (length (shader-buffers pixel)) 1)))
	(if (or (empty? (shader-buffers pixel)) (host-new? +host_can_pixel_buffers)) (case (gpu-format)
		(+gpu_code_msl (bind '(vertex_text fragment_text) (shader-pair-text vertex pixel +render_msl_by ".msl"
					;check off, the two it is called with are the two this was
					(# (shader-msl-pair vertex pixel flat)) (if flat "f")))
			(gpu-pair vertex_text fragment_text layout))
		(+gpu_code_spirv (bind '(vertex_module fragment_module) (shader-pair-text vertex pixel +render_spirv_by ".spv"
					;check off, as above
					(# (shader-spirv-pair vertex pixel flat)) (if flat "f")))
			(gpu-pair vertex_module fragment_module layout)))))
