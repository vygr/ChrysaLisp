;the calls of the host's GPU table, src/host/gpu_sdl3.cpp, in the order of
;its host_gpu_funcs and of the methods of :host_gpu, sys/gpu/class.inc, by
;which (gpu-call) says the one it wants
(enums +gpu 0
	(enum format buffer_create buffer_destroy buffer_write buffer_read done take
		kernel_create kernel_destroy dispatch
		pair_create pair_destroy mesh_create mesh_destroy picture_create picture_destroy
		target_create target_destroy draw notify batch))

;the language a GPU is given its code in, what +gpu_format gives, none if
;there is no GPU
(enums +gpu_code 0
	(enum none msl spirv))

;what +gpu_notify is to tell of: a ticket, its work over, a kernel, built or
;failed, or the pair that kept the last draw from being drawn
(enums +gpu_tell 0
	(enum ticket kernel pair))

;one of a list of kernels, +gpu_batch, src/host/gpu_sdl3.cpp: the handle of each of its
;buffers is after it, then its block, uniforms bytes, and the next is size_of bytes on from it
(structure +gpu_batched 0
	(long kernel)
	(int size_of uniforms x y z buffers))

;where +gpu_draw draws: a target of this node, read back from it, a texture
;of the GUI's, or a target of this node, kept there on the GPU
(enums +gpu_into 0
	(enum target gui keep))

;how a pair draws, in the second byte of its layout, +gpu_pair_create, above
;its cull, +cull of lib/gpu/shader.inc, the two low bits: flat, seen through,
;its depth reversed, and exact, a sample a pixel
(bits +gpu_way 2
	(bit flat seen reversed exact))
