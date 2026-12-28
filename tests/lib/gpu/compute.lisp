(report-header "GPU compute: a buffer written and read back, and a kernel run over one")

(import "lib/gpu/compute.inc")
(import "lib/gpu/shader.inc")
(import "lib/consts/numbers.inc")

;a run, a draw of a list of meshes and of their instances, is the frame of
;a draw of each, to the byte
(assert-eq "a run of draws is each of them"
	(gpu-draw-frame '((1 2 "vertex" "pixels" (7 8)) (3 10 "abc" "defgh" (9) 20) (3 11 "abc" "defgh" (9) 0) (3 12 "abc" "defgh" (9) 22) (1 4 "" "")))
	(gpu-draw-frame '((1 2 "vertex" "pixels" (7 8)) (3 (10 11 12) "abc" "defgh" (9) (20 0 22)) (1 4 "" ""))))

;n floats, 32 bits each, as a GPU has them, made from doubles
(defun gc-floats (vals)
	(nums-convert (apply (const doubles) vals) (floats)))

(defq gc_format (gpu-format))
(cond
	((= gc_format +gpu_code_none)
		(test-skip "GPU compute" "this node has no GPU"))
	(:t
		;a buffer, bytes written and the same read back
		(defq gc_bytes (apply (const cat) (map! (# (char (!))) '() 0 256)) gc_b (gpu-buffer 1024))
		(assert-true "a buffer of the GPU" (num? gc_b))
		(assert-true "written" (and (gpu-write gc_b 0 gc_bytes) (gpu-write gc_b 256 gc_bytes)))
		(assert-eq "and the same read back" (cat gc_bytes gc_bytes) (gpu-read gc_b 0 512))
		(assert-eq "a part of it" (slice gc_bytes 16 48) (gpu-read gc_b 272 32))
		(assert-eq "none past its end" :nil (gpu-read gc_b 1000 32))
		;read into a block that is shared, at a place in it, no str between
		(defq gc_blk (buf 512))
		(assert-eq "a read into a buf gives the buf" gc_blk (gpu-read gc_b 16 32 gc_blk 100))
		(assert-eq "its bytes are where they were asked for" (slice gc_bytes 16 48) (buf-get gc_blk 100 32))
		(assert-eq "and nothing before them" 0 (buf-get gc_blk 99 +type_ubyte))
		(assert-eq "nor after" 0 (buf-get gc_blk 132 +type_ubyte))
		(gpu-read gc_b 0 256 gc_blk 256)
		(assert-eq "up to the end of it" gc_bytes (buf-get gc_blk 256 256))
		(assert-error "a read past the end of a buf is refused" (gpu-read gc_b 0 256 gc_blk 257) {A read past the end of a buf !})
		(assert-eq "and wrote nothing" gc_bytes (buf-get gc_blk 256 256))
		(gpu-buffer-free gc_b)

		;a kernel: each float doubled, then times a scale and plus an add, of
		;a block of uniforms
		(defq gc_n 256 gc_in (gc-floats (map! (# (n2d (- (!) 100))) '() 0 gc_n)))
		(cond
			((= gc_format +gpu_code_msl)
				(defq gc_double (gpu-kernel (cat
							"#include <metal_stdlib>\n"
							"using namespace metal;\n"
							"kernel void kernel_main(device const float *src [[buffer(0)]],\n"
							"	device float *dst [[buffer(1)]], uint i [[thread_position_in_grid]])\n"
							"{ dst[i] = src[i] * 2.0; }\n")
						'(1 1 0 64 1 1))
					gc_scale (gpu-kernel (cat
							"#include <metal_stdlib>\n"
							"using namespace metal;\n"
							"struct block { float scale; float add; };\n"
							"kernel void kernel_main(constant block &u [[buffer(0)]],\n"
							"	device const float *src [[buffer(1)]], device float *dst [[buffer(2)]],\n"
							"	uint i [[thread_position_in_grid]])\n"
							"{ dst[i] = src[i] * u.scale + u.add; }\n")
						'(1 1 1 64 1 1))))
			((= gc_format +gpu_code_spirv)
				;the same two as SPIR-V, compute_double.comp and compute_scale.comp
				;made by glslangValidator -V -e kernel_main --source-entrypoint main
				(defq gc_double (gpu-kernel (load "tests/gpu/compute_double.spv") '(1 1 0 64 1 1))
					gc_scale (gpu-kernel (load "tests/gpu/compute_scale.spv") '(1 1 1 64 1 1))))
			(:t (defq gc_double :nil gc_scale :nil)))
		(cond
			((not gc_double)
				(test-skip "a kernel" "no kernel of this GPU's language"))
			(:t
				(defq gc_src (gpu-buffer (* 4 gc_n)) gc_dst (gpu-buffer (* 4 gc_n)))
				(gpu-write gc_src 0 gc_in)
				(assert-true "a kernel run over 256 floats" (gpu-run gc_double (list gc_src gc_dst) :nil (list (/ gc_n 64) 1 1)))
				(assert-eq "each one doubled"
					(gc-floats (map! (# (n2d (* 2 (- (!) 100)))) '() 0 gc_n))
					(gpu-read gc_dst 0 (fill (floats) gc_n +float_0)))
				(assert-true "a kernel with uniforms"
					(gpu-run gc_scale (list gc_src gc_dst) (gc-floats (list +double_3 +double_1)) (list (/ gc_n 64) 1 1)))
				(assert-eq "each one times 3 and plus 1"
					(gc-floats (map! (# (n2d (+ 1 (* 3 (- (!) 100))))) '() 0 gc_n))
					(gpu-read gc_dst 0 (fill (floats) gc_n +float_0)))
;a ticket's work said over by mail, (gpu-notify), on a host that can
				(when (host-new? +host_can_post)
					(defq gc_mbox (mail-mbox) gc_t (gpu-dispatch gc_double (list gc_src gc_dst) :nil (list (/ gc_n 64) 1 1)))
					(assert-true "the host will say when a ticket's work is over" (gpu-notify gc_t +gpu_tell_ticket gc_mbox))
					(assert-eq "and does, by mail, a long, 1" 1 (get-long (mail-read gc_mbox) 0))
					(gpu-take gc_t)
					(assert-true "a kernel built, said at once" (gpu-notify gc_double +gpu_tell_kernel gc_mbox))
					(assert-eq "by mail" 1 (get-long (mail-read gc_mbox) 0)))
				(gpu-buffer-free gc_src)
				(gpu-buffer-free gc_dst)
				(gpu-kernel-free gc_double)
				(gpu-kernel-free gc_scale)))))

(undef (env) 'gc-floats 'gc_format 'gc_bytes 'gc_b 'gc_blk 'gc_n 'gc_in 'gc_double 'gc_scale 'gc_src 'gc_dst)
