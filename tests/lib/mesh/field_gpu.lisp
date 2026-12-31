(report-header "GPU: a field's grid on the GPU, the one numbers every time, and the grids of two chunks meet")

(import "lib/mesh/field.inc")
(import "lib/mesh/rock.inc")

;a machine makes its meshes on its GPU, or on its CPU if it has none, never
;some of each: what the GPU makes is its own to the last places of a float,
;and must be the same each time it is made, so two grids that share a face
;have the same numbers on it, and two levels or chunks made at other times
;meet with no seam
(cond
	((= (gpu-format) +gpu_code_none)
		(test-skip "a field on the GPU" "this node has no GPU"))
	(:t
		(bind '(fg_vals fg_bufs) (rock-form (doubles +double_1 +double_2 +double_3) (list +double_1 +double_1 +double_1) '() '()))
		(defq fg_field (field-load "lib/mesh/rock.shader") fg_step (const (recip (n2d 32))))
		(assert-true "a field the GPU's kernel was made for" (num? (third fg_field)))
		;its trial on this machine's GPU, (shader-gpu-kernel-tried): what it
		;found kept, and gone by again with no trial
		(defq fg_ways (filter (# (ends-with ".way" %0)) (first (dir-list "cache/gpu_ways"))))
		(assert-list-eq "the trial of a field's kernel is kept, each a way, the GPU or the CPU" '(:t :t) (list
			(nempty? fg_ways)
			(if (every (# (find (load (cat "cache/gpu_ways/" %0)) '("gpu" "cpu"))) fg_ways) :t)))
		(defun fg-noted ()
			; (fg-noted) -> ((time size ...) ...)
			;the notes there were, a trial writes its own again
			(map (# (pii-fstat (cat "cache/gpu_ways/" %0))) fg_ways))
		(defq fg_notes (fg-noted))
		(assert-true "a kernel tried before is had" (shader-gpu-kernel-tried (first fg_field)))
		(assert-list-eq "with no trial of it again" fg_notes (fg-noted))
		(defq fg_a (field-grid fg_field -33 -33 -33 2 fg_step 34 fg_vals fg_bufs)
			fg_b (field-grid fg_field -33 -33 -33 2 fg_step 34 fg_vals fg_bufs))
		(assert-true "the one grid each time" (every (const =) fg_a fg_b))
		;two grids side by side, the second from the first's last places on: the
		;face they share the same
		(defq fg_c (field-grid fg_field 33 -33 -33 2 fg_step 34 fg_vals fg_bufs)
			fg_face_a (list) fg_face_c (list))
		(each! (lambda ()
				(defq yz (!))
				(push fg_face_a (elem-get fg_a (+ (* yz 34) 33)))
				(push fg_face_c (elem-get fg_c (* yz 34))))
			'() 0 (* 34 34))
		(assert-true "two grids that share a face the same on it" (every (const =) fg_face_a fg_face_c))
		;a rock's mesh made twice the same bytes
		(defq fg_rock (# (rock-corners 40 (doubles +double_1 +double_2 +double_3) (list +double_1 +double_1 +double_1) '() '())))
		(assert-true "a rock's mesh the same each time" (every (const =) (fg_rock) (fg_rock)))
		(undef (env) 'fg_ways 'fg_t0 'fg_vals 'fg_bufs 'fg_field 'fg_step 'fg_a 'fg_b 'fg_c 'fg_face_a 'fg_face_c 'fg_rock)))
