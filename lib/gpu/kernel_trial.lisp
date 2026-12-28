;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The trial of a kernel on this machine's GPU, in a process of its own,
; (shader-gpu-kernel-tried) of lib/gpu/kernel.inc: its code and layout
; read from *sh_trial*.code and .layout, built, and .built left once the
; GPU's driver has built it, then gone. A trial that takes too long is
; killed, it leaves no .built, and its kernel is run on the CPU.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./compute.inc")

(defq at *sh_trial* mbox (mail-mbox))
(when (defq k (gpu-kernel (load (cat at ".code")) (first (read (string-stream (load (cat at ".layout")))))))
	;told by the host when it is built, (gpu-notify); a host too old to
	;tell leaves no .built, and the kernel is run on the CPU
	(when (gpu-notify k +gpu_tell_kernel mbox)
		(mail-read mbox)
		(save "built" (cat at ".built"))))
(pii-exit 0)
