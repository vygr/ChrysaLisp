;;;;;;;;;;;;;;;;
; func structure
;;;;;;;;;;;;;;;;

(import "sys/list/struct.inc")

(structure +fn_header +ln_fnode_size
	(ushort length)
	(ushort entry)
	(ushort links)
	(ushort paths)
	(ushort stack)
	(offset pathname))

(defun code-align (cpu)
	; (code-align cpu) -> num
	;what a CPU's code is aligned to, where each function starts and its
	;entry: in its file, in a boot image and in a block the loader packs.
	;(vp-calign) is the op, made this by the CPU's translator, lib/trans/,
	;and the maker of a boot image pads by it, lib/asm/boot_image.inc. An
	;x86_64 has no branch across a boundary of 32 bytes, nor one that ends
	;on one, lib/trans/x86_64.vp, so its functions are on 32, or where a
	;branch lay would be moved by whatever was packed before it
	(if (eql (str cpu) "x86_64") 32 +ptr_size))
