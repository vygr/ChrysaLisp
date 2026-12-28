;what the tests of the translators share: one bound by its CPU, and the
;native code it makes of some VP. Each translator is VP too, so this node
;runs that of any CPU
(import "lib/asm/boot_image.inc")
(import "lib/asm/lisp.inc")

(defq +tk_platforms ''((arm64 ARM64) (x86_64 AMD64) (x86_64 WIN64) (riscv64 RISCV64) (la64 LA64) (vp64 VP64)))

(defun tk-translator (cpu abi)
	; (tk-translator cpu abi) -> func
	(ffi (trans-name cpu abi)))

(defun tk-native (trans &rest insts)
	; (tk-native trans inst ...) -> :nil | str
	(trans (str (list "" insts))))

(defun tk-ints (native)
	; (tk-ints native) -> :nil | (num ...)
	;its code as 32 bit instructions
	(if native (map! (# (get-uint native (* 4 (!)))) '() 0 (/ (length native) 4))))
