;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Numbers of a file by their place in it, for the readers of sounds and
; films: 0 for one not all there, a file cut short, or one that points
; where it has nothing, reads as nothing there, and is no error.
;
; (byte-u8 data at) (byte-s8 data at), a byte; (byte-u16 data at)
; (byte-u32 data at), 2 and 4 low first; (byte-u16-be data at)
; (byte-u32-be data at), high first
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun byte-u8 (data at)
	; (byte-u8 data at) -> num
	;a byte of a file, 0 past its end: a file cut short, or one that points
	;where it has nothing, reads as nothing there, and is no error
	(if (< -1 at (length data)) (code data 1 at) 0))

(defun byte-s8 (data at)
	; (byte-s8 data at) -> num
	;a byte of -128 to 127, 0 past the file's end; of bytes known to be
	;there it is the core's (get-byte)
	(sign-extend (byte-u8 data at) 8))

(defun byte-u16 (data at)
	; (byte-u16 data at) -> num
	;two bytes, low first, 0 past the file's end
	(if (and (>= at 0) (<= (+ at 2) (length data))) (code data 2 at) 0))

(defun byte-u32 (data at)
	; (byte-u32 data at) -> num
	;four bytes, low first, 0 past the file's end
	(if (and (>= at 0) (<= (+ at 4) (length data))) (code data 4 at) 0))

(defun byte-u32-be (data at)
	; (byte-u32-be data at) -> num
	;four bytes high first, 0 past the file's end
	(if (and (>= at 0) (<= (+ at 4) (length data))) (code-be data 4 at) 0))

(defun byte-u16-be (data at)
	; (byte-u16-be data at) -> num
	;two bytes high first, 0 past the file's end
	(if (and (>= at 0) (<= (+ at 2) (length data))) (code-be data 2 at) 0))
