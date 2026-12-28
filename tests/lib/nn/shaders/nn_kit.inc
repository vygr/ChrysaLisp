;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What the modules of the kernels of lib/nn/shaders/ share: a kernel run
; by the CPU's native code, never a GPU, over small buffers of the test's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/gpu/vp.inc")
(import "lib/consts/numbers.inc")

;how near a float a kernel gave is to be to what it should be
(defq +nk_near (n2d 0.0001)
	;and what a buffer to be written holds before, no answer of a test
	+nk_unset (n2f -999))

(defun nk-floats (vals)
	; (nk-floats (num ...)) -> floats
	;the numbers as a float buffer, of any kind each
	(reduce (# (push %0 (n2f %1))) vals (cap (length vals) (floats))))

(defun nk-doubles (vals)
	; (nk-doubles (num ...)) -> doubles
	(nums-convert (nk-floats vals) (doubles)))

(defun nk-room (n)
	; (nk-room n) -> floats
	;a float buffer to be written
	(fill (cap n (floats)) n +nk_unset))

(defun nk-ints (vals)
	; (nk-ints (num ...)) -> str
	;the numbers as an int buffer
	(defq buf (str-alloc (* (length vals) +int_size)))
	(each (# (set-int buf (* (!) +int_size) %0)) vals)
	buf)

(defun nk-list (buf)
	; (nk-list buf) -> (num ...)
	;an int buffer's numbers
	(map! (# (get-int buf (* (!) +int_size))) '() 0 (/ (length buf) +int_size)))

(defun nk-run (file vals n bufs)
	; (nk-run file ((name val) ...) n (buf ...)) -> (buf ...)
	;a kernel run for each index to n
	(defq program (shader-load file) native (shader-vp-kernel program))
	(shader-vp-run program native (shader-vp-frame program native vals) 0 n bufs)
	bufs)

(defun nk-near (want got)
	; (nk-near want got) -> want | got
	;what was wanted if all that was got is that near to it, else what was
	;got, for a failure to show
	(setq want (nums-convert want (floats)))
	(if (and (= (length want) (length got))
			(every (# (< (abs (- (n2d %0) (n2d %1))) +nk_near)) want got)) want got))

(defun nk-dot (a b)
	; (nk-dot floats floats) -> floats
	;the sum of the products, as a buffer of the one
	(floats (nums-dot a b)))

(defun nk-seeded (seed n)
	; (nk-seeded seed n) -> floats
	;whole numbers from -4 to 4, the same each time, so what they sum to in
	;a small layer is exact in a float
	(defq out (cap n (floats)))
	(times n (push out (n2f (- (% (+ (* (!) (!) 7) (* (!) seed) seed) 9) 4))))
	out)
