;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what the kernels of a language model share: their buffers, the halves that
; scales and biases are kept in, and a row's parts added up
;
; Every kernel has the same three buffers, so the Lisp has one list of them
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/language/sizes.inc")

;a layer's weights, what is being worked on, and what is kept from token to token
(defbuffer weights :int :read)
(defbuffer work :float :write)
(defbuffer state :float :write)

(defun half :float (:int at i)
	;a float kept in its top 16 bits, two to an int
	(defq both (elem-get weights (+ at (>> i 1))))
	(bits-float (if (= (logand i 1) 0) (<< both 16) (logand both 0xffff0000))))

(defun parts-sum :float (:int at count)
	(defq sum 0.0)
	(for (k 0 +parts_most)
		(when (>= k count) (break))
		(setq sum (+ sum (elem-get work (+ at k)))))
	sum)

(defun work4 :vec4 (:int at)
	(vec4 (elem-get work at) (elem-get work (+ at 1)) (elem-get work (+ at 2)) (elem-get work (+ at 3))))

(defun halves4 :vec4 (:int at)
	;four floats kept in their top 16 bits, two to an int, the low one first
	(defq a (elem-get weights at) b (elem-get weights (+ at 1)))
	(vec4 (bits-float (<< a 16)) (bits-float (logand a 0xffff0000)) (bits-float (<< b 16)) (bits-float (logand b 0xffff0000))))

(defun bytes4 :vec4 (:int at)
	(* (unpack-unorm (elem-get weights at)) 255.0))

(defun groups-dot :float (:int bytes scales biases x count)
	;so many groups of a row by the numbers at x
	(defq sum 0.0 b bytes v x)
	(for (g 0 +part_groups)
		(when (>= g count) (break))
		(defq dots 0.0 all 0.0)
		(for (k 0 +group_ints)
			(defq four (work4 v))
			(setq all (+ all (dot four (vec4 1.0))) dots (+ dots (dot four (bytes4 b))) b (+ b 1) v (+ v 4)))
		(setq sum (+ sum (* (half scales g) dots) (* (half biases g) all))))
	sum)

(defun sigmoid :float (:float x)
	(/ 1.0 (+ 1.0 (exp (- x)))))

(defun silu :float (:float x)
	(* x (sigmoid x)))

(defun under-root :float (:float x)
	;one over the root of a mean of squares
	(/ 1.0 (sqrt (+ x 1e-6f))))

(defun turned-by :float (:float x y :int c turns :float place)
	;a number of a head turned by where its token is, y the other of its pair: a turn of each pair is so much slower
	;than that of the one before, ten million times in all
	(defq low (< c turns) j (if low c (- c turns))
		angle (* place (exp (* (/ (float j) (float turns)) -16.118095651f))))
	(+ (* x (cos angle)) (* (if low (- y) y) (sin angle))))

(defun turned :float (:float x y :int c :float place)
	(turned-by x y c +full_turned place))

(defun rest-of :int (:int c turns)
	(if (< c turns) (+ c turns) (- c turns)))

(defun other-of :int (:int c)
	(rest-of c +full_turned))
