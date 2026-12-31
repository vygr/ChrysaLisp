(report-header "System: JPEG read, baseline and progressive, grey and Y Cb Cr 4:2:0 with restarts, against macOS's own reading of them")

(import "gui/canvas/lisp.inc")

(defun tj-pixels (canvas)
	(defq out (string-stream (cat "")))
	(pixmap-write (getf canvas +canvas_pixmap 0) out 32)
	(str out))

(defun tj-off (file mac)
	; (tj-off file mac) -> (most mean_by_100) | :nil
	;how far each byte of the pixels is from macOS's reading of the file
	(when (and (defq a (canvas-load file +load_flag_noswap)) (defq b (canvas-load mac +load_flag_noswap)))
		(defq pa (tj-pixels a) pb (tj-pixels b) most 0 sum 0)
		(when (= (length pa) (length pb))
			(each! (lambda () (defq d (abs (- (code pa 1 (!)) (code pb 1 (!))))) (setq most (max most d) sum (+ sum d))) '() 0 (length pa))
			(list most (/ (* sum 100) (length pa))))))

(assert-list-eq "its size, and 32 bits a pixel" '(32 32 32) (canvas-info "tests/system/data/jpg_grey.jpg"))
(defq tj_grey (tj-off "tests/system/data/jpg_grey.jpg" "tests/system/data/jpg_grey_mac.png"))
(assert-true "grey: every pixel within 2 of macOS's" (and tj_grey (<= (first tj_grey) 2)))
(defq tj_420 (tj-off "tests/system/data/jpg_420.jpg" "tests/system/data/jpg_420_mac.png"))
;macOS makes the colour of a 4:2:0 smooth as it is made bigger, this takes the
;nearest, which differs at a sharp edge of colour
(assert-true "4:2:0 with restarts: within 8 on the whole" (and tj_420 (<= (second tj_420) 800)))
(assert-eq "not a .jpg is not taken for one" :nil (JPG-load (string-stream "not a jpeg at all")))

;the same files made progressive by jpegtran, which keeps the numbers of
;every block as they were: the same pixels, to the byte
(defun tj-same (a b)
	(eql (tj-pixels (canvas-load a +load_flag_noswap)) (tj-pixels (canvas-load b +load_flag_noswap))))
;a file with no codes of its own has the standard's. This one was made with
;those, so with its DHT cut out it reads the same
(defun tj-no-dht (file)
	; (tj-no-dht file) -> canvas | :nil
	(defq data (load file) at 2 out (slice data 0 2))
	(while (/= (code data 1 (inc at)) 0xda)
		(defq len (+ 2 (<< (code data 1 (+ at 2)) 8) (code data 1 (+ at 3))))
		(if (/= (code data 1 (inc at)) 0xc4) (setq out (cat out (slice data at (+ at len)))))
		(setq at (+ at len)))
	(JPG-load (string-stream (cat out (slice data at -1)))))
(assert-list-eq "4:2:0 with no DHT, and grey and 4:2:0 made progressive, read as they do" '(:t :t :t)
	(list (eql (tj-pixels (tj-no-dht "tests/system/data/jpg_420.jpg")) (tj-pixels (canvas-load "tests/system/data/jpg_420.jpg" +load_flag_noswap)))
		(tj-same "tests/system/data/jpg_grey_prog.jpg" "tests/system/data/jpg_grey.jpg")
		(tj-same "tests/system/data/jpg_420_prog.jpg" "tests/system/data/jpg_420.jpg")))

;the inverse DCT a picture is read with takes only the rows of a block that
;have a number, and of each only as far as its last. It gives the pixels of
;the plain one, every sum of every pixel, to the byte
(ffi "lib/image/jpg_idct" tj-idct-plain)
(ffi "lib/image/jpg_idcts" tj-idct-blocks)
(defq tj_seed 12345 tj_wrong 0 tj_t (fill (nums) 64 0) tj_c (fill (nums) 64 0)
	tj_ones (fill (nums) 64 1))
(defun tj-rnd (n)
	(setq tj_seed (logand (+ (* tj_seed 6364136223846793005) 1442695040888963407) 0x7fffffffffffffff))
	(% (>> tj_seed 33) n))
(defun tj-blocks (coefs qn count)
	;count blocks of numbers, each by a table: a block a call of the plain
	;one, and all of them in one of the other
	(defq pw (* count 8) plain (str-alloc (* pw 8)) rows (str-alloc (* pw 8)))
	(each! (lambda () (defq base (* (!) 64))
			(tj-idct-plain (nums-mul (slice coefs base (+ base 64)) qn) tj_t *jpg_kflat* plain (* (!) 8) pw)) '() 0 count)
	(tj-idct-blocks coefs 0 qn tj_c (fill (nums) 64 77) *jpg_kflat* rows 0 pw count)
	(unless (eql plain rows) (++ tj_wrong)))
(tj-blocks (fill (nums) 64 0) tj_ones 1)
(each! (lambda () (defq at (!))
		(each (lambda (val) (defq b (fill (nums) 64 0)) (elem-set b at val) (tj-blocks b tj_ones 1))
			'(1 -1024 20000)))
	'() 0 64)
(defq tj_none tj_wrong tj_qn (reduce! (# (push %0 (+ 1 (tj-rnd 60)))) '() (nums) 0 64))
(times 100
	(defq b (fill (nums) 64 0))
	(times (+ 1 (tj-rnd 6)) (elem-set b (+ (* 8 (tj-rnd 3)) (tj-rnd 3)) (- (tj-rnd 400) 200)))
	(tj-blocks b tj_qn 1))
(defq tj_low tj_wrong)
(times 100
	(defq n (+ 1 (tj-rnd 5)) b (fill (nums) (* n 64) 0))
	(times (tj-rnd (* n 64)) (elem-set b (tj-rnd (* n 64)) (- (tj-rnd 2048) 1024)))
	(tj-blocks b tj_qn n))
(times 10
	(defq n (+ 1 (tj-rnd 5)) b (reduce! (# (push %0 (- (tj-rnd 2048) 1024))) '() (nums) 0 (* n 64)))
	(tj-blocks b tj_qn n))
(assert-list-eq "the blocks that differ: of nothing or of one number in each place, then of a few low ones by a table, then of any, thin and full, several a call"
	'(0 0 0) (list tj_none tj_low tj_wrong))

;files that are damaged: a scan by a code that is not there, a component of
;no size, a band past the end of a block, a second frame of another size, and
;any few bytes of the head changed. Read or not, the node is there after
(defun tj-hurt (file &rest changes)
	; (tj-hurt file at byte ...) -> :t | :nil
	;is a file read with those of its bytes changed
	(defq data (load file))
	(each (lambda ((at byte)) (setq data (cat (slice data 0 at) (char byte) (slice data (inc at) -1)))) (partition changes 2))
	(if (JPG-load (string-stream data)) :t))
(defq tj_file "tests/system/data/jpg_grey_prog.jpg" tj_data (load tj_file)
	tj_sof (first (first (first (substr tj_data "\xff\xc2")))) tj_sos (first (first (first (substr tj_data "\xff\xda")))))
(assert-list-eq "its codes made a scan, a component of a sampling of 0 or of 15, a picture of no height or no width" '(:nil :nil :nil :nil :nil :nil)
	(cat (list (tj-hurt tj_file 102 0xda)) (map (# (tj-hurt tj_file (+ tj_sof 11) %0)) '(0x01 0x10 0xff))
		(list (tj-hurt tj_file (+ tj_sof 5) 0 (+ tj_sof 6) 0) (tj-hurt tj_file (+ tj_sof 7) 0 (+ tj_sof 8) 0))))
(assert-list-eq "a scan of no components, of a DC code not given, of a component that is not there, of a band to past 63" '(:nil :nil :nil :nil)
	(list (tj-hurt tj_file (+ tj_sos 4) 0) (tj-hurt tj_file (+ tj_sos 6) 0x30) (tj-hurt tj_file (+ tj_sos 5) 99) (tj-hurt tj_file (+ tj_sos 7) 1 (+ tj_sos 8) 200)))
(defq tj_seed 5)
(times 40
	(defq data (load (if (even? (!)) tj_file "tests/system/data/jpg_420_prog.jpg")))
	(times 3 (setq data (cat (slice data 0 (defq at (+ 2 (tj-rnd 600)))) (char (tj-rnd 256)) (slice data (inc at) -1))))
	(defq size (JPG-info (string-stream data)))
	(if (<= (max (first size) (second size)) 256) (JPG-load (string-stream data))))
(assert-true "40 damaged in the head, and the node is there" (list? (JPG-info (string-stream tj_data))))

(undef (env) 'tj-hurt 'tj_file 'tj_data 'tj_sof 'tj_sos 'tj-pixels 'tj-off 'tj-same 'tj-no-dht 'tj-rnd 'tj-blocks 'tj-idct-plain 'tj-idct-blocks
	'tj_grey 'tj_420 'tj_seed 'tj_none 'tj_low 'tj_wrong 'tj_t 'tj_c 'tj_ones 'tj_qn)
