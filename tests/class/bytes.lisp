;assures class/shorts class/ints
(report-header "Raw kinds: bytes, shorts and ints, storage of raw bits at their width")
(import "lib/consts/numbers.inc")

;an element is its bits: read as a num, never sign extended; written, its
;low bits. They are arrays and not nums, no maths
(test-cases
	(str (bytes 1 255 256 -1)) "(1 255 0 255)"
	(str (shorts 1 -1 65536 70000)) "(1 65535 0 4464)"
	(str (ints 1 -1 4294967296)) "(1 4294967295 0)"
	(type-of (shorts 1)) '(:seq :array :shorts))

;each of the storage operations, at the narrowest and the widest
(each (lambda (make name)
		(defq a (make 10 20 30 40))
		(assert-eq (cat name " slice, and reversed") "((20 30) (40 30 20 10))" (str (list (slice a 1 3) (reverse a))))
		(assert-eq (cat name " cat") "(10 20 30 40 10 20 30 40)" (str (cat a a)))
		;a rfind is past the match, as a nums has it
		(assert-list-eq (cat name " find, rfind, and not there") '(2 3 :nil) (list (find 30 a) (rfind 30 a) (find 99 a)))
		(assert-list-eq (cat name " eql, and not to another kind") '(:t :nil)
			(list (eql (make 1 2) (make 1 2)) (eql (make 1 2) (nums 1 2))))
		(assert-eq (cat name " push") "(10 20 30 40 50 60)" (str (push (cat a) 50 60)))
		(assert-eq (cat name " pop") "(40 (10 20 30))" (str (list (pop (defq b (cat a))) b)))
		(assert-eq (cat name " elem-set") "(10 99 30 40)" (str (elem-set (cat a) 1 99)))
		(assert-list-eq (cat name " elem-erase, in Lisp and native") '("(10 40 30)" "(10 40 30)")
			(list (str (elem-erase (cat a) 1)) (str ((ffi "class/array/lisp_erase") (cat a) 1))))
		(assert-eq (cat name " elem-erase2") "(30 40)" (str (elem-erase2 (cat a) 0)))
		(assert-eq (cat name " splice") "(10 20 30)" (str (splice a a (nums 0 2 2 3)))))
	(list bytes ints) '("bytes" "ints"))

;and at every width, one read, a fill, and past the inline slots, a hundred of them
(each (lambda (make name)
		(assert-eq (cat name " elem-get") 30 (third (make 10 20 30 40)))
		(assert-eq (cat name " fill") "(7 7 7)" (str (fill (make) 3 7)))
		(defq many (apply make (map! (const !) '() 0 100)))
		(assert-eq (cat name " many") "(100 99 0)" (str (list (length many) (last many) (first many)))))
	(list bytes shorts ints) '("bytes" "shorts" "ints"))

;a push takes another array's bytes at its own width, raw
(test-cases
	(str (push (ints) (bytes 1 2 3 4))) "(67305985)"
	(str (push (bytes) (ints 0x04030201))) "(1 2 3 4)"
	(str (push (shorts) "AB")) "(16961)")

;for maths, nums-convert: of a raw kind into numbers, read signed if asked;
;of numbers into a raw kind, each an integer, its low bits
(test-cases
	(str (nums-convert (shorts 1 -1 32767 32768) (nums) :t)) "(1 -1 32767 -32768)"
	(str (nums-convert (bytes 1 255 128 127) (nums) :t)) "(1 -1 -128 127)"
	(str (nums-convert (ints 1 -1) (nums) :t)) "(1 -1)"
	(str (nums-convert (shorts 3 -2) (fixeds) :t)) "(3.00000 -2.00000)"
	(str (nums-convert (shorts 3 -2) (floats) :t)) (str (floats +float_3 +float_-2))
	(str (nums-convert (nums 1 -1 70000) (shorts))) "(1 65535 4464)"
	(str (nums-convert (fixeds 1.5 300.0) (bytes))) "(1 44)"
	(str (nums-convert (floats (const (n2f 1.5)) +float_-2) (ints))) "(1 4294967294)")
(assert-error "raw to raw is refused" (nums-convert (shorts 1) (bytes)) {(nums-convert src dst [signed]) wrong_types})
(assert-error "and a list" (nums-convert (list 1 2) (nums)) {(nums-convert src dst [signed]) wrong_types})

;what a push takes: a number, or what has raw data, a str, an array of
;numbers or a raw array, its bytes in whole elements of what is pushed
;to; into an array of numbers too, and of any width into any
(test-cases
	(str (push (nums) (ints 1 2 3 4))) "(8589934593 17179869187)"
	(str (push (nums) (bytes 1 0 0 0 0 0 0 0 2 0 0 0 0 0 0 0))) "(1 2)"
	(str (push (nums 9) (nums 1 2 3))) "(9 1 2 3)"
	(length (push (nums) (pad "" 17 "\x00"))) 2
	(str (push (nums) (fixeds 1.0 2.0))) "(65536 131072)"
	(str (push (ints) (nums 1 2))) "(1 0 2 0)"
	(str (push (bytes) (shorts 1) 2 "A")) "(1 0 2 65)"
	(str (push (nums-convert (nums 1) (floats)) (nums-convert (nums 2 3) (floats)))) (str (nums-convert (nums 1 2 3) (floats)))
	(str (push (list 1) 2 (list 3) (nums 4))) "(1 2 (3) (4))")

;a list has no raw data, its elements are objects: no array of numbers and
;no raw array takes one, nor what is no number and no sequence
(assert-error "a list into an array of numbers is refused" (push (nums) (list 1 2 3)) {(push array elem ...) wrong_types})
(assert-error "and after what it does take" (push (bytes) 1 "A" (list 1)) {(push array elem ...) wrong_types})
(assert-error "and what is neither" (push (nums) (string-stream "")) {(push array elem ...) wrong_types})
(assert-error "and a push of nothing" (push (nums)) {(push array elem ...) wrong_types})
