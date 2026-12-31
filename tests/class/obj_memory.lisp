(report-header "Memory: Raw object get-xxx and set-xxx")
(import "lib/consts/numbers.inc")

(defq raw_obj (str-alloc 64))

;each at its natural alignment, docs/vm/vp_vm.md
(set-byte  raw_obj 0 -1)
(set-short raw_obj 2 -1)
(set-int   raw_obj 4 -1)
(set-long  raw_obj 8 0x123456789ABCDEF0)
(set-str   raw_obj 16 "HELLO")

(assert-list-eq "get-ubyte, get-byte, get-short, get-int, get-long and get-str" '(255 -1 -1 -1 0x123456789ABCDEF0 "HELLO")
	(list (get-ubyte raw_obj 0) (get-byte raw_obj 0) (get-short raw_obj 2) (get-int raw_obj 4) (get-long raw_obj 8) (get-str raw_obj 16 5)))

;the same of a file's or the net's bytes, the high byte first
(defq be_obj "\x12\x34\xff\xfe\x80\x00\x00\x01\x7f\xff\xff\xff")
(assert-list-eq "get-*-be, a ushort, a short, a uint and an int, the top bit set" (list 0xfffe -2 0x80000001 (- 1 0x80000000))
	(list (get-ushort-be be_obj 2) (get-short-be be_obj 2) (get-uint-be be_obj 4) (get-int-be be_obj 4)))
(assert-list-eq "get-long-be, and less than 0" (list 0x1234fffe80000001 (neg 0x7fffffffffffffff))
	(list (get-long-be be_obj 0) (get-long-be "\x80\x00\x00\x00\x00\x00\x00\x01" 0)))
;at any place, not only an aligned one
(assert-list-eq "a short, an int, a uint and a long at an odd place" (list 0x34ff (- 0xfffe8000 0x100000000) 0x34fffe80 0x34fffe800000017f)
	(list (get-short-be be_obj 1) (get-int-be be_obj 2) (get-uint-be be_obj 1) (get-long-be be_obj 1)))
(assert-list-eq "code-be of 3, and from the end" '(0xfffe80 0xffffff) (list (code-be be_obj 3 2) (code-be be_obj 3 -4)))
(assert-list-eq "char-be of 3 and of 8" '("1234FF" "FFFFFFFFFFFFFFFE") (list (hex-encode (char-be 0x1234ff 3)) (hex-encode (char-be -2 8))))
(assert-error "code-be past the end" (code-be be_obj 4 9) {(code-be str [width idx]) wrong_types})
(defq set_obj (pad "" 24 "\x00"))
(set-short-be set_obj 1 -2)
(set-int-be set_obj 3 0x11223344)
(set-long-be set_obj 7 0x0102030405060708)
(assert-eq "set-*-be at odd places" "00FFFE11223344010203040506070800"
	(hex-encode (slice set_obj 0 16)))
(set-double-be set_obj 15 (const (n2d 1.5)))
(assert-eq "set-double-be, its bits high first" "3FF8000000000000" (hex-encode (slice set_obj 15 23)))
(assert-eq "get-double-be" (const (n2d 1.5)) (get-double-be set_obj 15))

; --- type-to-size ---
(assert-list-eq "type-to-size of an int, a ubyte, and of no type" (list +int_size +byte_size :nil) (map (const type-to-size) '(i ub unknown)))

; --- a block larger than any heap's cell is one of its own from the host ---
(defq mm_big (str-alloc 100000))
(set-long mm_big 99992 0x123456789)
(assert-eq "its last long, set and got" 0x123456789 (get-long mm_big 99992))
(assert-error "obj-set past it" (set-long mm_big 200000 0) {(obj-set obj offset type) not_valid_index})
(defq mm_ss (string-stream "") mm_kb (pad "" 1000 "a"))
(times 40 (write-blk mm_ss mm_kb))
(assert-eq "a string stream grown past the heaps" 40000 (length (str mm_ss)))
(defq mm_n (cap 50000 (nums)))
(push mm_n 1 2 3)
(cap 200000 mm_n)
(assert-eq "an array's elements from one host block to another" (nums 1 2 3) mm_n)
;given back: a second time round holds what the first did, give or take
;the little the test's own steps hold, not the megabyte
(defun mm-cycle () (length (str-alloc 1000000)))
(mm-cycle)
(defq mm_used (elem-get (kernel-stats :t) +kernel_stat_mem_inuse))
(mm-cycle)
(assert-true "a host block given back" (< (- (elem-get (kernel-stats :t) +kernel_stat_mem_inuse) mm_used) 100000))

; --- a size its field can not hold is refused ---
(assert-error "str-alloc past a str's 32 bit length" (str-alloc 0x100000000) {(str-alloc size) not_valid_index})
(assert-error "read-blk past a str's 32 bit length" (read-blk (string-stream "abc") 0x100000000) {(read-blk stream bytes) not_valid_index})
(assert-error "cap past an array's 32 bit capacity" (cap 0x100000000 (list)) {(cap len array ...) not_valid_index})

; --- an object by its number, and a hash, a number that is the same for the same str ---
(defq mm_ref "test-obj")
(assert-eq "obj-ref of a weak-ref" mm_ref (obj-ref (weak-ref mm_ref)))
(assert-eq "hash of a str, and of another that is the same" (hash "test") (hash (cat "te" "st")))

;not at the start of it, where an index left out would not show
(defq om_at (str-alloc 32))
(set-byte om_at 3 -2)
(set-float om_at 4 +float_-3)
(set-double om_at 8 +double_5)
(set-short om_at 16 -7)
(assert-list-eq "a byte, a float, a double and a short further on" (list -2 254 +float_-3 +double_5 -7 65529)
	(list (get-byte om_at 3) (get-ubyte om_at 3) (get-float om_at 4) (get-double om_at 8) (get-short om_at 16) (get-ushort om_at 16)))
