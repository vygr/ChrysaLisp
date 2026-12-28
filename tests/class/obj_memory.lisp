(report-header "Memory: Raw object get-xxx and set-xxx")

(defq raw_obj (str-alloc 64))

;each at its natural alignment, docs/vm/vp_vm.md
(set-byte  raw_obj 0 -1)
(set-short raw_obj 2 -1)
(set-int   raw_obj 4 -1)
(set-long  raw_obj 8 0x123456789ABCDEF0)
(set-str   raw_obj 16 "HELLO")

(assert-eq "get-ubyte" 255 (get-ubyte raw_obj 0))
(assert-eq "get-byte"  -1  (get-byte raw_obj 0))
(assert-eq "get-short" -1  (get-short raw_obj 2))
(assert-eq "get-int"   -1  (get-int raw_obj 4))

;the same of a file's or the net's bytes, the high byte first
(defq be_obj "\x12\x34\xff\xfe\x80\x00\x00\x01\x7f\xff\xff\xff")
(assert-eq "get-ushort-be" 0x1234 (get-ushort-be be_obj 0))
(assert-eq "get-ushort-be, its top bit set" 0xfffe (get-ushort-be be_obj 2))
(assert-eq "get-short-be" 0x1234 (get-short-be be_obj 0))
(assert-eq "get-short-be, less than 0" -2 (get-short-be be_obj 2))
(assert-eq "get-uint-be" 0x1234fffe (get-uint-be be_obj 0))
(assert-eq "get-uint-be, its top bit set" 0x80000001 (get-uint-be be_obj 4))
(assert-eq "get-int-be" 0x7fffffff (get-int-be be_obj 8))
(assert-eq "get-int-be, less than 0" (- 1 0x80000000) (get-int-be be_obj 4))
(assert-eq "get-long-be" 0x1234fffe80000001 (get-long-be be_obj 0))
(assert-eq "get-long-be, less than 0" (neg 0x7fffffffffffffff) (get-long-be "\x80\x00\x00\x00\x00\x00\x00\x01" 0))
;at any place, not only an aligned one
(assert-eq "get-short-be at an odd place" (- 0x34ff 0) (get-short-be be_obj 1))
(assert-eq "get-int-be at an odd place" (- 0xfffe8000 0x100000000) (get-int-be be_obj 2))
(assert-eq "get-uint-be at an odd place" 0x34fffe80 (get-uint-be be_obj 1))
(assert-eq "get-long-be at an odd place" 0x34fffe800000017f (get-long-be be_obj 1))
(assert-eq "code-be of 3" 0xfffe80 (code-be be_obj 3 2))
(assert-eq "code-be from the end" 0xffffff (code-be be_obj 3 -4))
(assert-eq "char-be" "\x12\x34\xff" (char-be 0x1234ff 3))
(assert-eq "char-be of 8" "\xff\xff\xff\xff\xff\xff\xff\xfe" (char-be -2 8))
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
(assert-eq "get-long"  0x123456789ABCDEF0 (get-long raw_obj 8))
(assert-eq "get-str"   "HELLO" (get-str raw_obj 16 5))

; --- type-to-size ---
(assert-eq "type-to-size int" +int_size (type-to-size 'i))
(assert-eq "type-to-size ubyte" +byte_size (type-to-size 'ub))
; type-to-size in root.inc has a default that returns nil or +long_size depending on match
(assert-eq "type-to-size default" :nil (type-to-size 'unknown))

; --- a block larger than any heap's cell is one of its own from the host ---
(defq mm_big (str-alloc 100000))
(assert-eq "a str larger than any heap's cell" 100000 (length mm_big))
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
(assert-error "cap of what is not an array" (cap 2 :a) {(cap len array ...) wrong_types})
