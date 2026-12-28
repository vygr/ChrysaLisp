;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; DEFLATE, RFC 1951, and zlib round it, RFC 1950, a stream to a stream
;
; What PNG keeps its pixels in, what a .zip keeps its files in, and what a
; web server may send. A stage of a pipeline as lz4 and rle are: it reads
; one stream and writes another, and knows nothing of what either is.
;
; Inflate is done as zlib's own small one, puff, does it: a code of each
; length counted, the codes of a length one after the other, a code read a
; bit at a time, high bit first, from the low bits of each byte up. The
; codes are lib/streams/huffman.inc's, which are made and read so. What was
; written is kept, the last 32KB, for a length and a distance back to copy.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./huffman.inc")
(import "././crypto/sums.inc")

;module
(env-push)

;a block of codes, native, and a stored block read into the ring and
;written from it by the ring's functions of lz4
(ffi (path-to-absolute "./inflate_codes") inflate-codes)
(ffi (path-to-absolute "./lz4_read") inflate-read)
(ffi (path-to-absolute "./lz4_write") inflate-write)
(ffi (path-to-absolute "./deflate_fixed") deflate-block)

(defq +inflate_window 32768
	;the base and extra bits of each length code from 257, and of each
	;distance code
	+inflate_len_base (nums 3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)
	+inflate_len_extra (nums 0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0)
	+inflate_dist_base (nums 1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073
		4097 6145 8193 12289 16385 24577)
	+inflate_dist_extra (nums 0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13)
	;the order the lengths of the code length code come in
	+inflate_order (nums 16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

;the head of a gzip member, RFC 1952: its two bytes of magic, how it is
;compressed, and what more of a head there is
(structure +gzip 0
	(ubyte id1 id2 method flags)
	(uint mtime)
	(ubyte extra_flags os))
(bits +gzip_flag 0
	(bit text head_crc extra name comment))
(defq +gzip_magic1 0x1f +gzip_magic2 0x8b
	;how a gzip or a zlib says it is DEFLATE, the low bits of zlib's first
	;byte
	+deflate_method 8 +zlib_method_mask 15
	;the bit of zlib's second byte that says there is a dictionary
	+zlib_dict 0x20
	;the two bytes written: deflate of a window of 32KB, the fastest, a head
	;that is a whole number of 31
	+zlib_head1 0x78 +zlib_head2 0x01)

;the fixed codes, to be written: the literals and lengths, the distances,
;each its code the other way round and its length, and the bases and
;extra bits
(defq +deflate_fixed_lengths (cat (fill (nums) 144 8) (fill (nums) 112 9) (fill (nums) 24 7) (fill (nums) 8 8)))
(defq *deflate_fixed* (list (apply (const nums) (huffman-codes +deflate_fixed_lengths)) +deflate_fixed_lengths
		(apply (const nums) (huffman-codes (fill (nums) 30 5))) (fill (nums) 30 5)
		+inflate_len_base +inflate_len_extra +inflate_dist_base +inflate_dist_extra))

(defun inflate-fixed ()
	; (inflate-fixed) -> (literals distances)
	;the codes of a block of fixed codes
	(list (huffman-table (cat (fill (nums) 144 8) (fill (nums) 112 9) (fill (nums) 24 7) (fill (nums) 8 8)))
		(huffman-table (fill (nums) 30 5))))

(defun inflate-dynamic (in bits)
	; (inflate-dynamic in bits) -> :nil | (literals distances)
	;the codes a block of its own codes says, at its head
	(defq nlen (+ (read-bits in bits 5) 257) ndist (+ (read-bits in bits 5) 1) ncode (+ (read-bits in bits 4) 4)
		lengths (fill (nums) 19 0))
	(each! (# (elem-set lengths %0 (read-bits in bits 3))) (list +inflate_order) 0 ncode)
	(defq lencode (huffman-table lengths) all (list) ok :t)
	(while (and ok (< (length all) (+ nlen ndist)))
		(defq sym (huffman-symbol in bits lencode))
		(cond
			((< sym 0) (setq ok :nil))
			((< sym 16) (push all sym))
			(:t (defq previous (if (= sym 16) (if (empty? all) -1 (last all)) 0)
					repeat (case sym (16 (+ 3 (read-bits in bits 2))) (17 (+ 3 (read-bits in bits 3))) (:t (+ 11 (read-bits in bits 7)))))
				(if (< previous 0) (setq ok :nil) (times repeat (push all previous))))))
	(and ok (= (length all) (+ nlen ndist))
		(list (huffman-table (slice all 0 nlen)) (huffman-table (slice all nlen -1)))))

(defun inflate-decompress (in_stream out_stream &optional zlib)
	; (inflate-decompress in_stream out_stream [zlib]) -> :nil | :t
	;the bytes a DEFLATE stream is, raw, or with zlib's head and sum round
	;it. :nil if it is not one, or stops before its end, what was got by
	;then is written. A block of codes is read by native code, and what it
	;makes kept in a ring of the last 32KB, at is how many bytes have been
	(defq bits (nums 0 0) ring (str-alloc +inflate_window) at 0 ok :t last_block :nil fixed :nil)
	;zlib: a method of +deflate_method, and a check that the head is one
	(when zlib
		(defq cmf (read-bits in_stream bits 8) flg (read-bits in_stream bits 8))
		(setq ok (and (>= flg 0) (= (logand cmf +zlib_method_mask) +deflate_method) (= 0 (% (+ (* cmf 256) flg) 31)) (not (bits? flg +zlib_dict)))))
	(while (and ok (not last_block))
		(task-slice)
		(setq last_block (= (read-bits in_stream bits 1) 1))
		(defq kind (read-bits in_stream bits 2))
		(cond
			((= kind 0)
				;stored: from the next byte, a length, its complement, and that
				;many, read into the ring and written from it, a part at a time
				;that the ring has room for. No bits are left over by then
				(read-bits in_stream bits (logand (second bits) 7))
				(defq len (read-bits in_stream bits 16) nlen (read-bits in_stream bits 16))
				(cond
					((or (< nlen 0) (/= (logxor len nlen) 0xffff) (/= (second bits) 0)) (setq ok :nil))
					(:t (while (> len 0)
							(defq n (min len 16384))
							(setq at (inflate-read ring at in_stream n) len (- len n))
							(inflate-write ring at out_stream n)))))
			((or (= kind 1) (= kind 2))
				(defq codes (if (= kind 1) (ifn fixed (setq fixed (inflate-fixed))) (inflate-dynamic in_stream bits)))
				(cond
					((not codes) (setq ok :nil))
					(:t (bind '((lcounts lsyms) (dcounts dsyms)) codes)
						(if (< (setq at (inflate-codes in_stream bits
										(list lcounts lsyms dcounts dsyms +inflate_len_base +inflate_len_extra +inflate_dist_base +inflate_dist_extra)
										ring at out_stream)) 0)
							(setq ok :nil)))))
			(:t (setq ok :nil))))
	ok)

(defun inflate-gzip (in_stream out_stream)
	; (inflate-gzip in_stream out_stream) -> :nil | :t
	;the bytes of a gzip member, RFC 1952, what a .gz file is: its head read
	;past, a name, a comment and more if it has them, and the DEFLATE stream
	;after it inflated. :nil if it is not one, or stops before its end. The
	;sum and length at its end are not read, what was written is not to hand
	(defq head (read-blk in_stream +gzip_size) ok :t)
	(cond
		((or (not head) (/= (length head) +gzip_size) (/= (code head 1 +gzip_id1) +gzip_magic1)
				(/= (code head 1 +gzip_id2) +gzip_magic2) (/= (code head 1 +gzip_method) +deflate_method))
			:nil)
		(:t (defq flg (code head 1 +gzip_flags))
			;more, its length first
			(when (bits? flg +gzip_flag_extra)
				(defq len (read-blk in_stream +short_size))
				(if (and len (= (length len) +short_size))
					(read-blk in_stream (code len +short_size 0))
					(setq ok :nil)))
			;a name and a comment, each to a 0
			(each (lambda (bit)
					(when (and ok (bits? flg bit))
						(while (and (defq c (read-char in_stream)) (/= c 0)))
						(unless c (setq ok :nil))))
				(list +gzip_flag_name +gzip_flag_comment))
			;a sum of the head
			(if (bits? flg +gzip_flag_head_crc) (read-blk in_stream +short_size))
			(and ok (inflate-decompress in_stream out_stream)))))

(defun deflate-compress (in_stream out_stream &optional zlib)
	; (deflate-compress in_stream out_stream [zlib]) -> :t
	;the bytes of in as DEFLATE, raw, or with zlib's head and sum round it.
	;32KB a block, of the fixed codes, a match looked for by native code at
	;the place the 3 bytes from each were last, as far back as 32KB
	(defq bits (nums 0 0) ring (str-alloc 65536) hash (fill (nums) 8192 -65536) pos 0 adler 1
		chunk (read-blk in_stream 32768))
	(when zlib (write-char out_stream +zlib_head1) (write-char out_stream +zlib_head2))
	(unless chunk (setq chunk ""))
	(while chunk
		(task-slice)
		(defq next (read-blk in_stream 32768))
		(if zlib (setq adler (adler32 chunk adler)))
		(setq pos (deflate-block ring pos chunk hash bits out_stream (if next 0 1) *deflate_fixed*) chunk next))
	(flush-bits out_stream bits)
	(if zlib (write-char out_stream (list (>> adler 24) (>> adler 16) (>> adler 8) adler)))
	:t)

;module
(export-symbols '(inflate-decompress inflate-gzip deflate-compress *deflate_fixed*))
(env-pop)
