;;;;;;;;;;;;;;;;;;;;;;
; LZ4 Fast Compression
;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(ffi (path-to-absolute "./lz4_encode") lz4-encode)
(ffi (path-to-absolute "./lz4_decode") lz4-decode)
(ffi (path-to-absolute "./lz4_write") lz4-write)
(ffi (path-to-absolute "./lz4_read") lz4-read)

;the frame: its magic, a byte of flags, +lz4_flag, with the version, 01, in
;its top two bits, as written here no flag but it, so blocks that may look
;back into the one before, a byte of the most a block holds, BD,
;64KB 256KB 1MB or 4MB, and the second byte of an xxHash32 of those two,
;each of the four worked out here as only these are written
(bits +lz4_flag 0
	(bit dict_id spare content_sum content_size block_sums blocks_alone))
(defq +lz4_magic 0x184D2204 +lz4_version 0x40 +lz4_version_mask 0xc0
	;where in BD the code of the size is
	+lz4_bd_shift 4 +lz4_bd_mask 7
	;the bit of a block's length that says it is as it was, not compressed
	+lz4_raw 0x80000000
	+lz4_sizes (nums 65536 262144 1048576 4194304)
	+lz4_bd (nums 0x40 0x50 0x60 0x70)
	+lz4_hc (nums 0xc0 0x77 0x96 0xdf))

(defun lz4-compress (in_stream out_stream &optional window_size)
	; (lz4-compress in_stream out_stream [window_size])
	;window_size is the most of a block, it is made one of the four a
	;frame can say, the least that holds it
	(setd window_size 65536)
	(defq i (ifn (some (# (if (<= window_size %0) (!))) +lz4_sizes) 3)
		hash_table (fill (nums) 8192 -65536) ring_buf (str-alloc (* (setq window_size (elem-get +lz4_sizes i)) 2)) pos 0)
	(write-int out_stream +lz4_magic)
	(write-byte out_stream (list +lz4_version (elem-get +lz4_bd i) (elem-get +lz4_hc i)))
	(while (defq chunk (read-blk in_stream window_size))
		(task-slice)
		(defq chunk_len (length chunk))
		;compress the newly appended chunk portion
		(bind '(comp pos) (lz4-encode ring_buf pos chunk hash_table))
		(cond
			((>= (length comp) chunk_len)
				;+lz4_raw indicates uncompressed
				(write-int out_stream (logior +lz4_raw chunk_len))
				(write-blk out_stream chunk))
			(:t ;output compressed length
				(write-int out_stream (length comp))
				(write-blk out_stream comp))))
	;write 0 EndMark
	(write-int out_stream 0))

(defun lz4-decompress (in_stream out_stream &optional window_size)
	; (lz4-decompress in_stream out_stream [window_size]) -> :t | :nil
	;:nil if it is not a frame of version 01, or a block is more than the
	;frame said a block could be, what was got by then is written. The
	;sum of a block and of the content, the content's size and a
	;dictionary's id are passed over, not looked at, so what comes after
	;the frame is next in in_stream
	(setd window_size 65536)
	(defq ok :nil)
	(when (and (defq magic (read-int in_stream)) (= magic +lz4_magic)
			(defq flg (read-byte in_stream) bd (read-byte in_stream))
			(= (logand flg +lz4_version_mask) +lz4_version))
		(defq max_block_size (<< 1 (+ 8 (* 2 (logand (>> bd +lz4_bd_shift) +lz4_bd_mask))))
			block_sums (bits? flg +lz4_flag_block_sums) w 1 pos 0)
		(if (bits? flg +lz4_flag_content_size) (read-blk in_stream +long_size))
		(if (bits? flg +lz4_flag_dict_id) (read-blk in_stream +int_size))
		(read-byte in_stream)
		(while (< w (max window_size max_block_size)) (setq w (<< w 1)))
		(defq ring_buf (str-alloc w) ok :t)
		(while (and ok (defq size (read-uint in_stream)) (/= size 0))
			(task-slice)
			(defq len (logand size (const (dec +lz4_raw))))
			(cond
				((> len max_block_size) (setq ok :nil))
				(:t (defq old_pos pos pos (if (bits? size +lz4_raw)
							;uncompressed, read directly into ring buffer
							(lz4-read ring_buf pos in_stream len)
							;compressed
							(lz4-decode ring_buf pos (read-blk in_stream len))))
					;output decoded bytes
					(lz4-write ring_buf pos out_stream (- pos old_pos))
					(if block_sums (read-blk in_stream +int_size)))))
		(and ok (bits? flg +lz4_flag_content_sum) (read-blk in_stream +int_size)))
	ok)

;module
(export-symbols '(lz4-compress lz4-decompress lz4-encode lz4-decode))
(env-pop)
