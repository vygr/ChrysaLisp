(structure +sys_mem_header 0
	(ptr heap))

;the heaps, all worked out from three numbers: the first's cells of
;+mem_cell_min_size, each next's +mem_cell_growth times its last, whole
;pointers, and a block of each of +mem_block_size bytes of cells. The list
;of their cell sizes is all there is to know of them: its length the number
;of heaps, a heap's cells a block +mem_block_size over its size. It ends at
;the last heap whose block holds two cells or more: a heap of a cell a
;block is no heap. A block larger than its last cell is one of its own
;from the host, given back to it when freed
(defq +mem_cell_min_size 24 +mem_block_size (* 32 1024) +mem_cell_growth 2
	+mem_heap_cell_sizes `'(,+mem_cell_min_size))

(while (>= (/ +mem_block_size
		(defq cs (* (/ (+ (n2i (* (n2f (last +mem_heap_cell_sizes)) (n2f +mem_cell_growth)))
			(dec +ptr_size)) +ptr_size) +ptr_size))) 2)
	(push +mem_heap_cell_sizes cs))
