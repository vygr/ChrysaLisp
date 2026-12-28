(report-header "The heaps' cells: whole pointers, each about twice the last, to the last a block holds two of")
(import "sys/mem/struct.inc")

(assert-eq "the first is the least" +mem_cell_min_size (first +mem_heap_cell_sizes))
(assert-true "each is whole pointers" (every (# (= 0 (% %0 +ptr_size))) +mem_heap_cell_sizes))
(assert-true "each is larger than the last, by no more than it grows and a pointer"
	(every (# (and (> %1 %0) (<= %1 (+ (n2i (* (n2f %0) (n2f +mem_cell_growth))) +ptr_size))))
		(slice +mem_heap_cell_sizes 0 -2) (rest +mem_heap_cell_sizes)))
(defq ms_last (last +mem_heap_cell_sizes))
(assert-true "a block holds two or more of the last" (>= (/ +mem_block_size ms_last) 2))
(assert-true "and would not of one more" (< (/ +mem_block_size (n2i (* (n2f ms_last) (n2f +mem_cell_growth)))) 2))
(assert-eq "what is before each is where its heap is" +ptr_size +sys_mem_header_size)
