(report-header "The layout of an environment: laid over an array's own, and a cell of the heap whole")
(import "class/hmap/struct.inc")

(defq hs_env (env 5) hs_in ((lambda () (env)))) ;check off, the lambda's own is what is wanted
;what an array has comes first, as an array has it
(assert-list-eq "its buckets are an array's elements" '(8 8) (list (getf hs_env +array_length 0) (getf hs_env +array_num_buckets 0)))
(assert-eq "its parent is where an array would keep elements in itself" +array_elems +hmap_parent)
(assert-eq "it is the environment it was made in" (weak-ref (penv hs_in)) (getf hs_in +hmap_parent 0))
(assert-eq "and 0 for one with none" 0 (getf hs_env +hmap_parent 0))
;it is as long as a cell, so nothing of one is wasted
(assert-true "it is a cell of the heap, whole" (find +hmap_size +mem_heap_cell_sizes))
(assert-true "with room in it for a [key value] or more" (>= (- +hmap_size +hmap_elems) (* 2 +ptr_size)))
