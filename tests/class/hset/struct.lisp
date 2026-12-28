(report-header "The layout of a set of buckets: a list's, and no more")
(import "class/hset/struct.inc")

;:hmap is laid over the array under it, which it can only be if this and a
;list add nothing
(assert-list-eq "as long as a list, and as an array" (list +array_size +array_size) (list +hset_size +list_size))
