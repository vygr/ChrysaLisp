(import "lib/table/sets.inc")
(import "lib/gpu/materials.inc")

(report-header "The sets of a table")

;a set is a material to each part there is, of those there are
(assert-list-eq "sets that leave a part with nothing, or have one of no such material" '() (filter (lambda (num)
		(defq names (table-materials num :t))
		(or (/= (length names) (- +part_size +part_white_body)) (notevery (# (find %0 (material-names))) names)))
	(map (const !) *table_sets*)))
