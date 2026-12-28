(report-header "A function's header: its fields as (def-func) lays them, and what its code is aligned to")
(import "lib/asm/lisp.inc")

;five shorts then the path, after the list node a loaded one is on
(assert-list-eq "the fields of 16 bits one after the other" '(2 2 2 2)
	(map (const -) (list +fn_header_entry +fn_header_links +fn_header_paths +fn_header_stack)
		(list +fn_header_length +fn_header_entry +fn_header_links +fn_header_paths)))
(assert-list-eq "after the node it is kept by, the name at the end" '(0 2) (list (- +fn_header_length +ln_fnode_size) (- +fn_header_pathname +fn_header_stack)))
(assert-list-eq "a CPU by its name, a symbol or a string" '(32 32 8 8 8)
	(map (const code-align) (list "x86_64" 'x86_64 "arm64" 'riscv64 "vp64")))
(assert-true "a whole number of pointers, a power of two" (every (# (and (= (% (code-align %0) +ptr_size) 0) (= (logand (code-align %0) (dec (code-align %0))) 0)))
	'("x86_64" "arm64" "la64")))
