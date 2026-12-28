(report-header "The layout of a function: a number's, with how it is given its args")
(import "class/func/struct.inc")

(assert-eq "it is as long as a num" +num_size +func_size)
;the low bits are the kind of it, what (ffi) is given as flags, and 8 bytes
;alignment of what it is the address of leaves them free
(defun fs-kind (f) (logand (getf f +num_value 0) (dec +ptr_size)))
(assert-list-eq "those given the values of their args" (list +func_type_args_eval +func_type_args_eval)
	(list (fs-kind first) (fs-kind eval)))
(assert-list-eq "and their args as they are written" (list +func_type_args_raw +func_type_args_raw +func_type_args_raw)
	(list (fs-kind quote) (fs-kind if) (fs-kind defq)))
(assert-eq "one made so" +func_type_args_raw (fs-kind (ffi "class/lisp/lisp_quote" fs_quote +func_type_args_raw)))
