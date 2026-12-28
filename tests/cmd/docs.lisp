(report-header "docs: what source files say of themselves, as a tree")
(import "lib/task/pipe.inc")

(defun do-run (cmdline)
	;the tree a command line says
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(tree-load (string-stream (join out ""))))

;files of this run's own, by its pid
(defq do_base (cat "tests/scratch/test_docs_" (str (pii-pid)) "_") do_a (cat do_base "a.inc") do_b (cat do_base "b.inc"))
(save {;a line of the file's own
(defun do-first (a b)
	; (do-first a b) -> c
	;says more
	;(defun do-in-a-comment (a) a)
	(defun do-inner (x) x)
	a)
(defq do_list '(defun do-in-a-list (a) a))
(defclass Do-thing (x) (Do-base x)
	; (Do-thing x) -> thing
	(defmethod :go (y)
		; (. thing :go y)
		y)
	(defgetmethod :it)
	(defsetmethod :that))
(ffi "class/do/lisp_do" do-native)
; (do-native x) -> y
} do_a)
(save {(defmacro do-made (x) x)
; (do-made x)
(defq *key_map* (scatter (Fmap)
	1 action-one
	2 action-two))
} do_b)

(defq do_said (do-run (cat "docs " do_a " " do_b)))
(assert-list-eq "a function, one in another too, not in a comment or a list"
	'((do-first ("(do-first a b) -> c" "says more" "(defun do-in-a-comment (a) a)")) (do-inner ()))
	(. do_said :find :functions))
(assert-list-eq "a macro, by the line after it" '((do-made ("(do-made x)"))) (. do_said :find :macros))
(assert-list-eq "a class, the one it comes of, its methods and its own"
	'((Do-thing Do-base ((:go ("(. thing :go y)")) (:get_it ()) (:set_that ())) ("(Do-thing x) -> thing")))
	(. do_said :find :classes))
(assert-list-eq "a native, by its VP function" '((class/do/lisp_do ("(do-native x) -> y"))) (. do_said :find :ffis))
(assert-list-eq "a key map, a line a key" (list (list do_b "*key_map*" '("1 action-one" "2 action-two")))
	(map (lambda ((file name keys)) (list (str file) (str name) keys)) (. do_said :find :keys)))
;by a child each, what each said put together
(defq do_farmed (do-run (cat "docs -j 1 " do_a " " do_b)))
(assert-list-eq "farmed, the same" (gather do_said :functions :macros :classes :ffis :keys)
	(gather do_farmed :functions :macros :classes :ffis :keys))

(each (const pii-remove) (list do_a do_b))
