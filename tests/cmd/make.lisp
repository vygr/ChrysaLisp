(report-header "make: what the docs it writes say of a class, worked out from the source")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "cmd/make.lisp")

;files of this run's own, by its pid
(defq mk_dir (cat "tests/scratch/test_make_" (str (pii-pid)) "/") mk_class (cat mk_dir "class.inc")
	mk_struct (cat mk_dir "struct.inc") mk_lisp (cat mk_dir "lisp.inc"))
(save {(structure +mkthing +mkbase_size
	(ptr one two)	;said of them
	(uint count)
	(align 8)
	(struct spot +mkspot_size)
	(ubyte flag))
(structure +mkover +array_elems
	(ptr key_vec))
(structure +mkbare 0)
} mk_struct)
(save {(defclass Mk-one (x) (Mk-base)
	(def this :gives x :also (get :asks this) :not_this 1)
	(def other :others 2)
	(defmethod :go ()
		(raise :raised :gives)
		(lower :lowered (:lowered_as 3))
		(set (. this :self) :by_method 4))
	(defgetmethod :got)
	(defsetmethod :put))
(defun mk-other () (def this :outside 1))
} mk_lisp)

(test-cases
	(vp-fields mk_class "mkthing") '("ptr one" "ptr two" "uint count" "struct spot" "ubyte flag")
	(vp-fields mk_class "mkbare") '()
	(vp-fields mk_class "mknone") '()
	;fields that go after those of the class it comes of, and that lie over
	;them, from one of them
	(vp-over mk_class "mkthing") :nil
	(vp-over mk_class "mkover") "elems of :array"
	(vp-over mk_class "mkbare") :nil)

(defq mk_props (. (class-props (list mk_lisp)) :find "Mk-one"))
(assert-list-eq "the properties a class gives itself, in order"
	'(":also" ":by_method" ":gives" ":lowered" ":lowered_as" ":not_this" ":put") (first mk_props))
(assert-list-eq "and those it looks for and does not give" '(":asks" ":got" ":raised") (second mk_props))

(defq mk_supers (scatter (Fmap 11) "c" "b" "b" "a" "x" "x"))
(test-cases
	;from the first down to the parent
	(chain-of "c" mk_supers) '("a" "b")
	(chain-of "a" mk_supers) '()
	;one that comes of itself is not gone round for ever
	(< 0 (length (chain-of "x" mk_supers)) 100) :t
	;each once, less those that are not for the docs
	(sort (sanitize '("lib/b.inc" "lib/a.inc" "lib/b.inc" "lib/asm/a.inc" "tests/scratch/a.inc" "lib/gui/keys_a.inc")) (const cmp))
	'("lib/a.inc" "lib/b.inc"))

(defun mk-said (info)
	(information (defq out (memory-stream)) info)
	(stream-seek out 0 +from_start)
	(ifn (read-blk out 1000) ""))
(test-cases
	(mk-said '("(f a) -> b" "one" "two")) "```code\n(f a) -> b\n\none\ntwo\n```\n\n"
	(mk-said '("(f a) -> b")) "```code\n(f a) -> b\n```\n\n"
	(mk-said '()) "")

(each (const pii-remove) (list mk_struct mk_lisp mk_dir))
