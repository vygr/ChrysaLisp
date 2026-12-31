(report-header "Tree Load/Save")

(import "lib/collections/tree.inc")
(import "lib/collections/lset.inc")
(import "lib/consts/numbers.inc")

(defun tl-text (tree)
	; the tree as it is written
	(defq ss (string-stream (cat "")))
	(tree-save ss tree)
	(str ss))
(defun tl-round (tree) (tree-load (string-stream (tl-text tree))))

(defq tl_tree (scatter (Emap 11) 'name "ChrysaLisp" 'version 0.25 'features (list "parallel" "distributed")
		'env (scatter (Fmap 5) 'cpu 'x86_64))
	tl_back (tl-round tl_tree))
(assert-eq "the first line is the root's type and buckets" "((:Emap 11)" (trim (first (split (tl-text tl_tree) "\n"))))
(assert-list-eq "a str, a number, a list and a map in the map, back" '("ChrysaLisp" 0.25 ("parallel" "distributed") x86_64)
	(list (. tl_back :find 'name) (. tl_back :find 'version) (. tl_back :find 'features) (. (. tl_back :find 'env) :find 'cpu)))

(defq tl_ps (tl-round (pset "alpha" "beta")) tl_pm (tl-round (pmap "k1" "v1" "k2" "v2")))
(assert-list-eq "a pset and a pmap, back" '("alpha" "beta" "v1" "v2")
	(list (pfind tl_ps "alpha") (pfind tl_ps "beta") (pfind tl_pm "k1") (pfind tl_pm "k2")))
(defq tl_lset (tl-round (.-> (Lset) (:insert "A") (:insert "B"))))
(assert-list-eq "an Lset, back as one" '("((:Lset" ("A" "B"))
	(list (first (split (tl-text tl_lset) " ")) (. tl_lset :tolist)))

;a str over 512 bytes is written in chunks, of text and of bytes
(defq tl_mix (cat (pad "" 600 "Hello \qworld\q [123] ") (apply (const cat) (map! (# (char (!))) '() 0 256)) (pad "" 600 "Goodbye!")))
(assert-true "a long str is in chunks" (found? (tl-text (scatter (Fmap) :mixed tl_mix)) "(:cat"))
(assert-eq "and back" tl_mix (. (tl-round (scatter (Fmap) :mixed tl_mix)) :find :mixed))

(assert-list-eq "tree-str and str-tree, a tree as a text and back" '("a" 1 ("b" 2)) (str-tree (tree-str (list "a" 1 (list "b" 2)))))
(assert-eq "nums-width, the bytes of one of each kind" "8 8 4 2 1"
	(join (map (# (str (nums-width %0))) (list (nums 1) (doubles +double_1) (ints 1) (shorts 1) (bytes 1))) " "))
