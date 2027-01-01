(import "lib/consts/numbers.inc")
(import "lib/collections/tree.inc")

(report-header "Tree Edges: empty collections and awkward values through save and load")

(defun te-round (tree)
	; save the tree to a stream and load it back
	(defq ms (memory-stream))
	(tree-save ms tree)
	(stream-seek ms 0 +from_start)
	(tree-load ms))

(defun te-value (val)
	; a value, saved and loaded back as an entry in a map
	(defq m (Fmap))
	(. m :insert :k val)
	(. (te-round m) :find :k))

(defun te-not-back (vals)
	; those of the values that come back of another type, or not the same
	(filter (# (defq back (te-value %0))
		(nand (eql (str (type-of back)) (str (type-of %0))) (eql back %0))) vals))

; --- empty collections ---
(assert-list-eq "an empty map, set, map in a map and list" '(:t 0 0 ())
	(list (. (te-round (Emap)) :empty?) (. (te-round (Fset)) :size) (. (te-value (Fmap)) :size) (te-value (list))))
(assert-list-eq "lists in a list, the last empty" '(1 (2 ()) "x" :s) (te-value (list 1 (list 2 (list)) "x" :s)))

; --- keys that are not symbols ---
(defq te_m (Fmap))
(. te_m :insert "str key" 1)
(. te_m :insert 7 2)
(defq te_l (te-round te_m))
(assert-list-eq "a string key and a number key" '(1 2) (list (. te_l :find "str key") (. te_l :find 7)))

; --- an Lmap keeps its order ---
(defq te_m (Lmap))
(. te_m :insert :b 1)
(. te_m :insert :a 2)
(assert-list-eq "Lmap order kept" '((:b 1) (:a 2)) (. (te-round te_m) :tolist))

; --- a set of values ---
(defq te_s (Fset))
(each (# (. te_s :insert %0)) (list 1 "two" :three))
(defq te_l (te-round te_s))
(assert-list-eq "a set of a number, a str and a symbol" '(3 1 "two" :three) (list (. te_l :size) (. te_l :find 1) (. te_l :find "two") (. te_l :find :three)))

; --- nothing to load gives :nil ---
(assert-list-eq "no stream, an empty one, one of spaces, and of a comment" '(:nil :nil :nil :nil)
	(list (tree-load :nil) (tree-load (memory-stream)) (tree-load (string-stream "  \n")) (tree-load (string-stream "; just a comment"))))
(assert-error "one cut short" (tree-load (string-stream "((:Fmap 1)\n\t:k")) "missing ) wrong_types")

;an array of numbers is a tree value, of any kind, and each number comes back to the bit, a double and a float too
(defq +te_third (n2d (/ 1.0 3.0)) +te_tenth (n2f 0.1))
(assert-list-eq "arrays not back, or of another kind" '()
	(te-not-back (list (nums 1 -2 3) (fixeds 1.5 -2.25) (path 1.0 2.0) (doubles +te_third (neg +te_third))
		(floats +te_tenth) (bytes 0 127 255) (shorts -1 2) (ints -1 2147483647) (doubles))))

;a long one is a line of its hex each 16 elements, never part of one
(defq te_long (doubles) te_ss (string-stream (cat "")))
(times 40 (push te_long (* +te_third (n2d (!)))))
(tree-save te_ss te_long)
(defq te_lines (filter (# (find "\q" %0)) (split (str te_ss) "\n")))
(assert-list-eq "40 doubles are three lines, 16, 16 and 8" '(258 258 130)
	(map (# (- (length %0) (find "\q" %0))) te_lines))
(assert-true "and come back the same" (equal? (te-round te_long) te_long))

;short ones and a number alone are as they print, and what was written before a double had a text is read yet, its
;bits in hex, alone and in an array, or the num they are
(defq te_short (string-stream (cat "")))
(tree-save te_short (list 1.5d 0.1f (doubles 1d -0.1d)))
(assert-eq "as text" "((:list 3)\n\t1.5d\n\t0.1f\n\t((:doubles 2)\n\t\t1.0d -0.1d\n\t)\n)" (trim-end (str te_short) "\n"))
(assert-list-eq "a tree of before" (list 1.5d 0.1f (doubles 1d 2d) (doubles 1d 2.5d))
	(tree-load (string-stream {((:list 4) (:double "000000000000F83F") (:float "CDCCCC3D") ((:doubles 2) "000000000000F03F0000000000000040") ((:doubles 2) 0x3FF0000000000000 0x4004000000000000))})))

;a symbol that does not print as itself is
;its name, (:sym "name"); one that does is as it was
(assert-list-eq "numbers and symbols not back, or of another type" '()
	(te-not-back (list "" -5 -1.5 :t 'a_symbol +te_third +te_tenth (sym "a b") (sym "a(b") (sym "12") (sym "-5") (sym "-"))))

;a str is its text in quotes, to be read and edited: printable ASCII and
;UTF-8 as they are, the reader's escapes, and any other byte \xHH, nothing
;more to decode
(defun te-line (v)
	;how a value is written, the line of it in a map
	(defq ss (string-stream (cat "")))
	(tree-save ss (scatter (Fmap) :k v))
	;a tab, :k and a space before it
	(slice (second (split (str ss) "\n")) 4 -1))
(assert-list-eq "its escapes, UTF-8 as it is, and a symbol, plain and not"
	(list "\qa\\tb\\qc\\q\\\\\q" "\qcaf\xc3\xa9 \xe2\x82\xac\q" "plain" "(:sym \qa b\q)")
	(map (const te-line) (list "a\tb\qc\q\\" "caf\xc3\xa9 \xe2\x82\xac" 'plain (sym "a b"))))
(assert-list-eq "\\xHH: a byte not of UTF-8, a lead cut short, an overlong form and a surrogate"
	(list "\qa\\xFFb\\x01\q" "\q\\xC3x\q" "\q\\xC0\\x80\q" "\q\\xED\\xA0\\x80\q")
	(map (const te-line) (list (cat "a" (char 255) "b" (char 1)) (cat (char 0xc3) "x") (cat (char 0xc0) (char 0x80))
		(cat (char 0xed) (char 0xa0) (char 0x80)))))
(defq te_bytes (apply (const cat) (map! (# (char (!))) '() 0 256)))
(assert-eq "every byte a symbol, back" (sym te_bytes) (te-value (sym te_bytes)))
(defq te_pairs (apply (const cat) (map! (# (cat (char (!)) (char (- 255 (!))))) '() 0 256)))
(assert-eq "every pair of bytes, back" te_pairs (te-value te_pairs))
(defq te_euro (apply (const cat) (map! (# "\xe2\x82\xac") '() 0 300)))
(assert-eq "a long str of UTF-8, its chunks not splitting one, back" te_euro (te-value te_euro))
(assert-true "and no \\xHH in it" (not (found? (te-line te_euro) "\\x")))
(assert-list-eq "a str written by hand, plain" (list "ls" "make it")
	(. (tree-load (string-stream "((:Fmap 1)\n\t:k\n\t((:list 2)\n\t\t\qls\q\n\t\t\qmake it\q))")) :find :k))
(assert-error "a bracket too many, text after the tree, not read"
	(tree-load (string-stream "((:Fmap 1)\n\t:k 1)\n\t:j 2)\n")) {More after the tree !})
(assert-true "space and comments after it, read"
	(tree-load (string-stream "((:Fmap 1)\n\t:k 1)\n\n; a note\n")))

;the root may be an atom of any kind, and comes back as it was
(assert-list-eq "roots not back" '() (filter (# (nql (te-round %0) %0)) (list 42 "x y" :k +te_third)))
(assert-list-eq "a list that begins :double is a list" '(:double "x") (te-round (list :double "x")))

;a tree of before, its numbers written as numbers, is read as it was
(defq te_old (tree-load (string-stream "((:Fmap 1)\n\t:k\n\t((:fixeds 2)\n\t\t1.5 -2.25))")))
(assert-true "an array written as numbers, read" (equal? (. te_old :find :k) (fixeds 1.5 -2.25)))

; --- the binary form: the same tree, (tree-save stream tree key_filters :t),
;read by (tree-load) as the text is, told by its first byte. Each of these
;through the binary and back writes the same text as it did, so is the same
;tree, every kind of atom, collection and array ---
(defun te-text (v)
	(defq ss (string-stream (cat "")))
	(tree-save ss v)
	(str ss))
(defun te-bin (v)
	(defq ss (string-stream (cat "")))
	(tree-save ss v '() :t)
	(str ss))
(defun te-bin-round (v) (tree-load (string-stream (te-bin v))))
(defq te_samples (list 42 -1 0x7fffffffffffffff (/ 1.0 3.0) +te_third +te_tenth :k 'plain (sym "a b") (sym "12")
	:nil :t "" "hello" (cat "a" (char 0) "b") "caf\xc3\xa9" (pad "" 2000 "ab")
	(list 1 (list 2 (list)) "s" :k) (scatter (Emap) :a 1 :b (list 1 2)) (scatter (Fmap) "k" +te_third)
	(scatter (Lmap) :z 1 :a 2) (. (Fset) :insert "x") (. (Lset) :insert :y) (pset "p" "q") (pmap "k1" "v1")
	(nums 1 -2) (fixeds 1.5) (path 1.0 2.0) te_long (floats +te_tenth) (bytes 0 255) (shorts -1 2) (ints -1 7)
	(doubles) (list (scatter (Fmap) :deep (list (doubles +te_third)))))
	te_bad (filter (# (nql (te-text %0) (te-text (te-bin-round %0)))) te_samples))
(assert-list-eq "samples that write another text once through the binary" '() te_bad)
(assert-eq "the binary begins with a 0 byte, the text never" 0 (code (first (te-bin (list 1)))))
(assert-true "an array's binary is its bytes, not its hex: smaller" (< (length (te-bin te_long)) (length (te-text te_long))))
(assert-error "a binary tree of a later version is not read"
	(tree-load (string-stream (cat (char 0) "TRE" (char 99)))) {Not a tree of this version !})
;cut short in its last value, a byte of it left or none: refused, not read
;with :nil there
(assert-error "a binary cut short in a number" (tree-load (string-stream (most (te-bin (list 1 "a" 3))))) {Tree cut short !})
(assert-error "in a double" (tree-load (string-stream (most (te-bin (list 1 +te_third))))) {Tree cut short !})
(assert-error "in a float, none of it left" (tree-load (string-stream (slice (te-bin (list 1 +float_3)) 0 (dec (neg +int_size))))) {Tree cut short !})
(assert-error "in a str" (tree-load (string-stream (most (te-bin (list 1 "abc"))))) {Tree cut short !})
(assert-error "in an array" (tree-load (string-stream (most (te-bin (nums 1 2))))) {Tree cut short !})

; --- several trees on a stream, each saved after the one before: (tree-load-all)
;reads them all, text or binary, a mix; (tree-load) one alone ---
(defq te_ss (string-stream (cat "")))
(tree-save te_ss (scatter (Fmap) :a 1))
(tree-save te_ss "two" '() :t)
(tree-save te_ss (list 3 "x"))
(tree-save te_ss +te_third)
(defq te_all (tree-load-all (string-stream (str te_ss))))
(assert-list-eq "every tree, in order, of the text and of the binary" '(4 1 "two" (3 "x") :t)
	(list (length te_all) (. (first te_all) :find :a) (second te_all) (third te_all) (= (last te_all) +te_third)))
(assert-list-eq "none, and no stream, none" '(() ()) (list (tree-load-all (string-stream "")) (tree-load-all :nil)))
(assert-error "a stream of several is not one tree"
	(tree-load (string-stream (str te_ss))) {More after the tree !})
(defq te_ss (string-stream (cat "")))
(assert-eq "trees saved all, given back" 3 (length (tree-save-all te_ss (list 1 "two" (list 3)))))
(assert-eq "and read all" "(1 \qtwo\q (3))" (str (tree-load-all (string-stream (str te_ss)))))
(defq te_ss (string-stream (cat "")))
(tree-save-all te_ss (list (scatter (Fmap) :a 1) +te_third) '() :t)
(assert-true "binary, all" (= (second (tree-load-all (string-stream (str te_ss)))) +te_third))
(assert-eq "saved all to no stream, :nil" :nil (tree-save-all :nil (list 1)))
