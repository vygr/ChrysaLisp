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

; --- empty collections ---
(test-cases
	(. (te-round (Fmap)) :size) 0
	(. (te-round (Emap)) :empty?) :t
	(. (te-round (Fset)) :size) 0
	(. (te-value (Fmap)) :size) 0
	(te-value (list)) '())

; --- values that need care in the file ---
(test-cases
	(te-value "") ""
	(te-value -5) -5
	(te-value -1.5) -1.5
	(te-value :t) :t
	(te-value 'a_symbol) 'a_symbol
	(te-value "a b\tc") "a b\tc"
	(te-value "line1\nline2") "line1\nline2"
	(te-value "say \qhi\q") "say \qhi\q"
	(te-value "{brace}") "{brace}"
	(te-value "(paren)") "(paren)"
	(te-value "[square]") "[square]"
	(te-value "back\\slash") "back\\slash"
	(te-value "; not a comment") "; not a comment"
	(te-value (list 1 (list 2 (list)) "x" :s)) '(1 (2 ()) "x" :s))

;a string too long for one chunk is split, and joined on load
(defq te_long (apply (const cat) (map! (# (str (!) ",")) '() 0 400)))
(assert-eq "long string round trip" te_long (te-value te_long))
(assert-true "long string is long" (> (length te_long) 1000))

; --- keys that are not symbols ---
(defq te_m (Fmap))
(. te_m :insert "str key" 1)
(. te_m :insert 7 2)
(defq te_l (te-round te_m))
(assert-eq "string key" 1 (. te_l :find "str key"))
(assert-eq "number key" 2 (. te_l :find 7))

; --- an Lmap keeps its order ---
(defq te_m (Lmap))
(. te_m :insert :b 1)
(. te_m :insert :a 2)
(assert-list-eq "Lmap order kept" '((:b 1) (:a 2)) (. (te-round te_m) :tolist))

; --- a set of values ---
(defq te_s (Fset))
(each (# (. te_s :insert %0)) (list 1 "two" :three))
(defq te_l (te-round te_s))
(assert-eq "set size" 3 (. te_l :size))
(assert-true "set str member" (. te_l :find "two"))
(assert-true "set sym member" (. te_l :find :three))

; --- nothing to load gives :nil ---
(test-cases
	(tree-load :nil) :nil
	(tree-load (memory-stream)) :nil
	(tree-load (string-stream "")) :nil
	(tree-load (string-stream "  \n")) :nil
	(tree-load (string-stream "; just a comment")) :nil)

;an array of numbers is a tree value, of any kind, the hex of its bytes, so
;each number comes back to the bit, a double and a float too
(defq +te_third (n2d (/ 1.0 3.0)) +te_tenth (n2f 0.1))
(defq te_nums (te-value (nums 1 -2 3)) te_fixeds (te-value (fixeds 1.5 -2.25))
	te_doubles (te-value (doubles +te_third (neg +te_third))) te_floats (te-value (floats +te_tenth))
	te_bytes (te-value (bytes 0 127 255)) te_ints (te-value (ints -1 2147483647)))
(assert-true "a nums value, a nums back" (and (nums?? te_nums) (equal? te_nums (nums 1 -2 3))))
(assert-true "a fixeds value, a fixeds back" (and (fixeds?? te_fixeds) (equal? te_fixeds (fixeds 1.5 -2.25))))
(assert-true "a doubles value, a doubles back to the bit"
	(and (doubles? te_doubles) (equal? te_doubles (doubles +te_third (neg +te_third)))))
(assert-true "a floats value, a floats back" (and (floats? te_floats) (equal? te_floats (floats +te_tenth))))
(assert-true "a raw bytes and ints back" (and (equal? te_bytes (bytes 0 127 255)) (equal? te_ints (ints -1 2147483647))))
(assert-eq "an empty doubles, an empty doubles back" 0 (length (te-value (doubles))))

;a long one is a line of its hex each 16 elements, never part of one
(defq te_long (doubles) te_ss (string-stream (cat "")))
(times 40 (push te_long (* +te_third (n2d (!)))))
(tree-save te_ss te_long)
(defq te_lines (filter (# (find "\q" %0)) (split (str te_ss) "\n")))
(assert-list-eq "40 doubles are three lines, 16, 16 and 8" '(258 258 130)
	(map (# (- (length %0) (find "\q" %0))) te_lines))
(assert-true "and come back the same" (equal? (te-round te_long) te_long))

;a double or a float alone is its bits, (:double "hex") (:float "hex"), as
;the reader has no text for them; a symbol that does not print as itself is
;its name, (:sym "name"); one that does is as it was
(defq te_d (te-value +te_third) te_f (te-value +te_tenth))
(assert-true "a double value, a double back to the bit" (and (double? te_d) (not (float? te_d)) (= te_d +te_third)))
(assert-true "a float value, a float back" (and (float? te_f) (= te_f +te_tenth)))
(assert-eq "a symbol with a space" (sym "a b") (te-value (sym "a b")))
(assert-eq "a symbol with a bracket" (sym "a(b") (te-value (sym "a(b")))
(assert-eq "a symbol that looks a number" (sym "12") (te-value (sym "12")))
(assert-eq "a symbol of a minus and a digit" (sym "-5") (te-value (sym "-5")))
(assert-eq "a minus alone, a symbol" (sym "-") (te-value (sym "-")))
(defq te_ss (string-stream (cat "")))
(tree-save te_ss (scatter (Fmap) :k 'plain))
(assert-true "a plain symbol is written as itself" (found? (str te_ss) "plain"))

;a str is its text in quotes, to be read and edited: printable ASCII and
;UTF-8 as they are, the reader's escapes, and any other byte \xHH, nothing
;more to decode
(defun te-line (v)
	;how a value is written, the line of it in a map
	(defq ss (string-stream (cat "")))
	(tree-save ss (scatter (Fmap) :k v))
	;a tab, :k and a space before it
	(slice (second (split (str ss) "\n")) 4 -1))
(assert-eq "a str as it is" "\qls -l\q" (te-line "ls -l"))
(assert-eq "its escapes" "\qa\\tb\\qc\\q\\\\\q" (te-line "a\tb\qc\q\\"))
(assert-eq "UTF-8 as it is" "\qcaf\xc3\xa9 \xe2\x82\xac\q" (te-line "caf\xc3\xa9 \xe2\x82\xac"))
(assert-eq "a byte not of UTF-8, \\xHH, the rest as it is" "\qa\\xFFb\\x01\q" (te-line (cat "a" (char 255) "b" (char 1))))
(assert-eq "a UTF-8 lead cut short, \\xHH" "\q\\xC3x\q" (te-line (cat (char 0xc3) "x")))
(assert-eq "an overlong form, \\xHH" "\q\\xC0\\x80\q" (te-line (cat (char 0xc0) (char 0x80))))
(assert-eq "a surrogate, \\xHH" "\q\\xED\\xA0\\x80\q" (te-line (cat (char 0xed) (char 0xa0) (char 0x80))))
(assert-eq "a symbol not plain, its name in quotes" "(:sym \qa b\q)" (te-line (sym "a b")))
(defq te_bytes (apply (const cat) (map! (# (char (!))) '() 0 256)))
(assert-eq "every byte, 0 to 255, back" te_bytes (te-value te_bytes))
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
(assert-eq "a number root" 42 (te-round 42))
(assert-eq "a str root" "x y" (te-round "x y"))
(assert-eq "a keyword root" :k (te-round :k))
(assert-true "a double root, to the bit" (= (te-round +te_third) +te_third))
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
(assert-eq "every sample through the binary writes the same text" 0 (length te_bad))
(assert-eq "the binary begins with a 0 byte, the text never" 0 (code (first (te-bin (list 1)))))
(assert-true "a double through the binary is a double" (double? (. (te-bin-round (scatter (Fmap) :k +te_third)) :find :k)))
(assert-true "an array's binary is its bytes, not its hex: smaller" (< (length (te-bin te_long)) (length (te-text te_long))))
(assert-error "a binary tree of a later version is not read"
	(tree-load (string-stream (cat (char 0) "TRE" (char 99)))) {Not a tree of this version !})

; --- several trees on a stream, each saved after the one before: (tree-load-all)
;reads them all, text or binary, a mix; (tree-load) one alone ---
(defq te_ss (string-stream (cat "")))
(tree-save te_ss (scatter (Fmap) :a 1))
(tree-save te_ss "two" '() :t)
(tree-save te_ss (list 3 "x"))
(tree-save te_ss +te_third)
(defq te_all (tree-load-all (string-stream (str te_ss))))
(assert-eq "every tree, in order" 4 (length te_all))
(assert-eq "the first a map" 1 (. (first te_all) :find :a))
(assert-eq "the second from the binary" "two" (second te_all))
(assert-list-eq "the third a list" '(3 "x") (third te_all))
(assert-true "the last a double, to the bit" (= (last te_all) +te_third))
(assert-list-eq "none, none" '() (tree-load-all (string-stream "")))
(assert-list-eq "no stream, none" '() (tree-load-all :nil))
(assert-list-eq "one, a list of it" '(1 2) (first (tree-load-all (string-stream "((:list 2) 1 2)"))))
(assert-error "a stream of several is not one tree"
	(tree-load (string-stream (str te_ss))) {More after the tree !})
(defq te_ss (string-stream (cat "")))
(assert-eq "trees saved all, given back" 3 (length (tree-save-all te_ss (list 1 "two" (list 3)))))
(assert-eq "and read all" "(1 \qtwo\q (3))" (str (tree-load-all (string-stream (str te_ss)))))
(defq te_ss (string-stream (cat "")))
(tree-save-all te_ss (list (scatter (Fmap) :a 1) +te_third) '() :t)
(assert-true "binary, all" (= (second (tree-load-all (string-stream (str te_ss)))) +te_third))
(assert-eq "saved all to no stream, :nil" :nil (tree-save-all :nil (list 1)))
