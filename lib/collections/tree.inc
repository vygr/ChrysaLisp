;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; collection tree load/save
;
; A tree is text the Lisp reader reads, docs/lisp/collections.md: each
; collection a list, its first item its type and size, then what it holds;
; an atom as it prints, or a list headed by a keyword where it has no text
; the reader takes. So a list whose first item is a list is a collection,
; one whose first item is a keyword is an atom:
;
;	(:cat "..." ...)	a long str, its chunks
;	(:sym "...")	a symbol that does not print as itself, its name
;
; A number of any kind is as it prints, 1, 1.5, 0.1d a double and 0.1f a float,
; which the reader takes back to the bit. A tree of before those had a text has
; (:double "hex") and (:float "hex"), its bits, and is read too.
;
; A str is its text in quotes, the reader's escapes taking back what is
; not printable, (tree-text): printable ASCII and UTF-8 as they are, \q \\
; \n \t \r \f \v \b, and any other byte \xHH. Nothing more is decoded.
;
; An array of numbers, a nums, fixeds, path, doubles or floats, or a raw
; bytes, shorts or ints, of no more than +tree_line is its numbers, to be read
; and edited. A longer one is the hex of its bytes as they are in memory. A line of it is +tree_line elements, never part
; of one, so each is decoded and pushed onto the array as its elements,
; with no number parsed.
; The root may be any of them, an atom too, and a stream may hold several,
; one after another, (tree-load-all).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(defq +char_class_ascii (const (cat " !" {""}
			"#$%&'()*+,-./0123456789:;<=>?@"
			"ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`"
			"abcdefghijklmnopqrstuvwxyz{|}~")))

(defun tree-type (collection)
	; (tree-type collection) -> type
	(if (eql (defq type (last (type-of collection))) :hmap)
		(setq type (last (. collection :type_of)))) type)

;the arrays of numbers, written as the hex of their bytes, and how many
;elements a line of one is
(defq +tree_arrays ''(:nums :fixeds :path :doubles :floats :bytes :shorts :ints) +tree_line 16
	+tree_collections ''(:list :pset :pmap :Emap :Lmap :Fmap :Lset :Fset
		:nums :fixeds :path :doubles :floats :bytes :shorts :ints))

(defun tree-collection? (type)
	; (tree-collection? type) -> :nil | type
	(some (# (if (eql %0 type) %0)) +tree_collections))

(defun nums-width (array)
	; (nums-width array) -> bytes
	;how many bytes an element of an array of numbers is
	(cond
		((or (floats? array) (ints? array)) +int_size)
		((shorts? array) +short_size)
		((bytes? array) +byte_size)
		(+long_size)))

(defun nums-bytes (array)
	; (nums-bytes array) -> str
	;an array's elements as they are in memory
	(defq n (* (length array) (nums-width array)))
	(if (> n 0) (obj-set (str-alloc n) +str_data n array) ""))

(defun tree-hex (array)
	; (tree-hex array) -> (str ...)
	;the hex of an array's bytes, a line of it each +tree_line elements
	(defq line (* 2 +tree_line (nums-width array)) hex (hex-encode (nums-bytes array)))
	(map! (# (slice hex (* (!) line) (min (length hex) (* (inc (!)) line))))
		'() 0 (/ (+ (length hex) (dec line)) line)))

(defq +tree_chunk_size 512
	;what in a symbol's name stops it printing as itself, in order, as
	;(bskipn) looks a char up by halves, and what it may not begin with, so
	;it is not read as a number
	+tree_sym_odd (cat (char 9) (char 10) (char 13) " " (char 34) "'(),;[\\]`{}")
	+tree_digits "0123456789")

(defun tree-sym-plain? (s)
	; (tree-sym-plain? sym) -> :t | :nil
	;does a symbol print as itself, the reader taking it back the same
	(defq name (str s) n (length name))
	(and (> n 0)
		(= (bskipn +tree_sym_odd name 0) n)
		(every (# (<= 33 (code %0) 126)) name)
		(not (find (first name) +tree_digits))
		(nand (> n 1) (eql (first name) "-") (find (second name) +tree_digits))))

(defun tree-bits (array)
	; (tree-bits array) -> str
	;the hex of the one number of an array, its bits
	(first (tree-hex array)))

(defun tree-utf8 (s i n)
	; (tree-utf8 str i n) -> 0 | bytes
	;how many bytes the UTF-8 character at i of a str of n is, 0 if none
	;starts there: its lead, then those after it, the first in a range of
	;its lead's, no overlong form, surrogate or past 0x10FFFF, the rest
	;0x80 to 0xBF
	(defq c (code s 1 i) k 0 lo 0x80 hi 0xbf)
	(cond
		((<= 0xc2 c 0xdf) (setq k 1))
		((<= 0xe0 c 0xef) (setq k 2)
			(cond ((= c 0xe0) (setq lo 0xa0)) ((= c 0xed) (setq hi 0x9f))))
		((<= 0xf0 c 0xf4) (setq k 3)
			(cond ((= c 0xf0) (setq lo 0x90)) ((= c 0xf4) (setq hi 0x8f)))))
	(cond
		((or (= k 0) (>= (+ i k) n)) 0)
		((not (<= lo (code s 1 (inc i)) hi)) 0)
		(:t (defq j 2)
			(while (and (<= j k) (<= 0x80 (code s 1 (+ i j)) 0xbf)) (++ j))
			(if (> j k) (inc k) 0))))

(defun tree-text (s)
	; (tree-text str) -> str
	;a str as the text inside its quotes, the reader's unescape taking it
	;back to the byte: printable ASCII and UTF-8 as they are, the reader's
	;escapes, (escape), and any other byte \xHH
	(cond
		((= (rbskip +char_class_ascii (defq esc (escape s)) -1) 0) esc)
		(:t (defq out (list) i 0 n (length esc))
			(while (< i n)
				(defq c (code esc 1 i))
				(cond
					((<= 32 c 126) (push out (elem-get esc i)) (++ i))
					((> (defq u (if (> c 127) (tree-utf8 esc i n) 0)) 0)
						(push out (slice esc i (+ i u))) (setq i (+ i u)))
					(:t (push out (cat "\\x" (byte-to-hex-str c))) (++ i))))
			(apply (const cat) out))))

(defun tree-chunks (s)
	; (tree-chunks str) -> (str ...)
	;a str in chunks of +tree_chunk_size bytes or less, none ending inside a
	;UTF-8 character
	(defq out (list) at 0 n (length s))
	(while (< at n)
		(defq end (min n (+ at +tree_chunk_size)))
		(if (< end n)
			(while (and (> end (inc at)) (<= 0x80 (code s 1 end) 0xbf)) (-- end)))
		(push out (slice s at end))
		(setq at end))
	out)

(defun tree-encode (atom)
	; (tree-encode atom) -> atom
	;an atom as text the reader takes back the same
	(cond
		((sym? atom) (if (tree-sym-plain? atom) atom
			(cat "(:sym \q" (tree-text (str atom)) "\q)")))
		((num? atom) atom)
		((str? atom)
			(if (<= (length atom) +tree_chunk_size)
				(cat "\q" (tree-text atom) "\q")
				(cat "(:cat\n\t\t"
					(join (map (# (cat "\q" (tree-text %0) "\q")) (tree-chunks atom)) "\n\t\t")
					")")))
		((throw "Invalid tree encode !" atom))))

(defun tree-decode (atom)
	; (tree-decode atom) -> atom
	;an atom as (tree-encode) wrote it, or wrote it before the reader had doubles and floats, the reader having
	;taken its escapes
	(cond
		((list?? atom)
			(case (first atom)
				(:cat (apply (const cat) (rest atom)))
				(:double (first (push (doubles) (hex-decode (second atom)))))
				(:float (first (push (floats) (hex-decode (second atom)))))
				(:sym (sym (second atom)))
				(:t (throw "Invalid tree decode !" atom))))
		((or (sym? atom) (num? atom) (str? atom)) atom)
		((throw "Invalid tree decode !" atom))))

(defun tree-buckets (collection type)
	; (tree-buckets collection type) -> num
	(if (or (find type '(:list :pset :pmap)) (find type +tree_arrays))
		(length collection)
		(if (find type '(:Lmap :Lset)) 1
			(get :num_buckets collection))))

(defun tree-make ((type &optional buckets))
	; (tree-make ((type [buckets])) -> collection
	(setd buckets 1)
	(case type
		(:Lset (Lset))
		(:Lmap (Lmap))
		(:Emap (Emap buckets))
		(:Fmap (Fmap buckets))
		(:Fset (Fset buckets))
		(:nums (cap buckets (nums)))
		(:fixeds (cap buckets (fixeds)))
		(:path (cap buckets (path)))
		(:doubles (cap buckets (doubles)))
		(:floats (cap buckets (floats)))
		(:bytes (cap buckets (bytes)))
		(:shorts (cap buckets (shorts)))
		(:ints (cap buckets (ints)))
		(:pset (cap buckets (pset)))
		(:pmap (cap buckets (pmap)))
		(:t (cap buckets (list)))))

(defun tree-forms (root key_filters)
	; (tree-forms tree key_filters) -> forms
	;the typed lists of a collection and all it holds, what the text and the
	;binary forms both write: a collection a list, its first item (type
	;size), a map's items each (key value), an array's its array, an atom
	;as it is
	(defq out (list) stack (list root out))
	(while (defq l (pop stack) c (pop stack))
		(push l (list (defq type (tree-type c)) (tree-buckets c type)))
		(if (find type +tree_arrays) (setq type :array))
		(case type
			(:array (push l c))
			((:Emap :Lmap :Fmap)
				(. c :each (lambda (k v)
						(when (notany (# (eql k %0)) key_filters)
							(if (tree-collection? (tree-type v))
								(push stack v (setq v (list))))
							(push l (list k v))))))
			((:Fset :Lset)
				(. c :each (lambda (k)
						(when (notany (# (eql k %0)) key_filters)
							(if (tree-collection? (tree-type k))
								(push stack k (setq k (list))))
							(push l k)))))
			(:t (each (lambda (k)
						(if (tree-collection? (tree-type k))
							(push stack k (setq k (list))))
						(push l k)) c))))
	out)

(defun tree-print (stream out)
	; (tree-print stream forms)
	;the typed lists of a collection written as text, indented, each atom
	;as the reader takes it back, (tree-encode)
	(defq stack (list out 1) ws (const (pad "" 8 "\t")) wc 1)
	(write-line stream (str "(" (first out)))
	(while (defq i (pop stack) l (pop stack))
		(defq p (pad "" wc ws))
		(bind '(type buckets) (first l))
		(cond
			((< i (length l))
				(case type
					((:Emap :Lmap :Fmap)
						(bind '(k v) (elem-get l i))
						(push stack l (inc i))
						(setq k (tree-encode k))
						(cond
							((list?? v)
								;indent
								(++ wc)
								(push stack v 1)
								(write-line stream (str p k))
								(write-line stream (str p "(" (first v))))
							(:t (write-line stream (str p k " " (tree-encode v))))))
					((:nums :fixeds :path :doubles :floats :bytes :shorts :ints)
						;its numbers, or its hex if it is long, a line of it each so many elements
						(push stack l (length l))
						(if (<= (length (second l)) +tree_line)
							(if (nempty? (second l)) (write-line stream (cat p (slice (str (second l)) 1 -2))))
							(each (# (write-line stream (cat p "\q" %0 "\q"))) (tree-hex (second l)))))
					(:t (defq k (elem-get l i))
						(push stack l (inc i))
						(cond
							((list?? k)
								;indent
								(++ wc)
								(push stack k 1)
								(write-line stream (str p "(" (first k))))
							(:t (write-line stream (str p (tree-encode k))))))))
			(:t ;outdent
				(write-line stream (cat (rest p) ")"))
				(-- wc)))))

;;;;;;;;;;;;;;;;
; the binary form
;;;;;;;;;;;;;;;;

; The same typed lists as the text, each value a tag byte and then:
;
;	+tree_tag_nil +tree_tag_t	nothing
;	+tree_tag_int +tree_tag_fixed	8 bytes, its value
;	+tree_tag_double	8 bytes, its bits
;	+tree_tag_float	4 bytes, its bits
;	+tree_tag_sym +tree_tag_str	a long, its length, then its bytes
;	+tree_tag_list	a byte, its type's number in +tree_kinds, a long
;		its size, a long how many values, then the values, a map's
;		each key then its value
;	+tree_tag_array	a byte, its type's number in +tree_kinds, a long
;		how many elements, then its bytes as they are in memory
;
; little ended, after the magic, a 0 byte and "TRE", and a version byte,
; +tree_version. A text tree never starts with a 0 byte.

(enums +tree_tag 0
	(enum nil t int fixed double float sym str list array))

;the least version of an app's settings, its +config_version, kept in a
;.tre of this encoding: one older was written in the encoding before,
;which reads as something else, its strs in brackets say, so the app has
;its defaults in its place. Every app's settings are this version or more
(defq +config_since 100)

(defq +tree_magic "TRE" +tree_version 1
	+tree_kinds ''(:list :pset :pmap :Emap :Fmap :Lmap :Fset :Lset
		:nums :fixeds :path :doubles :floats :bytes :shorts :ints)
	+tree_maps ''(:Emap :Fmap :Lmap))

(defun tree-bin-atom (stream v)
	; (tree-bin-atom stream atom)
	;an atom, its tag and itself. A float is a double and a double a
	;fixed, as their types have it
	(cond
		((eql v :nil) (write-byte stream +tree_tag_nil))
		((eql v :t) (write-byte stream +tree_tag_t))
		((float? v) (write-byte stream +tree_tag_float) (write-blk stream (nums-bytes (floats v))))
		((double? v) (write-byte stream +tree_tag_double) (write-blk stream (nums-bytes (doubles v))))
		((fixed? v) (write-byte stream +tree_tag_fixed) (write-blk stream (nums-bytes (fixeds v))))
		((num? v) (write-byte stream +tree_tag_int) (write-long stream v))
		((or (sym? v) (str? v))
			(write-byte stream (if (sym? v) +tree_tag_sym +tree_tag_str))
			(write-long stream (length v))
			(write-blk stream (str v)))
		((throw "Invalid tree encode !" v))))

(defun tree-bin-put (stream out)
	; (tree-bin-put stream forms)
	;the typed lists of a collection, or an atom, in the binary form, each
	;value in the order the reader takes them
	(defq todo (list out))
	(while (nempty? todo)
		(defq v (pop todo))
		(cond
			((and (list?? v) (list?? (first v)))
				(bind '(type size) (first v))
				(cond
					((find type +tree_arrays)
						(write-byte stream +tree_tag_array)
						(write-byte stream (find type +tree_kinds))
						(cond
							((> (length v) 1)
								(write-long stream (length (second v)))
								(write-blk stream (nums-bytes (second v))))
							((write-long stream 0))))
					(:t (defq items (rest v))
						;a map's items each (key value), its values one after
						;another
						(if (find type +tree_maps)
							(setq items (reduce (lambda (out (k v)) (push out k v)) items (list))))
						(write-byte stream +tree_tag_list)
						(write-byte stream (find type +tree_kinds))
						(write-long stream size)
						(write-long stream (length items))
						(each! (# (push todo %0)) (list items) -1 0))))
			((tree-bin-atom stream v)))))

(defun tree-bin-blk (stream size)
	; (tree-bin-blk stream size) -> str
	;all of so many bytes, a stream that ends before them is a tree cut short
	(defq blk (read-blk stream size))
	(if (and blk (= (length blk) size)) blk (throw "Tree cut short !" stream)))

(defun tree-bin-get (stream)
	; (tree-bin-get stream) -> forms
	;the typed lists, or an atom, the binary form after its magic is, as
	;the text's are once read and decoded: a map's items its keys and
	;values one after another, an array's its bytes
	(defq stack (list) out :nil done :nil)
	(until done
		(defq tag (read-char stream) value :nil open :nil)
		(cond
			((= tag +tree_tag_nil))
			((= tag +tree_tag_t) (setq value :t))
			((= tag +tree_tag_int) (setq value (ifn (read-long stream) (throw "Tree cut short !" stream))))
			((= tag +tree_tag_fixed) (setq value (first (push (fixeds) (tree-bin-blk stream +long_size)))))
			((= tag +tree_tag_double) (setq value (first (push (doubles) (tree-bin-blk stream +long_size)))))
			((= tag +tree_tag_float) (setq value (first (push (floats) (tree-bin-blk stream +int_size)))))
			((or (= tag +tree_tag_sym) (= tag +tree_tag_str))
				(defq n (read-long stream) text (if (> n 0) (tree-bin-blk stream n) ""))
				(setq value (if (= tag +tree_tag_sym) (sym text) text)))
			((= tag +tree_tag_array)
				(defq type (elem-get +tree_kinds (read-char stream)) n (read-long stream)
					bytes (* n (nums-width (tree-make (list type 0)))))
				(setq value (list (list type n)))
				(if (> n 0) (push value (tree-bin-blk stream bytes))))
			((= tag +tree_tag_list)
				(defq type (elem-get +tree_kinds (read-char stream)) size (read-long stream)
					n (read-long stream))
				(setq value (list (list type size)))
				(if (> n 0) (setq open (list value n))))
			((throw "Invalid tree decode !" tag)))
		(cond
			;a collection with values to come is gone into
			(open (push stack open))
			;a value, the next of the collection it is in, which, if that
			;was its last, is a value of the one it is in in turn
			(:t (while (and (nempty? stack) (progn
						(bind '(l n) (last stack))
						(push l value)
						(elem-set (last stack) 1 (setq n (dec n)))
						(= n 0)))
					(setq value (first (pop stack))))
				(if (empty? stack) (setq out value done :t)))))
	out)

;;;;;;;;;;;;;;;;
; saving and loading
;;;;;;;;;;;;;;;;

(defun tree-save (stream root &optional key_filters binary)
	; (tree-save stream tree [key_filters binary]) -> tree | :nil
	;the tree as text, or with binary in the binary form; an atom alone
	(setd key_filters '())
	(defq out (if (tree-collection? (tree-type root)) (tree-forms root key_filters) root))
	(cond
		((not stream) :nil)
		(binary
			(write-byte stream 0)
			(write-blk stream +tree_magic)
			(write-byte stream +tree_version)
			(tree-bin-put stream out)
			root)
		((eql out root)
			(write-line stream (str (tree-encode root)))
			root)
		(:t (tree-print stream out)
			root)))

(defun tree-save-all (stream trees &optional key_filters binary)
	; (tree-save-all stream trees [key_filters binary]) -> trees | :nil
	;each tree after the one before, as (tree-save) writes one, for
	;(tree-load-all) to read them all
	(when stream
		(each (# (tree-save stream %0 key_filters binary)) trees)
		trees))

(defun tree-load-tree (items decode to_bytes)
	; (tree-load-tree items decode to_bytes) -> tree
	;the collection the typed lists are, and all it holds: an atom made by
	;decode, (tree-decode) of the text, as it is of the binary, a line of an
	;array's by to_bytes, (hex-decode) of the text
	(defq root (tree-make (first items))
		stack (list (rest items) root))
	(while (defq node (pop stack) items (pop stack))
		(case (tree-type node)
			((:Emap :Lmap :Fmap)
				(each (lambda ((k v))
						(if (and (list?? v) (list?? (first v)))
							(push stack (rest v) (setq v (tree-make (first v))))
							(setq v (decode v)))
						(. node :insert (decode k) v)) (partition items 2)))
			((:Fset :Lset)
				(each (lambda (k)
						(if (and (list?? k) (list?? (first k)))
							(push stack (rest k) (setq k (tree-make (first k))))
							(setq k (decode k)))
						(. node :insert k)) items))
			((:nums :fixeds :path :doubles :floats :bytes :shorts :ints)
				;each line its elements' bytes, pushed on as they are; a
				;number, of a text tree of before, as it is
				(each (# (push node (if (str? %0) (to_bytes %0) %0))) items))
			(:t (each (lambda (k)
						(if (and (list?? k) (list?? (first k)))
							(push stack (rest k) (setq k (tree-make (first k))))
							(setq k (decode k)))
						(push node k)) items))))
	root)

(defun tree-next (stream c)
	; (tree-next stream c) -> :nil | (root c)
	;the tree on a stream that starts with the char c, read already, the
	;text form or the binary, told by its first byte past any space, and
	;the char after it; :nil if there is none. A root that is not a
	;collection, a list whose first item is a list, is an atom
	(while (and c (> c 0) (<= c 32)) (setq c (read-char stream)))
	(cond
		((or (not c) (< c 0)) :nil)
		((= c 0)
			(unless (and (eql (read-blk stream (length +tree_magic)) +tree_magic)
					(= (read-char stream) +tree_version))
				(throw "Not a tree of this version !" stream))
			(defq items (tree-bin-get stream))
			(list (if (and (list?? items) (list?? (first items)))
					(tree-load-tree items (const identity) (const identity))
					items)
				(read-char stream)))
		((nand (defq got (read stream c)) (defq items (first got))) :nil)
		((list (if (and (list?? items) (list?? (first items)))
				(tree-load-tree items (const tree-decode) (const hex-decode))
				(tree-decode items))
			(second got)))))

(defun tree-load (stream)
	; (tree-load stream) -> tree | :nil
	;the tree on a stream, the text form or the binary, and nothing after
	;it but space and comments, so a file edited by hand and broken, a
	;bracket too many, is not read as a part of itself. :nil if there is no
	;stream, or nothing in it to read. A stream of several, (tree-load-all)
	(when (and stream (defq got (tree-next stream (read-char stream))))
		(if (tree-next stream (second got)) (throw "More after the tree !" stream))
		(first got)))

(defun tree-load-all (stream)
	; (tree-load-all stream) -> (tree ...)
	;the trees on a stream, one after another to its end, each in the text
	;form or the binary, as (tree-save) wrote each, an empty list if none
	(defq out (list) got (if stream (list :nil (read-char stream))))
	(while (and got (setq got (tree-next stream (second got))))
		(push out (first got)))
	out)

(defun tree-str (tree)
	; (tree-str tree) -> str
	;a tree as its text
	(defq out (string-stream (cat "")))
	(tree-save out tree)
	(str out))

(defun str-tree (text)
	; (str-tree str) -> tree
	;the tree of a text, or of its binary, (tree-str) the other way
	(tree-load (string-stream text)))

;module
(export-symbols '(nums-width nums-bytes tree-str str-tree tree-load tree-load-all tree-save tree-save-all tree-encode tree-decode +config_since))
(env-pop)
