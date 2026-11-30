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
;	(:double "hex")	a double, its bits
;	(:float "hex")	a float, its bits
;	(:sym "hex")	a symbol that does not print as itself
;
; An array of numbers, a nums, fixeds, path, doubles or floats, or a raw
; bytes, shorts or ints, is the hex of its bytes as they are in memory,
; every number to the bit. A line of it is +tree_line elements, never part
; of one, so each is decoded and pushed onto the array as its elements,
; with no number parsed. One written as numbers, a tree of before, is read
; too. The root may be any of them, an atom too.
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

(defun tree-width (array)
	; (tree-width array) -> bytes
	;how many bytes an element of an array of numbers is
	(cond
		((or (floats? array) (ints? array)) +int_size)
		((shorts? array) +short_size)
		((bytes? array) +byte_size)
		(+long_size)))

(defun tree-bytes (array)
	; (tree-bytes array) -> str
	;an array's elements as they are in memory
	(defq n (* (length array) (tree-width array)))
	(if (> n 0) (obj-set (str-alloc n) +str_data n array) ""))

(defun tree-hex (array)
	; (tree-hex array) -> (str ...)
	;the hex of an array's bytes, a line of it each +tree_line elements
	(defq line (* 2 +tree_line (tree-width array)) hex (hex-encode (tree-bytes array)))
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
		(not (and (> n 1) (eql (first name) "-") (find (second name) +tree_digits)))))

(defun tree-bits (array)
	; (tree-bits array) -> str
	;the hex of the one number of an array, its bits
	(first (tree-hex array)))

(defun tree-encode-chunk (atom)
	(if (/= (rbskip +char_class_ascii (defq esc (escape atom)) -1) 0)
		(hex-encode atom)
		(cat "[" esc "]")))

(defun tree-encode (atom)
	; (tree-encode atom) -> atom
	;an atom as text the reader takes back the same: a float is a double
	;and a double a fixed, as their types have it
	(cond
		((sym? atom) (if (tree-sym-plain? atom) atom
			(cat "(:sym \q" (hex-encode (str atom)) "\q)")))
		((float? atom) (cat "(:float \q" (tree-bits (floats atom)) "\q)"))
		((double? atom) (cat "(:double \q" (tree-bits (doubles atom)) "\q)"))
		((num? atom) atom)
		((str? atom)
			(defq enc (tree-encode-chunk atom))
			(if (<= (length enc) +tree_chunk_size)
				(cat "\q" enc "\q")
				(defq chunks (map! (lambda ()
							(defq off (* (!) +tree_chunk_size))
							(cat "\q" (slice enc off (min (length enc) (+ off +tree_chunk_size))) "\q"))
						'() 0 (/ (+ (length enc) (dec +tree_chunk_size)) +tree_chunk_size)))
				(cat "(:cat\n\t\t" (join chunks "\n\t\t") ")")))
		((throw "Invalid tree encode !" atom))))

(defun tree-decode-chunk (chunk)
	(if (eql (first chunk) "[")
		(slice chunk 1 -2)
		(hex-decode chunk)))

(defun tree-decode (atom)
	; (tree-decode atom) -> atom
	(cond
		((list?? atom)
			(case (first atom)
				(:cat (tree-decode-chunk (apply (const cat) (rest atom))))
				(:double (first (push (doubles) (hex-decode (second atom)))))
				(:float (first (push (floats) (hex-decode (second atom)))))
				(:sym (sym (hex-decode (second atom))))
				(:t (throw "Invalid tree decode !" atom))))
		((sym? atom) atom)
		((num? atom) atom)
		((str? atom) (tree-decode-chunk atom))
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
	;as the reader takes it back, (tree-encode), an array as its hex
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
						;its hex, a line of it each so many elements
						(push stack l (length l))
						(each (# (write-line stream (cat p "\q" %0 "\q"))) (tree-hex (second l))))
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
		((float? v) (write-byte stream +tree_tag_float) (write-blk stream (tree-bytes (floats v))))
		((double? v) (write-byte stream +tree_tag_double) (write-blk stream (tree-bytes (doubles v))))
		((fixed? v) (write-byte stream +tree_tag_fixed) (write-blk stream (tree-bytes (fixeds v))))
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
								(write-blk stream (tree-bytes (second v))))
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
			((= tag +tree_tag_int) (setq value (read-long stream)))
			((= tag +tree_tag_fixed) (setq value (first (push (fixeds) (read-blk stream +long_size)))))
			((= tag +tree_tag_double) (setq value (first (push (doubles) (read-blk stream +long_size)))))
			((= tag +tree_tag_float) (setq value (first (push (floats) (read-blk stream +int_size)))))
			((or (= tag +tree_tag_sym) (= tag +tree_tag_str))
				(defq n (read-long stream) text (if (> n 0) (read-blk stream n) ""))
				(setq value (if (= tag +tree_tag_sym) (sym text) text)))
			((= tag +tree_tag_array)
				(defq type (elem-get +tree_kinds (read-char stream)) n (read-long stream)
					bytes (* n (tree-width (tree-make (list type 0)))))
				(setq value (list (list type n)))
				(if (> n 0) (push value (read-blk stream bytes))))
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

(defun tree-load (stream)
	; (tree-load stream) -> tree | :nil
	;the text form or the binary, told by its first byte. :nil if there is
	;no stream, or nothing in it to read. A root that is not a collection,
	;a list whose first item is a list, is an atom
	(cond
		((not (and stream (defq c (read-char stream)))) :nil)
		((= c 0)
			(unless (and (eql (read-blk stream (length +tree_magic)) +tree_magic)
					(= (read-char stream) +tree_version))
				(throw "Not a tree of this version !" stream))
			(defq items (tree-bin-get stream))
			(if (and (list?? items) (list?? (first items)))
				(tree-load-tree items (const identity) (const identity))
				items))
		((not (defq items (first (read stream c)))) :nil)
		((not (and (list?? items) (list?? (first items)))) (tree-decode items))
		(:t (tree-load-tree items (const tree-decode) (const hex-decode)))))

;module
(export-symbols '(tree-load tree-save tree-encode tree-decode tree-decode-chunk))
(env-pop)
