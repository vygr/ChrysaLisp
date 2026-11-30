;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; collection tree load/save
;
; A tree is text: each collection its type and size, then what it holds.
; An array of numbers, a nums, fixeds, path, doubles or floats, or a raw
; bytes, shorts or ints, is the hex of its bytes as they are in memory,
; every number to the bit, a double or a float too, which the reader has
; no text for. A line of it is +tree_line elements, never part of one, so
; each is decoded and pushed onto the array as its elements, with no
; number parsed. One written as numbers, a tree of before, is read too.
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

(defun tree-hex (array)
	; (tree-hex array) -> (str ...)
	;the hex of an array's bytes, a line of it each +tree_line elements
	(defq n (* (length array) (tree-width array)) line (* 2 +tree_line (tree-width array))
		hex (if (> n 0) (hex-encode (obj-set (str-alloc n) +str_data n array)) ""))
	(map! (# (slice hex (* (!) line) (min (length hex) (* (inc (!)) line))))
		'() 0 (/ (+ (length hex) (dec line)) line)))

(defq +tree_chunk_size 512)

(defun tree-encode-chunk (atom)
	(if (/= (rbskip +char_class_ascii (defq esc (escape atom)) -1) 0)
		(hex-encode atom)
		(cat "[" esc "]")))

(defun tree-encode (atom)
	; (tree-encode atom) -> atom
	(cond
		((sym? atom) atom)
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
		((and (list?? atom) (eql (first atom) :cat))
			(tree-decode-chunk (apply (const cat) (rest atom))))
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

(defun tree-save (stream root &optional key_filters)
	; (tree-save stream tree [key_filters]) -> tree | :nil
	(when stream
		(setd key_filters '())
		(defq out (list) stack (list root out)
			ws (const (pad "" 8 "\t")) wc 1)
		;convert to typed list tree
		(while (defq l (pop stack) c (pop stack))
			(push l (list (defq type (tree-type c)) (tree-buckets c type)))
			(if (find type +tree_arrays) (setq type :array))
			(case type
				(:array (each (# (push l %0)) (tree-hex c)))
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
		;pretty write the typed list tree
		(push stack out 1)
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
							(each! (# (write-line stream (cat p "\q" %0 "\q"))) (list l) 1 -1))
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
					(-- wc))))
		root))

(defun tree-load (stream)
	; (tree-load stream) -> tree | :nil
	;:nil if there is no stream, or nothing in it to read
	(when (and stream (defq items (first (read stream))))
		(defq root (tree-make (first items))
			stack (list (rest items) root))
		(while (defq node (pop stack) items (pop stack))
			(case (tree-type node)
				((:Emap :Lmap :Fmap)
					(each (lambda ((k v))
							(if (and (list?? v) (nql (first v) :cat))
								(push stack (rest v) (setq v (tree-make (first v))))
								(setq v (tree-decode v)))
							(. node :insert (tree-decode k) v)) (partition items 2)))
				((:Fset :Lset)
					(each (lambda (k)
							(if (and (list?? k) (nql (first k) :cat))
								(push stack (rest k) (setq k (tree-make (first k))))
								(setq k (tree-decode k)))
							(. node :insert k)) items))
				((:nums :fixeds :path :doubles :floats :bytes :shorts :ints)
					;each line of its hex its elements' bytes, pushed on as
					;they are; a number, of a tree of before, as it is
					(each (# (push node (if (str? %0) (hex-decode %0) %0))) items))
				(:t (each (lambda (k)
							(if (and (list?? k) (nql (first k) :cat))
								(push stack (rest k) (setq k (tree-make (first k))))
								(setq k (tree-decode k)))
							(push node k)) items))))
		root))

;module
(export-symbols '(tree-load tree-save tree-encode tree-decode tree-decode-chunk))
(env-pop)
