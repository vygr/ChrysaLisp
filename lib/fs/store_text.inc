;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What a store says as text, and who keeps what of it
;
; An entry of the path map as a line, and a block of a manifest, the list
; of an object's blocks, as they are kept, ./store.inc, and as they go by
; mail between the Storage service and those that ask it,
; service/storage/app.inc. So one that only asks reads both by this, and
; loads nothing of what keeps a store.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././crypto/sha256.inc")

(enums +store_entry 0
	(enum path hash bytes vv writer seen deleted copies))

;module
(env-push)

;the first line of a manifest, and of a block of one that is a tree
(defq +store_object_magic "CHRYSA_OBJECT 1" +store_tree_magic "CHRYSA_TREE 1"
	;how many names a block of a manifest has at most, 65 bytes each, so
	;it is no bigger than a block of the object
	+store_manifest_names 1000 +store_lf "\n"
	;where the paths of a snapshot are, snapshots/<name>/<its path>
	+store_snapshots "snapshots/")

(defun store-lines (text)
	; (store-lines text) -> (line ...)
	(filter (const nempty?) (split (ifn text "") +store_lf)))

(defun store-text (lines)
	; (store-text lines) -> text
	(apply (const cat) (cat (list "") (map (# (cat %0 +store_lf)) lines))))

(defun store-vv-total (vv)
	; (store-vv-total vv) -> num
	;how many times the path has been written, as far as it knows
	(reduce (lambda (sum (who count)) (+ sum count)) vv 0))

(defun store-vv-text (vv)
	(if (empty? vv) "-" (join (map (lambda ((who count)) (cat who ":" (str count))) vv) ",")))

(defun store-vv-read (text)
	(if (eql text "-") (list)
		(map (lambda (part) (defq at (find ":" part))
				(list (slice part 0 at) (str-to-num (slice part (inc at) -1))))
			(split text ","))))

(defun store-entry-line (entry)
	;the path is last, it may have spaces in it
	;how many copies, if it is said, is after the deleted, 0/5: an entry
	;written before there was such a thing reads as not said
	(bind '(name hash size vv writer seen deleted copies) entry)
	(join (list (if (eql hash "") "-" (hex-encode hash)) (str size) (store-vv-text vv) writer
			(if (empty? seen) "-" (join seen ",")) (cat (if deleted "1" "0") (if (> copies 0) (cat "/" (str copies)) "")) name) " "))

(defun store-entry-read (line)
	(defq parts (split line " "))
	(when (>= (length parts) 7)
		;a path with no space in it, most, is had as it is: 1.17 -> 0.84 us
		(bind '(hash size vv writer seen deleted &rest names) parts)
		(list (if (= (length names) 1) (first names) (join names " ")) (if (eql hash "-") "" (hex-decode hash)) (str-to-num size)
			(store-vv-read vv) writer (if (eql seen "-") (list) (split seen ",")) (starts-with "1" deleted)
			(if (defq at (find "/" deleted)) (str-to-num (slice deleted (inc at) -1)) 0))))

(defun store-manifest-text (size names)
	; (store-manifest-text size names) -> data
	;what is kept for an object: how long it is, and its blocks in order
	(store-text (cat (list +store_object_magic (str size)) (map (const hex-encode) names))))

(defun store-tree-text (size height names)
	; (store-tree-text size height names) -> data
	;a block of the manifest of a big object, over the blocks of its
	;manifest that are one lower, the lowest of them over its blocks
	(store-text (cat (list +store_tree_magic (str size) (str height)) (map (const hex-encode) names))))

(defun store-manifest-read (data)
	; (store-manifest-read data) -> :nil | (size height names)
	;a block of a manifest. Of height 0 its names are of the object's
	;blocks, of more they are of blocks of the manifest one lower
	(defq lines (store-lines data))
	(cond
		((and (> (length lines) 1) (eql (first lines) +store_object_magic))
			(list (str-to-num (second lines)) 0 (map! (const hex-decode) (list lines) 2 -1)))
		((and (> (length lines) 2) (eql (first lines) +store_tree_magic))
			(list (str-to-num (second lines)) (str-to-num (third lines)) (map! (const hex-decode) (list lines) 3 -1)))))

(defun store-manifest-make (size names put)
	; (store-manifest-make size names put) -> :nil | hash
	; (put data) -> :nil | hash
	;the manifest of an object of these blocks, each block of it given to
	;put, which keeps it and says its name: the name of its top. One of no
	;more than +store_manifest_names blocks is the one block, as it always
	;was. A bigger one is a tree of them, no block of it bigger than a
	;block of the object, so no message is ever the whole of it. Only the
	;top says how long the object is. :nil if put could not keep one
	(defq height 0 level names)
	(while (and level (> (length level) +store_manifest_names))
		(defq up (list) at 0)
		(while (and up (< at (length level)))
			(defq part (slice level at (min (length level) (+ at +store_manifest_names)))
				hash (put (if (= height 0) (store-manifest-text 0 part) (store-tree-text 0 height part))))
			(setq up (if hash (push up hash)) at (+ at +store_manifest_names)))
		(setq level up height (inc height)))
	(and level (put (if (= height 0) (store-manifest-text size level) (store-tree-text size height level)))))

(defun store-manifest-walk (hash fetch &optional parts)
	; (store-manifest-walk hash fetch [parts]) -> :nil | (size names tree)
	; (fetch name) -> :nil | data
	;the object a manifest is of, each block of the manifest had by fetch:
	;how long it is, the names of its blocks in order, and the names of
	;the blocks of its manifest, the top first. :nil if a block of the
	;manifest can not be had. parts, if given, a list of two lists, is
	;given the names of the blocks of the manifest had and those not
	(defq level (list hash) size :nil names (list) tree (list) whole :t)
	(while level
		(defq lower (list))
		(each (lambda (name)
				(cond
					((and (defq data (fetch name)) (defq block (store-manifest-read data)))
						(push tree name)
						(unless size (setq size (first block)))
						(each (# (push (if (= (second block) 0) names lower) %0)) (third block)))
					(:t (setq whole :nil)
						(if parts (push (second parts) name)))))
			level)
		(setq level (if (nempty? lower) lower)))
	(if parts (each (# (push (first parts) %0)) tree))
	(if whole (list size names tree)))

(defun store-rank (name among copies)
	; (store-rank name among copies) -> (member ...)
	;of those members, the ones that are to keep a block of that name, as
	;many as there are to be copies. It is worked out of the name and who
	;they are and nothing else: anything that knows the two knows who
	;keeps a block, a gopher too, and has nobody to ask.
	;
	;The members are put in an order that is the block's own, and the
	;first so many keep it. So to ask for more copies adds members to
	;those that keep it and moves it from none, and to ask for fewer
	;takes the last of them away
	(defq scored (sort (map (# (list (sha256 (cat name %0)) %0)) among)
			(# (cmp (first %1) (first %0)))))
	(map! (const second) (list scored) 0 (min copies (length scored))))

;module
(export-symbols '(store-lines store-text store-vv-total store-vv-text store-vv-read store-entry-line store-entry-read
	store-manifest-text store-tree-text store-manifest-read store-manifest-make store-manifest-walk store-rank
	+store_lf +store_manifest_names +store_snapshots))
(env-pop)
