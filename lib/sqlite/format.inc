;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; SQLite file format
;
; A database is pages of one size, a power of two from 512 to 65536, the
; first holding the file's 100 byte header before its own b-tree page. Every
; number of the format is big-endian and most sit at odd places, so they are
; read by the byte, (code-be) and the (get-*-be) family, never by an aligned
; reader. Varints carry rowids, lengths and serial types: 1 to 9 bytes, 7
; bits each high first, the top bit saying more follows, the ninth a whole
; 8 bits.
;
; A row is a record: a header, its own size then a serial type a column,
; and the values. A table is a b-tree of rowids, its rows only in its
; leaves (page type 13), interior pages (5) a child and the largest rowid
; under it a cell and the right-most child in the page header. An index is
; a b-tree of records, the columns then the rowid, whose interior pages (2)
; hold entries too, each between the children either side of it, the leaves
; (10) the rest. A payload too big for its page goes on in a chain of
; overflow pages, how much stays decided by (sqlite-local).
;
; This file reads a b-tree whole, in order, and builds one dense from its
; entries, every page as full as it goes, no freeblocks or fragments, so
; the writer of sqlite.inc can rewrite a whole file.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;shared with the importers
(defq +sqlite_header_size 100 +sqlite_index_interior 2 +sqlite_table_interior 5
	+sqlite_index_leaf 10 +sqlite_table_leaf 13)

(import "lib/consts/numbers.inc")

;module
(env-push)

(defq +sqlite_bias (<< 1 63) +sqlite_flip (lognot 0) +sqlite_whole (n2d 9200000000000000000)
	+sqlite_hair (/ (n2d 1) (n2d 1000000000000000)))

(defq +sqlite_magic (cat "SQLite format 3" (char 0))
	+sqlite_int_widths ''(0 1 2 3 4 6 8) +sqlite_min_cell 4
	+sqlite_leaf_head 8 +sqlite_interior_head 12)

;;;;;;;;;
; varints
;;;;;;;;;

(defun sqlite-varint (s i)
	; (sqlite-varint str idx) -> (num idx)
	;the varint at idx of the str, and the index just past it
	(defq v 0 e (+ i 8))
	(while (and (< i e) (>= (defq b (get-ubyte s i)) 0x80))
		(setq v (logior (<< v 7) (logand b 0x7f)) i (inc i)))
	(if (< i e)
		(list (logior (<< v 7) b) (inc i))
		(list (logior (<< v 8) (get-ubyte s i)) (inc i))))

(defun sqlite-varint-size (v)
	; (sqlite-varint-size num) -> 1..9
	(cond
		((<= 0 v 0x7f) 1)
		((/= 0 (logand v (const (<< 0xff 56)))) 9)
		(:t (defq n 0)
			(while (/= v 0) (setq v (>> v 7) n (inc n)))
			n)))

(defun sqlite-varint-str (v)
	; (sqlite-varint-str num) -> str
	;the varint of a number, a negative one 9 bytes
	(cond
		((<= 0 v 0x7f) (char v))
		((/= 0 (logand v (const (<< 0xff 56))))
			(defq out (list (char (logand v 0xff))) v (>> v 8))
			(times 8 (push out (char (logior 0x80 (logand v 0x7f)))) (setq v (>> v 7)))
			(apply (const cat) (reverse out)))
		(:t (defq out (list (char (logand v 0x7f))) v (>> v 7))
			(while (/= v 0)
				(push out (char (logior 0x80 (logand v 0x7f))))
				(setq v (>> v 7)))
			(apply (const cat) (reverse out)))))

;;;;;;;;
; values
;;;;;;;;

(defun sqlite-bytes-str (b)
	; (sqlite-bytes-str bytes) -> str
	(if (= (defq n (length b)) 0) "" (obj-set (str-alloc n) +str_data n b)))

(defun sqlite-double-bits (d)
	; (sqlite-double-bits double) -> num
	(code (set-double (str-alloc 8) 0 d) 8 0))

(defun sqlite-bits-double (n)
	; (sqlite-bits-double num) -> double
	(get-double (set-long (str-alloc 8) 0 n) 0))

(defun sqlite-int-type (v)
	; (sqlite-int-type num) -> serial type
	;the smallest that holds it, 8 and 9 for 0 and 1
	(cond
		((= v 0) 8) ((= v 1) 9)
		((<= -128 v 127) 1) ((<= -32768 v 32767) 2)
		((<= -8388608 v 8388607) 3) ((<= -2147483648 v 2147483647) 4)
		((<= -140737488355328 v 140737488355327) 5)
		(:t 6)))

(defun sqlite-rank (v)
	; (sqlite-rank value) -> 0..3
	;the order of the kinds: NULL, numbers, text, blobs
	(cond ((nil? v) 0) ((bytes? v) 3) ((num? v) 1) (:t 2)))

(defun sqlite-near (i d)
	; (sqlite-near int double) -> double
	;an integer to compare with a double: its double, but where that is the
	;double's and the double is whole, a hair either way as the integer is
	;more or less, so integers past 53 bits compare exactly
	(defq di (n2d i))
	(cond
		((/= di d) di)
		((not (< (abs d) +sqlite_whole)) di)
		((> i (defq w (n2i d))) (+ di (* (abs di) +sqlite_hair)))
		((< i w) (- di (* (abs di) +sqlite_hair)))
		(di)))

(defun sqlite-compare (a b)
	; (sqlite-compare value value) -> - | 0 | +
	;two values as SQLite orders them, text and blobs by their bytes
	(defq ra (sqlite-rank a) rb (sqlite-rank b))
	(cond
		((/= ra rb) (- ra rb))
		((= ra 0) 0)
		((= ra 1)
			(cond
				((and (double? a) (double? b)))
				((double? a) (setq b (sqlite-near b a)))
				((double? b) (setq a (sqlite-near a b))))
			(cond ((< a b) -1) ((> a b) 1) (0)))
		((= ra 2) (cmp a b))
		(:t (cmp (sqlite-bytes-str a) (sqlite-bytes-str b)))))

(defun sqlite-compare-list (a b &optional desc)
	; (sqlite-compare-list values values [descs]) -> - | 0 | +
	;two lists of values column by column, a column of descs not :nil the
	;other way about, a shorter list first where they agree
	(defq c 0 i -1 n (min (length a) (length b)))
	(while (and (= c 0) (< (setq i (inc i)) n))
		(setq c (sqlite-compare (elem-get a i) (elem-get b i)))
		(and desc (< i (length desc)) (elem-get desc i) (setq c (neg c))))
	(if (= c 0) (- (length a) (length b)) c))

;;;;;;;;;;;;;;;;;;;;;;;;;
; keys sorted by their bytes
;;;;;;;;;;;;;;;;;;;;;;;;;

;a list of values made a str whose bytes, by (cmp), sort as SQLite sorts
;the values: a byte for the kind, NULL, numbers, text, blobs; a number as
;its double, its sign bit flipped or all its bits if negative, then as an
;integer exactly, so integers past a double's 53 bits still sort; text and
;blobs their bytes, a nought doubled with a 255, and two noughts to end, so
;no key is the start of another; a DESC column's bytes all flipped


(defun sqlite-key-text (s)
	; (sqlite-key-text str) -> str
	(cat (if (find "\x00" s) (apply (const cat) (map (# (if (eql %0 "\x00") "\x00\xff" %0)) s)) s)
		"\x00\x00"))

(defun sqlite-key-part (v)
	; (sqlite-key-part value) -> str
	(cond
		((nil? v) "\x01")
		((bytes? v) (cat "\x04" (sqlite-key-text (sqlite-bytes-str v))))
		((num? v)
			(defq d (if (double? v) v (n2d v)) bits (sqlite-double-bits (if (= d +double_0) +double_0 d))
				exact (cond ((not (double? v)) v) ((and (< (abs d) +sqlite_whole) (= (n2d (n2i d)) d)) (n2i d)) (0)))
			(cat "\x02" (char-be (if (< bits 0) (logxor bits +sqlite_flip) (logior bits +sqlite_bias)) 8)
				(char-be (logxor exact +sqlite_bias) 8)))
		((cat "\x03" (sqlite-key-text v)))))

(defun sqlite-sort-key (values &optional descs)
	; (sqlite-sort-key values [descs]) -> str
	;the values as a key whose bytes sort as the values do, a column of descs
	;not :nil the other way about
	(apply (const cat) (map (lambda (v)
			(defq part (sqlite-key-part v))
			(if (and descs (< (!) (length descs)) (elem-get descs (!)))
				(apply (const cat) (map (# (char (logxor 0xff (code %0)))) part))
				part))
		values)))

;;;;;;;;;
; records
;;;;;;;;;

(defun sqlite-record (s)
	; (sqlite-record str) -> (value ...)
	;the values of a record: :nil, num, double, str for text, bytes for a blob
	(bind '(h j) (sqlite-varint s 0))
	(defq at h types (list))
	(when (> h (length s)) (throw "SQLite record header past its end !" h))
	(while (< j h)
		(bind '(st j) (sqlite-varint s j))
		(push types st))
	(map (lambda (st)
			(cond
				((>= st 12)
					(defq n (/ (- st 12) 2) v (slice s at (setq at (+ at n))))
					(if (= (logand st 1) 1) v (push (bytes) v)))
				((<= 1 st 6)
					(defq w (elem-get +sqlite_int_widths st) v (code-be s w at))
					(setq at (+ at w))
					(if (= w 8) v (sign-extend v (* w 8))))
				((= st 7)
					(sqlite-bits-double (code-be s 8 (- (setq at (+ at 8)) 8))))
				((= st 0) :nil)
				((= st 8) 0)
				((= st 9) 1)
				(:t (throw "SQLite reserved serial type !" st))))
		types))

(defun sqlite-record-str (values)
	; (sqlite-record-str (value ...)) -> str
	;a record of values, a fixed taken as a double, the smallest integer
	;type each
	(defq types (list) body (list))
	(each (lambda (v)
			(cond
				((nil? v) (push types 0))
				((bytes? v) (push types (+ 12 (* 2 (length v)))) (push body (sqlite-bytes-str v)))
				((fixed? v)
					(push types 7)
					(push body (char-be (sqlite-double-bits (n2d v)) 8)))
				((num? v)
					(push types (defq st (sqlite-int-type v)))
					(if (< st 8) (push body (char-be v (elem-get +sqlite_int_widths st)))))
				(:t (push types (+ 13 (* 2 (length v)))) (push body v))))
		values)
	(defq head (apply (const cat) (map (const sqlite-varint-str) types))
		hl (length head) n (inc hl))
	(until (= n (+ hl (sqlite-varint-size n))) (setq n (+ hl (sqlite-varint-size n))))
	(apply (const cat) (cat (list (sqlite-varint-str n) head) body)))

;;;;;;;;;
; payload
;;;;;;;;;

(defun sqlite-local (u p table)
	; (sqlite-local usable payload table) -> bytes on the page
	;how much of a payload of p bytes stays in its cell, the rest going to
	;overflow pages: a table leaf keeps up to u - 35, an index cell less
	(defq x (if table (- u 35) (- (/ (* (- u 12) 64) 255) 23)))
	(if (<= p x) p
		(defq m (- (/ (* (- u 12) 32) 255) 23) k (+ m (% (- p m) (- u 4))))
		(if (<= k x) k m)))

(defun sqlite-payload (data ps u at p table)
	; (sqlite-payload data page_size usable idx payload table) -> str
	;the payload of p bytes whose cell has it from idx, its overflow chain
	;followed
	(defq l (sqlite-local u p table))
	(if (= l p) (slice data at (+ at p))
		(defq parts (list (slice data at (+ at l))) left (- p l)
			next (get-uint-be data (+ at l)) pages (/ (length data) ps))
		(while (> left 0)
			(unless (<= 1 next pages) (throw "SQLite overflow page out of the file !" next))
			(defq base (* (dec next) ps) n (min left (- u 4)))
			(push parts (slice data (+ base 4) (+ base 4 n)))
			(setq left (- left n) next (get-uint-be data base)))
		(apply (const cat) parts)))

;;;;;;;;;;;;;;;;;
; reading a tree
;;;;;;;;;;;;;;;;;

(defun sqlite-tree (data ps u root)
	; (sqlite-tree data page_size usable root) -> ((rowid payload) ...) | (payload ...)
	;the entries of the b-tree from page root, in order: of a table its
	;rowids and payloads, of an index its payloads
	(defq stack (list root) out (list) pages (/ (length data) ps) seen 0)
	(while (defq item (pop stack))
		(cond
			((str? item) (push out item))
			((> (setq seen (inc seen)) pages) (throw "SQLite b-tree has a loop !" root))
			((not (<= 1 item pages)) (throw "SQLite page out of the file !" item))
			(:t (defq base (* (dec item) ps) h (if (= item 1) (+ base +sqlite_header_size) base)
					pt (get-ubyte data h) nc (get-ushort-be data (+ h 3)))
				(case pt
					(+sqlite_table_leaf
						(defq i -1 ptrs (+ h +sqlite_leaf_head))
						(while (< (setq i (inc i)) nc)
							(bind '(p at) (sqlite-varint data (+ base (get-ushort-be data (+ ptrs (* i 2))))))
							(bind '(rowid at) (sqlite-varint data at))
							(push out (list rowid (sqlite-payload data ps u at p :t)))))
					(+sqlite_table_interior
						(defq i nc ptrs (+ h +sqlite_interior_head))
						(push stack (get-uint-be data (+ h 8)))
						(while (>= (setq i (dec i)) 0)
							(push stack (get-uint-be data (+ base (get-ushort-be data (+ ptrs (* i 2))))))))
					(+sqlite_index_leaf
						(defq i -1 ptrs (+ h +sqlite_leaf_head))
						(while (< (setq i (inc i)) nc)
							(bind '(p at) (sqlite-varint data (+ base (get-ushort-be data (+ ptrs (* i 2))))))
							(push out (sqlite-payload data ps u at p :nil))))
					(+sqlite_index_interior
						(defq i nc ptrs (+ h +sqlite_interior_head))
						(push stack (get-uint-be data (+ h 8)))
						(while (>= (setq i (dec i)) 0)
							(defq at (+ base (get-ushort-be data (+ ptrs (* i 2)))))
							(bind '(p pat) (sqlite-varint data (+ at 4)))
							(push stack (sqlite-payload data ps u pat p :nil) (get-uint-be data at))))
					(:t (throw "SQLite page of no b-tree type !" (list item pt)))))))
	out)

;;;;;;;;;;;;;;;;;;
; building a tree
;;;;;;;;;;;;;;;;;;

;pages is a list of the file's pages, each a str of the page size, the first
;kept for page 1 till the end. A page is pushed as it is made, its number its
;place in the list and one. A tree built with one, the schema's, has its root
;on page 1, with the room of the file's header less.

(defun sqlite-zeros (n)
	; (sqlite-zeros n) -> str
	(if (> n 0) (pad "" n "\x00") ""))

(defun sqlite-cell-size (u p table)
	; (sqlite-cell-size usable payload table) -> bytes
	;the room a payload of p bytes takes in its cell: its length varint, what
	;stays, and the first overflow page's number if it goes on
	(defq l (sqlite-local u p table))
	(+ (sqlite-varint-size p) l (if (< l p) 4 0)))

(defun sqlite-overflow (pages ps u payload l)
	; (sqlite-overflow pages page_size usable payload local) -> page
	;the payload past l bytes pushed as a chain of overflow pages, the number
	;of the first given back
	(defq head_page (inc (length pages)) n (- u 4) at l e (length payload))
	(while (< at e)
		(defq part (slice payload at (setq at (min e (+ at n)))))
		(push pages (cat (char-be (if (< at e) (+ (length pages) 2) 0) 4)
			part (sqlite-zeros (- ps 4 (length part))))))
	head_page)

(defun sqlite-payload-str (pages ps u payload table &optional mid)
	; (sqlite-payload-str pages page_size usable payload table [mid]) -> str
	;a payload as a cell has it: its length, mid, a table leaf's rowid, what
	;stays, and the first page of its overflow, which is pushed
	(defq p (length payload) l (sqlite-local u p table))
	(setd mid "")
	(if (= l p) (cat (sqlite-varint-str p) mid payload)
		(cat (sqlite-varint-str p) mid (slice payload 0 l)
			(char-be (sqlite-overflow pages ps u payload l) 4))))

(defun sqlite-page-str (ps u pt cells right one)
	; (sqlite-page-str page_size usable type cells right one) -> str
	;a b-tree page of the cells, in key order, the first at the end of the
	;usable room; right the right-most child of an interior page, one page 1
	(defq at u ptrs (list) bodies (list))
	(each (lambda (c)
			(if (< (length c) +sqlite_min_cell)
				(setq c (cat c (sqlite-zeros (- +sqlite_min_cell (length c))))))
			(push ptrs (char-be (setq at (- at (length c))) 2))
			(push bodies c))
		cells)
	(defq head (apply (const cat) (cat
			(list (if one (sqlite-zeros +sqlite_header_size) "")
				(char pt) (char-be 0 2) (char-be (length cells) 2)
				(char-be (if (= at 65536) 0 at) 2) (char 0)
				(if right (char-be right 4) ""))
			ptrs)))
	(apply (const cat) (cat (list head (sqlite-zeros (- at (length head))))
		(reverse bodies) (list (sqlite-zeros (- ps u))))))

(defun sqlite-push-page (pages page one)
	; (sqlite-push-page pages page one) -> page number
	(cond
		(one (elem-set pages 0 page) 1)
		((push pages page) (length pages))))

(defun sqlite-groups (sizes cap)
	; (sqlite-groups sizes cap) -> (end ...)
	;the sizes cut into runs that each fit cap, the end of each run
	(defq ends (list) used 0)
	(each (lambda (n)
			(when (and (> used 0) (> (+ used n) cap))
				(push ends (!))
				(setq used 0))
			(setq used (+ used n)))
		sizes)
	(push ends (length sizes)))

(defun sqlite-table-level (pages ps u level one)
	; (sqlite-table-level pages page_size usable ((page key) ...) one) -> root | level
	;the interior pages over children, each child but a page's last a cell of
	;it and the largest rowid under it, the last its right-most: the root if
	;they fit one page, else the level of them
	(defq cells (map! (lambda ((page key)) (cat (char-be page 4) (sqlite-varint-str key)))
			(list level) 0 -2)
		sizes (map (# (+ 2 (max +sqlite_min_cell (length %0)))) cells)
		all (reduce (const +) sizes 0) cap (- u +sqlite_interior_head)
		root_cap (if one (- cap +sqlite_header_size) cap))
	(if (<= all root_cap)
		(sqlite-push-page pages (sqlite-page-str ps u +sqlite_table_interior cells
			(first (last level)) one) one)
		;a run of children a page, the last of a run its right-most, so no
		;run is of one child alone
		(defq start 0 ends (sqlite-groups (cat sizes '(0)) (if (<= all cap) root_cap cap)))
		(and (> (length ends) 1) (= (- (elem-get ends -2) (elem-get ends -3)) 1)
			(elem-set ends -3 (dec (elem-get ends -3))))
		(map (lambda (e)
				(defq group (slice level start e) cs (slice cells start (dec e)))
				(setq start e)
				(if (empty? cs) (throw "SQLite interior page of no cells !" e))
				(list (sqlite-push-page pages (sqlite-page-str ps u +sqlite_table_interior cs
						(first (last group)) :nil) :nil)
					(second (last group))))
			ends)))

(defun sqlite-build-table (pages ps u entries one)
	; (sqlite-build-table pages page_size usable ((rowid payload) ...) one) -> root
	;a table b-tree of the entries, in rowid order, its pages pushed
	(defq cells (map (lambda ((rowid payload))
				(sqlite-payload-str pages ps u payload :t (sqlite-varint-str rowid)))
			entries)
		sizes (map (# (+ 2 (max +sqlite_min_cell (length %0)))) cells)
		all (reduce (const +) sizes 0) cap (- u +sqlite_leaf_head)
		root_cap (if one (- cap +sqlite_header_size) cap))
	(if (<= all root_cap)
		(sqlite-push-page pages (sqlite-page-str ps u +sqlite_table_leaf cells :nil one) one)
		(defq start 0 level (map (lambda (e)
					(list (sqlite-push-page pages (sqlite-page-str ps u +sqlite_table_leaf
							(slice cells start e) :nil :nil) :nil)
						(first (elem-get entries (dec (setq start e))))))
				(sqlite-groups sizes (if (<= all cap) root_cap cap))))
		(while (list?? level) (setq level (sqlite-table-level pages ps u level one)))
		level))

(defun sqlite-index-runs (pages ps u items sizes cap children)
	; (sqlite-index-runs pages page_size usable items sizes cap children) -> (pages seps)
	;one level of an index: the items cut into pages, each page's next item
	;going up as the entry between it and the next. With no children they are
	;leaves; else a page's cells are each a child and the item after it, its
	;right-most child the one after its last
	(defq out (list) seps (list) i 0 n (length items) leaf (empty? children)
		pt (if leaf +sqlite_index_leaf +sqlite_index_interior))
	(while (if leaf (< i n) (<= i n))
		(defq k i used 0)
		(while (and (< k n) (<= (+ used (elem-get sizes k)) cap))
			(setq used (+ used (elem-get sizes k)) k (inc k)))
		;the last item never goes up alone, with nothing after it
		(if (= k (dec n)) (setq k (dec k)))
		(if (<= k i) (throw "SQLite index entry too big for a page !" i))
		(push out (sqlite-push-page pages (sqlite-page-str ps u pt
				(if leaf
					(map! (# (sqlite-payload-str pages ps u %0 :nil)) (list items) i k)
					(map! (lambda (c s) (cat (char-be c 4) (sqlite-payload-str pages ps u s :nil)))
						(list children items) i k))
				(if leaf :nil (elem-get children k)) :nil) :nil))
		(if (< k n) (push seps (elem-get items k)))
		(setq i (inc k)))
	(list out seps))

(defun sqlite-build-index (pages ps u entries one)
	; (sqlite-build-index pages page_size usable (payload ...) one) -> root
	;an index b-tree of the payloads, in key order, its pages pushed
	(defq sizes (map (# (+ 2 (max +sqlite_min_cell (sqlite-cell-size u (length %0) :nil)))) entries)
		all (reduce (const +) sizes 0) cap (- u +sqlite_leaf_head)
		root_cap (if one (- cap +sqlite_header_size) cap))
	(if (<= all root_cap)
		(sqlite-push-page pages (sqlite-page-str ps u +sqlite_index_leaf
			(map (# (sqlite-payload-str pages ps u %0 :nil)) entries) :nil one) one)
		(bind '(children seps) (sqlite-index-runs pages ps u entries sizes
			(if (<= all cap) root_cap cap) (list)))
		(until (num? children)
			(defq sizes (map (# (+ 6 (max +sqlite_min_cell (sqlite-cell-size u (length %0) :nil)))) seps)
				all (reduce (const +) sizes 0) cap (- u +sqlite_interior_head)
				root_cap (if one (- cap +sqlite_header_size) cap))
			(if (<= all root_cap)
				(setq children (sqlite-push-page pages (sqlite-page-str ps u +sqlite_index_interior
					(map! (lambda (c s) (cat (char-be c 4) (sqlite-payload-str pages ps u s :nil)))
						(list children seps) 0 (length seps))
					(last children) one) one))
				(bind '(children seps) (sqlite-index-runs pages ps u seps sizes
					(if (<= all cap) root_cap cap) children))))
		children))

;;;;;;;;;;;;;;;;;
; the file header
;;;;;;;;;;;;;;;;;

(defun sqlite-header (data)
	; (sqlite-header data) -> (page_size reserved pages counter cookie format encoding vacuum)
	;the fields of the file's header a reader needs, refusing what this
	;library does not read
	(unless (and (>= (length data) +sqlite_header_size)
			(eql (slice data 0 16) +sqlite_magic))
		(throw "SQLite file has no magic !" (slice data 0 (min 16 (length data)))))
	(defq ps (get-ushort-be data 16) ps (if (= ps 1) 65536 ps)
		reserved (get-ubyte data 20) counter (get-uint-be data 24)
		pages (get-uint-be data 28) format (get-uint-be data 44) encoding (get-uint-be data 56))
	(unless (and (>= ps 512) (= (logand ps (dec ps)) 0) (<= ps 65536))
		(throw "SQLite page size not a power of two !" ps))
	(when (> (get-ubyte data 19) 2) (throw "SQLite read version too new !" (get-ubyte data 19)))
	(unless (<= 1 format 4) (throw "SQLite schema format not known !" format))
	(unless (<= encoding 1) (throw "SQLite text not UTF-8 !" encoding))
	;the size held is good only if written by a version that kept it
	(if (or (= pages 0) (/= counter (get-uint-be data 92)))
		(setq pages (/ (length data) ps)))
	(list ps reserved pages counter (get-uint-be data 40) format encoding (get-uint-be data 52)))

(defun sqlite-header-str (old ps reserved pages counter cookie)
	; (sqlite-header-str old page_size reserved pages counter cookie) -> str
	;a header for a file of rollback journal mode, the fields this library
	;does not change kept from old, the header it was read from, if any
	(defq keep (if old (slice old 48 92) (cat (sqlite-zeros 8) (char-be 1 4) (sqlite-zeros 32))))
	(cat +sqlite_magic (char-be (if (= ps 65536) 1 ps) 2) (char 1) (char 1)
		(char reserved) (char 64) (char 32) (char 32)
		(char-be counter 4) (char-be pages 4) (char-be 0 4) (char-be 0 4)
		(char-be cookie 4) (char-be 4 4) keep (char-be counter 4)
		(if old (slice old 96 100) (char-be 3054000 4))))

(export-symbols '(sqlite-varint sqlite-varint-size sqlite-varint-str
	sqlite-bytes-str sqlite-double-bits sqlite-bits-double
	sqlite-compare sqlite-compare-list sqlite-sort-key sqlite-record sqlite-record-str
	sqlite-local sqlite-tree sqlite-build-table sqlite-build-index
	sqlite-zeros sqlite-header sqlite-header-str))
(env-pop)
