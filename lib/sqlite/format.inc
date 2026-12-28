;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; SQLite file format
;
; A database is pages of one size, a power of two from 512 to 65536, the
; first holding the file's 100 byte header before its own b-tree page. Every
; number of the format is big-endian and most sit at odd places, so they are
; read by (code-be), a native that takes them anywhere and refuses a read
; past the end of what it is given. Varints carry rowids, lengths and serial
; types: 1 to 9 bytes, 7 bits each high first, the top bit saying more
; follows, the ninth a whole 8 bits.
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

(import "././consts/numbers.inc")
(import "./consts.inc")

;module
(env-push)

;a record's values from its bytes and back, a key whose bytes sort as the
;values do, the cells of a level of a tree when none overflows, and the
;cells of a leaf page read, natives of lib/sqlite/lisp.vp
(ffi (path-to-absolute "./sqlite_record") sqlite-record)
; (sqlite-record str) -> (value ...)
(ffi (path-to-absolute "./sqlite_record_str") sqlite-record-str)
; (sqlite-record-str (value ...)) -> str
(ffi (path-to-absolute "./sqlite_sort_key") sqlite-sort-key)
; (sqlite-sort-key values [descs]) -> str
(ffi (path-to-absolute "./sqlite_cells") sqlite-cells)
; (sqlite-cells usable entries table) -> :nil | (cells sizes)
(ffi (path-to-absolute "./sqlite_leaf") sqlite-leaf)
; (sqlite-leaf out data page_size usable page) -> :nil | out

(defq +sqlite_whole (n2d 9200000000000000000) +sqlite_hair (/ (n2d 1) (n2d 1000000000000000)))

(defq +sqlite_magic (cat "SQLite format 3" (char 0)))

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

;;;;;;;;;
; records
;;;;;;;;;

(defun sqlite-local (u p table)
	; (sqlite-local usable payload table) -> bytes on the page
	;how much of a payload of p bytes stays in its cell, the rest going to
	;overflow pages: a table leaf keeps up to u - +sqlite_table_less, an index cell less
	(defq x (if table (- u +sqlite_table_less)
		(- (/ (* (- u +sqlite_index_less) +sqlite_most_share) +sqlite_shares) +sqlite_index_cell)))
	(if (<= p x) p
		(defq m (- (/ (* (- u +sqlite_index_less) +sqlite_least_share) +sqlite_shares) +sqlite_index_cell) k (+ m (% (- p m) (- u 4))))
		(if (<= k x) k m)))

(defun sqlite-payload (data ps u at p table)
	; (sqlite-payload data page_size usable idx payload table) -> str
	;the payload of p bytes whose cell has it from idx, its overflow chain
	;followed
	(defq l (sqlite-local u p table))
	(if (= l p) (slice data at (+ at p))
		(defq parts (list (slice data at (+ at l))) left (- p l)
			next (code-be data 4 (+ at l)) pages (/ (length data) ps))
		(while (> left 0)
			(unless (<= 1 next pages) (throw "SQLite overflow page out of the file !" next))
			(defq base (* (dec next) ps) n (min left (- u 4)))
			(push parts (slice data (+ base 4) (+ base 4 n)))
			(setq left (- left n) next (code-be data 4 base)))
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
					pt (get-ubyte data h) nc (code-be data 2 (+ h +sqlite_btree_cells)))
				(case pt
					(+sqlite_table_leaf
						;native, but of a page with a payload overflowing
						(unless (sqlite-leaf out data ps u item)
							(defq i -1 ptrs (+ h +sqlite_leaf_head))
							(while (< (setq i (inc i)) nc)
								(bind '(p at) (sqlite-varint data (+ base (code-be data 2 (+ ptrs (* i 2))))))
								(bind '(rowid at) (sqlite-varint data at))
								(push out (list rowid (sqlite-payload data ps u at p :t))))))
					(+sqlite_table_interior
						(defq i nc ptrs (+ h +sqlite_interior_head))
						(push stack (code-be data 4 (+ h +sqlite_btree_right)))
						(while (>= (setq i (dec i)) 0)
							(push stack (code-be data 4 (+ base (code-be data 2 (+ ptrs (* i 2))))))))
					(+sqlite_index_leaf
						(unless (sqlite-leaf out data ps u item)
							(defq i -1 ptrs (+ h +sqlite_leaf_head))
							(while (< (setq i (inc i)) nc)
								(bind '(p at) (sqlite-varint data (+ base (code-be data 2 (+ ptrs (* i 2))))))
								(push out (sqlite-payload data ps u at p :nil)))))
					(+sqlite_index_interior
						(defq i nc ptrs (+ h +sqlite_interior_head))
						(push stack (code-be data 4 (+ h +sqlite_btree_right)))
						(while (>= (setq i (dec i)) 0)
							(defq at (+ base (code-be data 2 (+ ptrs (* i 2)))))
							(bind '(p pat) (sqlite-varint data (+ at 4)))
							(push stack (sqlite-payload data ps u pat p :nil) (code-be data 4 at))))
					(:t (throw "SQLite page of no b-tree type !" (list item pt)))))))
	out)

;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the pages a file has given
;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun sqlite-chain (data ps u at p table pages)
	; (sqlite-chain data page_size usable idx payload table pages) -> pages
	;the overflow pages of a cell whose payload of p bytes is from idx,
	;pushed on pages, none if it all stays in the cell
	(defq l (sqlite-local u p table) left (- p l) n (/ (length data) ps))
	(when (> left 0)
		(defq next (code-be data 4 (+ at l)))
		(while (> left 0)
			(unless (<= 1 next n) (throw "SQLite overflow page out of the file !" next))
			(push pages next)
			(setq left (- left (- u 4)) next (code-be data 4 (* (dec next) ps)))))
	pages)

(defun sqlite-tree-pages (data ps u root)
	; (sqlite-tree-pages data page_size usable root) -> (page ...)
	;every page of the b-tree from page root: its interior pages and leaves,
	;and each overflow page of its cells, in no order
	(defq stack (list root) out (list) n (/ (length data) ps))
	(while (defq item (pop stack))
		(if (> (length out) n) (throw "SQLite b-tree has a loop !" root))
		(unless (<= 1 item n) (throw "SQLite page out of the file !" item))
		(push out item)
		(defq base (* (dec item) ps) h (if (= item 1) (+ base +sqlite_header_size) base)
			pt (get-ubyte data h) nc (code-be data 2 (+ h +sqlite_btree_cells)) i -1)
		(case pt
			(+sqlite_table_leaf
				(defq ptrs (+ h +sqlite_leaf_head))
				(while (< (setq i (inc i)) nc)
					(bind '(p at) (sqlite-varint data (+ base (code-be data 2 (+ ptrs (* i 2))))))
					(bind '(& at) (sqlite-varint data at))
					(sqlite-chain data ps u at p :t out)))
			(+sqlite_table_interior
				(defq ptrs (+ h +sqlite_interior_head))
				(push stack (code-be data 4 (+ h +sqlite_btree_right)))
				(while (< (setq i (inc i)) nc)
					(push stack (code-be data 4 (+ base (code-be data 2 (+ ptrs (* i 2))))))))
			(+sqlite_index_leaf
				(defq ptrs (+ h +sqlite_leaf_head))
				(while (< (setq i (inc i)) nc)
					(bind '(p at) (sqlite-varint data (+ base (code-be data 2 (+ ptrs (* i 2))))))
					(sqlite-chain data ps u at p :nil out)))
			(+sqlite_index_interior
				(defq ptrs (+ h +sqlite_interior_head))
				(push stack (code-be data 4 (+ h +sqlite_btree_right)))
				(while (< (setq i (inc i)) nc)
					(defq at (+ base (code-be data 2 (+ ptrs (* i 2)))))
					(push stack (code-be data 4 at))
					(bind '(p pat) (sqlite-varint data (+ at 4)))
					(sqlite-chain data ps u pat p :nil out)))
			(:t (throw "SQLite page of no b-tree type !" (list item pt)))))
	out)

(defun sqlite-cell-chains (data ps u page out)
	; (sqlite-cell-chains data page_size usable page out) -> out
	;the overflow pages of each cell of a page, in the order of its cells,
	;pushed on out
	(defq base (* (dec page) ps) h (if (= page 1) (+ base +sqlite_header_size) base)
		pt (get-ubyte data h) nc (code-be data 2 (+ h +sqlite_btree_cells)) i -1
		ptrs (+ h (if (find pt (list +sqlite_table_leaf +sqlite_index_leaf)) +sqlite_leaf_head +sqlite_interior_head)))
	(while (< (setq i (inc i)) nc)
		(defq at (+ base (code-be data 2 (+ ptrs (* i 2)))))
		(case pt
			(+sqlite_table_leaf
				(bind '(p at) (sqlite-varint data at))
				(bind '(& at) (sqlite-varint data at))
				(sqlite-chain data ps u at p :t out))
			(+sqlite_index_leaf
				(bind '(p at) (sqlite-varint data at))
				(sqlite-chain data ps u at p :nil out))
			(+sqlite_index_interior
				(bind '(p at) (sqlite-varint data (+ at 4)))
				(sqlite-chain data ps u at p :nil out))))
	out)

(defun sqlite-tree-order (data ps u root)
	; (sqlite-tree-order data page_size usable root) -> (page ...)
	;the pages of a b-tree in the order its builder takes them: of a table
	;every overflow page of its leaves' cells, then its leaves, then each
	;level above, the root last; of an index each level from its leaves up,
	;each page after the overflow pages of its cells. A tree made again of
	;much the same, given its pages in this order, has them as it had
	(defq levels (list) level (list root))
	(while (nempty? level)
		(push levels level)
		(defq below (list))
		(each (lambda (page)
				(defq base (* (dec page) ps) h (if (= page 1) (+ base +sqlite_header_size) base)
					pt (get-ubyte data h) nc (code-be data 2 (+ h +sqlite_btree_cells)) i -1)
				(when (find pt (list +sqlite_table_interior +sqlite_index_interior))
					(while (< (setq i (inc i)) nc)
						(push below (code-be data 4 (+ base (code-be data 2 (+ h +sqlite_interior_head (* i 2)))))))
					(push below (code-be data 4 (+ h +sqlite_btree_right)))))
			level)
		(setq level below))
	(defq out (list) root_at (* (dec root) ps)
		table (find (get-ubyte data (if (= root 1) +sqlite_header_size root_at))
			(list +sqlite_table_leaf +sqlite_table_interior)))
	(cond
		(table
			(each (# (sqlite-cell-chains data ps u %0 out)) (last levels))
			(reach (lambda (level) (each (# (push out %0)) level)) levels))
		(:t (reach (lambda (level)
					(each (lambda (page) (sqlite-cell-chains data ps u page out) (push out page)) level))
				levels)))
	out)

(defun sqlite-free-pages (data ps)
	; (sqlite-free-pages data page_size) -> (page ...)
	;the pages of the file's freelist, its trunk pages and the leaves each
	;lists, from the trunk the header names
	(defq out (list) trunk (code-be data 4 +sqlite_header_trunk) n (/ (length data) ps))
	(while (/= trunk 0)
		(unless (<= 1 trunk n) (throw "SQLite freelist page out of the file !" trunk))
		(if (> (length out) n) (throw "SQLite freelist has a loop !" trunk))
		(defq base (* (dec trunk) ps) i -1 leaves (code-be data 4 (+ base +sqlite_trunk_count)))
		(push out trunk)
		(while (< (setq i (inc i)) leaves)
			(push out (code-be data 4 (+ base +sqlite_trunk_leaves (* i 4)))))
		(setq trunk (code-be data 4 (+ base +sqlite_trunk_next))))
	out)

;;;;;;;;;;;;;;;;;;
; building a tree
;;;;;;;;;;;;;;;;;;

;pages is a list of the file's pages, each a str of the page size, the first
;kept for page 1 till the end. A page is pushed as it is made, its number its
;place in the list and one. A tree built with one, the schema's, has its root
;on page 1, with the room of the file's header less.
;
;Or pages is a pager, (sqlite-pager), for a commit in place: each page made
;is given a number of the free ones, the lowest first, then from the end of
;the file on, and kept with it as (page str) in :made

(defun sqlite-zeros (n)
	; (sqlite-zeros n) -> str
	(if (> n 0) (pad "" n "\x00") ""))

(defun sqlite-pager (free next)
	; (sqlite-pager free next) -> pager
	;pages given out of free, lowest first, then next and on
	(def (defq pager (env 1)) :free (sort free (# (- %1 %0))) :next next :made (list))
	pager)

(defun sqlite-pager-own (pager pages)
	; (sqlite-pager-own pager pages)
	;the pages a tree had given out first, in the order given, its builder's
	;(sqlite-tree-order), so a tree made again of much the same lands on the
	;pages it had, their bytes the same
	(defq free (get :free pager))
	(def pager :free (cat (filter (# (not (find %0 pages))) free)
		(reverse (filter (# (find %0 free)) pages)))))

(defun sqlite-page-number (pager)
	; (sqlite-page-number pager) -> page
	;the next page a pager gives out
	(unless (defq page (pop (get :free pager)))
		(def pager :next (inc (setq page (get :next pager)))))
	page)

(defun sqlite-cell-size (u p table)
	; (sqlite-cell-size usable payload table) -> bytes
	;the room a payload of p bytes takes in its cell: its length varint, what
	;stays, and the first overflow page's number if it goes on
	(defq l (sqlite-local u p table))
	(+ (sqlite-varint-size p) l (if (< l p) 4 0)))

(defun sqlite-overflow (pages ps u payload l)
	; (sqlite-overflow pages page_size usable payload local) -> page
	;the payload past l bytes pushed as a chain of overflow pages, the number
	;of the first given back. Of a pager, the numbers of the chain are taken
	;first, as each page names the next
	(defq n (- u 4) at l e (length payload))
	(cond
		((not (env? pages))
			(defq head_page (inc (length pages)))
			(while (< at e)
				(defq part (slice payload at (setq at (min e (+ at n)))))
				(push pages (cat (char-be (if (< at e) (+ (length pages) 2) 0) 4)
					part (sqlite-zeros (- ps 4 (length part))))))
			head_page)
		(:t (defq nums (list))
			(times (/ (+ (- e l) n -1) n) (push nums (sqlite-page-number pages)))
			(each (lambda (num)
					(defq part (slice payload at (setq at (min e (+ at n)))))
					(push (get :made pages) (list num (cat (char-be (if (< at e) (elem-get nums (inc (!))) 0) 4)
						part (sqlite-zeros (- ps 4 (length part)))))))
				nums)
			(first nums))))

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
				(char-be (if (= at +sqlite_page_most) 0 at) 2) (char 0)
				(if right (char-be right 4) ""))
			ptrs)))
	(apply (const cat) (cat (list head (sqlite-zeros (- at (length head))))
		(reverse bodies) (list (sqlite-zeros (- ps u))))))

(defun sqlite-push-page (pages page one)
	; (sqlite-push-page pages page one) -> page number
	(cond
		((env? pages)
			(push (get :made pages) (list (defq num (if one 1 (sqlite-page-number pages))) page))
			num)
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
		(and (> (length ends) 1) (= (- (last ends) (elem-get ends -3)) 1)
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
	(defq made (sqlite-cells u entries :t)
		cells (if made (first made)
			(map (lambda ((rowid payload))
				(sqlite-payload-str pages ps u payload :t (sqlite-varint-str rowid)))
			entries))
		sizes (if made (second made) (map (# (+ 2 (max +sqlite_min_cell (length %0)))) cells))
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

(defun sqlite-index-runs (pages ps u items sizes cap children &optional cells)
	; (sqlite-index-runs pages page_size usable items sizes cap children [cells]) -> (pages seps)
	;one level of an index: the items cut into pages, each page's next item
	;going up as the entry between it and the next. With no children they are
	;leaves, of cells if they are made; else a page's cells are each a child
	;and the item after it, its right-most child the one after its last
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
				(cond
					(cells (slice cells i k))
					(leaf (map! (# (sqlite-payload-str pages ps u %0 :nil)) (list items) i k))
					(:t (map! (lambda (c s) (cat (char-be c 4) (sqlite-payload-str pages ps u s :nil)))
						(list children items) i k)))
				(if leaf :nil (elem-get children k)) :nil) :nil))
		(if (< k n) (push seps (elem-get items k)))
		(setq i (inc k)))
	(list out seps))

(defun sqlite-build-index (pages ps u entries one)
	; (sqlite-build-index pages page_size usable (payload ...) one) -> root
	;an index b-tree of the payloads, in key order, its pages pushed
	(defq made (sqlite-cells u entries :nil)
		sizes (if made (second made)
			(map (# (+ 2 (max +sqlite_min_cell (sqlite-cell-size u (length %0) :nil)))) entries))
		all (reduce (const +) sizes 0) cap (- u +sqlite_leaf_head)
		root_cap (if one (- cap +sqlite_header_size) cap))
	(if (<= all root_cap)
		(sqlite-push-page pages (sqlite-page-str ps u +sqlite_index_leaf
			(if made (first made) (map (# (sqlite-payload-str pages ps u %0 :nil)) entries)) :nil one) one)
		(bind '(children seps) (sqlite-index-runs pages ps u entries sizes
			(if (<= all cap) root_cap cap) (list) (if made (first made))))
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
			(eql (slice data 0 +sqlite_header_page_size) +sqlite_magic))
		(throw "SQLite file has no magic !" (slice data 0 (min +sqlite_header_page_size (length data)))))
	(defq ps (code-be data 2 +sqlite_header_page_size) ps (if (= ps 1) +sqlite_page_most ps)
		reserved (get-ubyte data +sqlite_header_reserved) counter (code-be data 4 +sqlite_header_changes)
		pages (code-be data 4 +sqlite_header_pages) format (code-be data 4 +sqlite_header_format)
		encoding (code-be data 4 +sqlite_header_encoding))
	(unless (and (>= ps +sqlite_page_least) (= (logand ps (dec ps)) 0) (<= ps +sqlite_page_most))
		(throw "SQLite page size not a power of two !" ps))
	(when (> (get-ubyte data +sqlite_header_read_mode) +sqlite_mode_wal)
		(throw "SQLite read version too new !" (get-ubyte data +sqlite_header_read_mode)))
	(unless (<= 1 format +sqlite_newest_format) (throw "SQLite schema format not known !" format))
	(unless (<= encoding +sqlite_utf8) (throw "SQLite text not UTF-8 !" encoding))
	;the size held is good only if written by a version that kept it
	(if (or (= pages 0) (/= counter (code-be data 4 +sqlite_header_valid_for)))
		(setq pages (/ (length data) ps)))
	(list ps reserved pages counter (code-be data 4 +sqlite_header_cookie) format encoding
		(code-be data 4 +sqlite_header_vacuum)))

(defun sqlite-header-str (old ps reserved pages counter cookie &optional trunk free)
	; (sqlite-header-str old page_size reserved pages counter cookie [trunk free]) -> str
	;a header for a file of rollback journal mode, the fields this library
	;does not change kept from old, the header it was read from, if any; its
	;freelist the trunk page and how many pages are free, none if not given
	(defq keep (if old (slice old +sqlite_header_cache_size +sqlite_header_valid_for)
		(cat (sqlite-zeros (const (- +sqlite_header_encoding +sqlite_header_cache_size))) (char-be +sqlite_utf8 4)
			(sqlite-zeros (const (- +sqlite_header_valid_for +sqlite_header_user_version))))))
	(cat +sqlite_magic (char-be (if (= ps +sqlite_page_most) 1 ps) 2)
		(char +sqlite_mode_rollback) (char +sqlite_mode_rollback)
		(char reserved) (char +sqlite_most_share) (char +sqlite_least_share) (char +sqlite_least_share)
		(char-be counter 4) (char-be pages 4) (char-be (ifn trunk 0) 4) (char-be (ifn free 0) 4)
		(char-be cookie 4) (char-be +sqlite_newest_format 4) keep (char-be counter 4)
		(if old (slice old +sqlite_header_library +sqlite_header_size) (char-be +sqlite_library 4))))

(export-symbols '(sqlite-varint sqlite-varint-size sqlite-varint-str
	sqlite-bytes-str
	sqlite-compare sqlite-compare-list sqlite-sort-key sqlite-record sqlite-record-str sqlite-cells sqlite-leaf
	sqlite-local sqlite-tree sqlite-tree-pages sqlite-tree-order sqlite-free-pages sqlite-pager sqlite-pager-own sqlite-build-table sqlite-build-index
	sqlite-zeros sqlite-header sqlite-header-str))
(env-pop)
