;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; a store, what one Storage service keeps
;
; An object store on an exFAT volume, lib/fs/exfat.inc, a file of the host
; that is the image of a disk, or the disk. It is what one member of a
; Storage system holds, and all that there is when there is the one.
;
; A block is some bytes, kept under the SHA-256 of them. So a block never
; changes, two that are the same are one, and one that has gone wrong does
; not match its name and is known for it.
;
; An object is the list of its blocks, a manifest, which is a block too.
; The manifest of a big one, of more than +store_manifest_names blocks, is
; a tree of blocks of no more than that many names each, so that it is no
; bigger than any other block, (store-manifest-make). A path is a name
; for one object, for now: the path map is the one part of
; a store that changes, and the one part members will ever have to agree
; on. An entry of it is
;
;	(path hash size vv writer seen deleted copies)
;
; hash is the name of the manifest. vv says how many times each member has
; written the path, as far as the writer of this entry knew: one entry
; comes after another if it has as many or more of every member's, and two
; that each have more of some member's were written apart, neither knowing
; of the other. writer is the member that made it, and seen the members
; that are known to have it, this one among them. One that is deleted
; stays, with no object, so that a member who was away does not bring the
; object back. copies is how many members are to keep the blocks of the
; object, 0 for as many as the store says, (store-copies).
;
; There is one way to write: a path is set to an object provided it is
; now what the writer says it is, (store-commit).
;
; On the volume:
;
;	store		what it is: the store's id, the member's, the block size
;	members		the members, a line each
;	retired		those that were members and are no more
;	pins		the paths this member holds all of, a line each
;	pinned		what every member holds all of, as far as is known here
;	paths		the path map, a line an entry
;	journal		the paths set since the map was last written, see below
;	held		the blocks kept, each folder and the names in it, as the
;			store was closed: it is opened with this, not by reading
;			every folder, and the file goes as soon as a block is put
;			or let go of, so it is never other than what is kept
;	blocks/wN/name	a block, its name in hex, in the folder blocks were
;			put in as it was, so many to a folder: a run of blocks
;			put is a write of one directory, not one each, and a
;			flash stick is slow at the many
;	blocks/xx/y	a block, its name in hex, xx the first two of it: of a
;			store of before there were wN, read still
;
; Nothing here calls itself, and nothing here knows of mail or of another
; member: service/storage/ is that.
;
; A task gives way to the others of its node only when it says so, and a
; store does a great deal between one mail and the next: every block that is
; put, had or looked over, and every entry that is met, gives way first,
; (task-breathe). Without it a store at work held its node for seconds, and
; whatever else was on the node was late.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./exfat.inc")
(import "././crypto/sha256.inc")

;module
(env-push)

(defq +store_magic "CHRYSA_STORE 1" +store_object_magic "CHRYSA_OBJECT 1" +store_tree_magic "CHRYSA_TREE 1"
	;how many names a block of a manifest has at most, 65 bytes each, so
	;it is no bigger than a block of the object
	+store_manifest_names 1000
	;how many are in a bucket of a map of a store, of its blocks or paths
	+store_per_bucket 32
	;of the blocks kept, how many to a bucket as it is opened, and the
	;most there are ever to be, (store-open)
	+store_held_per 16 +store_held_most 128
	;the first line of the file of the blocks kept, (store-held-save)
	+store_held_magic "CHRYSA_HELD 1"
	+store_block_size 65536 +store_copies 3 +store_lf "\n"
	;how many blocks are put in a folder before the next is begun: the
	;directory of so many is a cluster of a volume
	+store_folder_blocks 256
	;how long the journal of the path map is at most, it is no more than
	;a 64th of the volume. 0 and there is none, and every change of a
	;path writes the whole map as it did
	+store_journal_size 1048576
	;the path map is written in files of so many bytes at most, a step
	;at a time, (store-save-step): one is a moment's writing, a flash
	;stick too
	+store_part_bytes 131072)

(enums +store_entry 0
	(enum path hash bytes vv writer seen deleted copies))

;what a member is to keep, kept as what it was worked out of changes:
;of who, all it is to keep, the blocks that are others' with who they
;are, the manifests it has not got with the paths that are them, what
;it wants, what is others', and who as a list
(enums +plan 0
	(enum key wanted others unknown missing extras among))

;a walk of paths into plans, a block at a time, that can stop and go
;on: the paths, how far through them, the blocks of the object at hand,
;how far through those, and if they are all to be kept and how many
;copies there are to be
(enums +walk 0
	(enum paths at blocks next keep copies))

;a sweep that can stop and go on: the paths, how far through them, the
;blocks of the object at hand, how far through those, the blocks objects
;are made of, those put since it began, the bucket of the blocks kept it
;is at, -1 till the paths are done, how many buckets there were then,
;and how many it has let go of
(enums +sweep 0
	(enum paths at blocks next live spared bucket buckets gone))

;a check that can stop and go on: the folders of blocks, how far through
;them, the files of the folder at hand and the start of their names, how
;far through those, if it mends, and the blocks found wrong
(enums +check 0
	(enum folders at files prefix next mend bad))

;a save of the path map that can stop and go on: what it is at, :paths,
;:gone, :write, :clean; which save it is; the bucket of the gone it is
;at, and how many there are; the lines of the file being made, and how
;many bytes; how many files of the map it has written; the digest of the
;map as it began; the moment of the map it writes; the gone to write, if
;they are all of them, and how far through those since; the files of the
;gone; the files to remove once it is written
;a walk of the path map as it was at a moment, a bucket at a time: the
;bucket it is at, how many there are, and the entries that changed since
;in buckets it has not come to, by bucket, a pmap of each name as it was,
;:none if it was not there. (store-map-insert) gives it them, and the map
;is not made bigger while one is under way
(enums +moment 0
	(enum bucket buckets before))

(enums +save 0
	(enum phase gen bucket buckets lines bytes parts sum moment gone all gone_lo gone_hi clean gone_at paths))

;a snapshot, a restore of one or its drop that can stop and go on: which,
;the name, where its paths are, of which paths, the moment of the map it
;walks, how many it set, of a restore how many paths there are that the
;snapshot has not, and if the snapshot was found
(enums +snap 0
	(enum kind name at prefix moment count newer found))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the counts of who has written a path
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun store-vv-bump (vv member)
	; (store-vv-bump vv member) -> vv
	;one more write by a member. A vv is ((member count) ...), in the
	;order of the members' ids, so two that say the same are the same
	(defq out (list) done :nil)
	(each (lambda ((who count))
			(cond
				((eql who member) (push out (list who (inc count))) (setq done :t))
				((push out (list who count)))))
		vv)
	(unless done (push out (list member 1)))
	(sort out (# (cmp (first %0) (first %1)))))

(defun store-vv-count (vv member)
	; (store-vv-count vv member) -> num
	(ifn (some (lambda ((who count)) (if (eql who member) count)) vv) 0))

(defun store-vv-cmp (a b)
	; (store-vv-cmp a b) -> :same | :after | :before | :apart
	;a against b: after it, it has as many or more of every member's
	;writes, before it, or apart, each has some the other has not
	(defq more :nil less :nil)
	(each (lambda ((who count))
			(defq other (store-vv-count b who))
			(cond ((> count other) (setq more :t)) ((< count other) (setq less :t))))
		a)
	(each (lambda ((who count))
			(if (< (store-vv-count a who) count) (setq less :t)))
		b)
	(cond
		((and more less) :apart)
		(more :after)
		(less :before)
		(:same)))

(defun store-vv-merge (a b)
	; (store-vv-merge a b) -> vv
	;the most of each member's writes that either has
	(defq out (map (lambda ((who count)) (list who (max count (store-vv-count b who)))) a))
	(each (lambda ((who count))
			(unless (some (lambda ((had &ignore)) (eql had who)) a) (push out (list who count))))
		b)
	(sort out (# (cmp (first %0) (first %1)))))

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

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the files that say what it is
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun store-lines (text)
	; (store-lines text) -> (line ...)
	(filter (const nempty?) (split (ifn text "") +store_lf)))

(defun store-text (lines)
	; (store-text lines) -> text
	(apply (const cat) (cat (list "") (map (# (cat %0 +store_lf)) lines))))

(defun store-head-save (store)
	(exfat-save (get :vol store) "store" (store-text (list +store_magic
				(cat "store " (get :id store))
				(cat "member " (get :member store))
				(cat "block " (str (get :block_size store)))
				(cat "copies " (str (get :copies store)))))))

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

(defun store-plan-let-go (store plan)
	;a plan no longer wanted, kept to be let go of a part at a time by
	;(store-plan-step): one of a million blocks is millions of entries,
	;20 ms let go of at once
	(when plan
		(def store :plan_free (cat (ifn (get :plan_free store) (list))
			(map (# (elem-get plan %0)) (list +plan_wanted +plan_others +plan_unknown +plan_missing +plan_extras))))))

(defun store-plan-forget (store)
	; (store-plan-forget store)
	;what a member is to keep is to be worked out again
	(store-plan-let-go store (get :plan store))
	(store-plan-let-go store (get :plan_next store))
	(def store :plan :nil :plan_next :nil :plan_walk :nil :plan_adds :nil :plan_redo :nil))

;What each member has pinned is known to every member: it goes with the
;path map when two compare notes. A gopher is sent to a member that holds
;all of an object, and has nobody to ask who that is. A member's line is
;its own to write, with a count it adds to each time, so of two that are
;had for a member the one of the greater count is the later, and there is
;nothing to choose between.

(defun store-pinned-lines (store)
	; (store-pinned-lines store) -> (line ...)
	;what every member has pinned, as lines, member count prefix: a line a
	;prefix, the prefix last, it may have spaces in it. A member that has
	;none pinned now is a line with no prefix, so that is known too
	(defq lines (list))
	(. (get :pinned store) :each (lambda (member row)
			(defq head (cat member " " (str (first row))))
			(if (= (length row) 1) (push lines head)
				(each! (# (push lines (cat head " " %0))) (list row) 1 -1))))
	(sort lines))

(defun store-pinned-read (store lines)
	; (store-pinned-read store lines) -> :nil | :t
	;lines of (store-pinned-lines), as another member has them or as they
	;were kept: of each member, what is of a greater count than is had
	;here is taken. If it is of this member, its pins are that now: an
	;image put back from an older copy. Was anything new
	(defq rows (Fmap 11) new :nil me (get :member store))
	(each (lambda (line)
			(defq parts (split line " "))
			(when (>= (length parts) 2)
				(defq member (first parts) count (str-to-num (second parts))
					row (ifn (. rows :find member) (list count)))
				(if (> count (first row)) (setq row (list count)))
				(and (= count (first row)) (> (length parts) 2) (push row (join (slice parts 2 -1) " ")))
				(. rows :insert member row)))
		lines)
	(. rows :each (lambda (member row)
			(defq was (. (get :pinned store) :find member))
			(when (or (not was) (> (first row) (first was)))
				(. (get :pinned store) :insert member (cat (list (first row)) (sort (rest row))))
				(when (eql member me)
					;what it is to keep is worked out again
					(store-plan-forget store)
					(def store :pins (sort (rest row))))
				(setq new :t))))
	new)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the path map, as it is held
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun store-buckets (count least)
	; (store-buckets count least) -> num
	;how many buckets a map of a store has for so many in it: one for every
	;+store_per_bucket. A find of a str whose hash it has already is a look
	;through its bucket, and so many is no slower than one a bucket, timed
	(max least (/ count +store_per_bucket)))

(defun store-grow (table count &optional per)
	; (store-grow table count [per]) -> table
	;a map of a store made twice as big when it has more than so many to a
	;bucket, +store_per_bucket if not said, as the store grows: once in a
	;while, not at every insert
	(defq buckets (get :num_buckets table))
	(if (> count (* buckets (ifn per +store_per_bucket))) (. table :resize (* buckets 2)))
	table)

(defun store-span (store)
	; (store-span store) -> num
	;how many blocks the objects of a store are made of at most, how long
	;they are in blocks, or how many it keeps if more: what a map of its
	;blocks is to be big enough for
	(defq span_blocks 0 span_size (get :block_size store))
	(. (get :map store) :each (lambda (path entry)
			(unless (elem-get entry +store_entry_deleted)
				(setq span_blocks (+ span_blocks 1 (/ (elem-get entry +store_entry_bytes) span_size))))))
	(max span_blocks (get :blocks store)))

(defun store-walk-new (paths)
	; (store-walk-new paths) -> walk
	(list paths 0 '() 0 :nil 0))

(defun store-plan-adds (store paths)
	; (store-plan-adds store paths)
	;these paths are to be added to each plan there is, when there is
	;time, (store-plan-step). One walked already is walked again
	(defq walk (get :plan_adds store))
	(if walk
		(each (lambda (path)
				(defq queue (elem-get walk +walk_paths) at (rfind path queue))
				(unless (and at (>= at (elem-get walk +walk_at))) (push queue path)))
			paths)
		(def store :plan_adds (store-walk-new (cat paths)))))

(defun store-digest-mix (store entry)
	;an entry into the digest of the path map, or out of it, the same: each
	;is the hash of its line, and they are put together by xor, in any
	;order. So the digest is kept as the map changes, (store-digest). Not
	;while the map is read as a store is opened, the file has it
	(when (defq sum (get :digest_paths store))
		(defq hash (sha256 (store-entry-line entry)))
		(each! (# (elem-set sum (!) (logxor %0 (get-long hash (<< (!) 3))))) (list sum))))

(defun store-settled? (store entry)
	; (store-settled? store entry) -> :nil | :t
	;a delete every member has: it need be in the path map no longer, and
	;is gone, (store-map-insert)
	(and (elem-get entry +store_entry_deleted)
		(defq seen (elem-get entry +store_entry_seen) retired (get :retired store))
		(every (# (or (find %0 seen) (find %0 retired))) (get :members store))))

(defun store-map-insert (store name entry)
	;an entry goes in the path map, in place of what that path was. How
	;many objects there are is kept as it goes, it is asked with every
	;put, and to count them was a walk of the map each time.
	;
	;A delete every member has is gone: out of the map, kept by itself in
	;:gone, and told as an entry is, (store-since). Without it a member
	;whose store was put back from before the delete would have the path
	;had again, and one told late of it would take it back. An entry
	;after it takes it out of :gone
	(defq was (. (get :map store) :find name) gone (get :gone store) settled (store-settled? store entry)
		saving (get :save store) moments (get :moments store))
	;a walk of the map as it was at a moment, a save or a snapshot, is
	;given an entry of a bucket it has not come to yet as it was, the first
	;time it changes. The map is not made bigger meanwhile, nor the gone
	;while a save is under way: their buckets stay
	(each (lambda (moment)
			(defq bucket (% (hash name) (elem-get moment +moment_buckets)))
			(when (>= bucket (elem-get moment +moment_bucket))
				(defq before (elem-get moment +moment_before) stash (ifn (. before :find bucket) (pmap)))
				(unless (pfind stash name)
					(. before :insert bucket (pinsert stash name (ifn was :none))))))
		moments)
	(if was (store-digest-mix store was))
	(cond
		(settled
			(unless (. gone :find name) (def store :gones (inc (get :gones store))))
			(. (if saving gone (store-grow gone (get :gones store) +store_held_most)) :insert name entry)
			(push (get :gone_new store) name))
		;out of :gone, nothing to write: the path is in the map, which is
		;read after them
		(:t (store-digest-mix store entry)
			(when (. gone :find name)
				(. gone :erase name)
				(def store :gones (dec (get :gones store))))))
	(def store :objects (+ (get :objects store)
			(if (elem-get entry +store_entry_deleted) 0 1)
			(if (and was (not (elem-get was +store_entry_deleted))) -1 0)))
	;what this member's share is, is added to: the new object's blocks,
	;when there is time for them. What was there before is still in it,
	;to keep more than it need is safe, and it is made anew later,
	;(store-share-now)
	(when (or (get :plan store) (get :plan_next store))
		(unless (elem-get entry +store_entry_deleted) (store-plan-adds store (list name)))
		;0 copies is as many as the store says
		(and was (not (elem-get was +store_entry_deleted))
			(or (elem-get entry +store_entry_deleted)
				(nql (elem-get was +store_entry_hash) (elem-get entry +store_entry_hash))
				(< (if (> (defq copies (elem-get entry +store_entry_copies)) 0) copies (get :copies store))
					(if (> (defq copies (elem-get was +store_entry_copies)) 0) copies (get :copies store))))
			(def store :plan_redo :t)))
	;and a sweep under way walks it before it lets go of any more: its
	;blocks may have been put before the sweep began
	(and (defq sweep (get :sweep store)) (not (elem-get entry +store_entry_deleted))
		(push (elem-get sweep +sweep_paths) name))
	(cond
		(settled (when was (. (get :map store) :erase name) (def store :paths (dec (get :paths store)))))
		(:t (unless was (def store :paths (inc (get :paths store))))
			(. (if (nempty? moments) (get :map store) (store-grow (get :map store) (get :paths store) +store_held_most)) :insert name entry))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the journal of the path map
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;
; The path map is written whole, and at 2,000 paths that is half a
; megabyte, for a path set. So a path that is set here is not written with
; the map: its entry is added to the end of a file, the journal, and the
; map is as it was on the volume. When the store is opened the map is read
; and then the journal, an entry at a time, and each that is later than
; what the map has takes its place.
;
; The journal is a file of a set length, made once, and written where it
; is: nothing of the volume but its own bytes changes when it is added
; to. It begins with a line that is its count, a number. An entry is a
; line of it: 8 hex digits, a space, and the line of the entry as the map
; has it. The digits are the first of the SHA-256 of the count, a space
; and that line, so a line that was half written when the power went, and
; a line left from before the count was last changed, are not taken, and
; the reading stops there.
;
; When the map is written whole, (store-save), for the journal is full or
; for anything else, the count is one more and the journal is that one
; line: all that was in it is in the map. If that is not reached, the map
; written and the journal as it was, what is in the journal is no later
; than the map, and none of it is taken.
;
; What is taken from another member, (store-meet), goes the same way: a
; member that is told of the paths the others set would else write its
; whole map for each telling.
;
; +store_journal_size is 0 and none of this is done. A store that has no
; journal file is given one when it is opened; one that has is read
; whether or not it is still written to.

(defun store-find (store name)
	; (store-find store path) -> :nil | entry
	;what a path is now, one that is deleted too, or gone
	(or (. (get :map store) :find name) (. (get :gone store) :find name)))

(defun store-list (store &optional prefix deleted)
	; (store-list store [prefix deleted]) -> (entry ...)
	;the paths that begin so, in order, with those deleted if asked
	(setd prefix "")
	(defq out (list))
	(. (get :map store) :each (lambda (name entry)
			(and (starts-with prefix name) (or deleted (not (elem-get entry +store_entry_deleted)))
				(push out entry))))
	;and those gone, if those deleted are asked for
	(if deleted (. (get :gone store) :each (lambda (name entry) (if (starts-with prefix name) (push out entry)))))
	(sort out (# (cmp (first %0) (first %1)))))

(defun store-entries (store)
	; (store-entries store) -> (entry ...)
	;every entry of the path map, those deleted too, what is told to
	;another member
	(store-list store "" :t))

(defun store-journal-mark (count line)
	(cat (slice (hex-encode (sha256 (cat (str count) " " line))) 0 8) " " line +store_lf))

(defun store-journal-write (store at data)
	;bytes of the journal, where they are on the volume
	(defq vol (get :vol store) clusters (get :journal store) size (exfat-cluster-size vol) from 0)
	(while (< from (length data))
		(defq in (% at size) some (min (- (length data) from) (- size in)))
		(exfat-write vol (+ (exfat-cluster-offset vol (elem-get clusters (/ at size))) in)
			(slice data from (+ from some)))
		(setq from (+ from some) at (+ at some))))

(defun store-journal-reset (store)
	;it has nothing in it, as it does when the map has just been written
	(when (def? :journal store)
		(def store :journal_count (inc (get :journal_count store)))
		(defq head (cat (str (get :journal_count store)) +store_lf))
		(store-journal-write store 0 head)
		(def store :journal_at (length head))))

(defun store-journal-switch (store)
	;changes go to the other journal from now, begun again, its count one
	;more than either's. The one they went to is as it was, and read as
	;the store is opened, till a map that has all that is in it is
	;written. Only so: if it is not yet, they go on where they were
	(when (and (defq other (get :journal_other store)) (get :journal_covered store))
		(bind '(name clusters size count) other)
		(def store :journal_other (list (get :journal_name store) (get :journal store) (get :journal_size store) (get :journal_count store))
			:journal_name name :journal clusters :journal_size size :journal_count (max count (get :journal_count store))
			:journal_covered :nil)
		(store-journal-reset store)))

(defun store-journal-read (store name want)
	; (store-journal-read store name want) -> :nil | (name clusters size count at lines)
	;a journal, made of want bytes if there is none: its count, where it
	;ends, and its lines that are whole and of that count
	(defq vol (get :vol store))
	(and (not (exfat-find vol name)) (> want 2)
		(progn (exfat-begin vol)
			(exfat-save vol name (cat "0" +store_lf (pad "" (- want 2) "\x00")))
			(exfat-end vol)))
	(when (defq found (exfat-find vol name))
		(bind '(& & size start no_fat &ignore) found)
		(defq text (exfat-data vol start size no_fat) end (ifn (find +store_lf text) 0)
			count (str-to-num (cat "0" (slice text 0 end))) at (min size (inc end)) more :t lines (list))
		(while (and more (< at size) (defq end (find +store_lf text at)))
			(defq line (slice text (+ at 9) end))
			(cond
				((and (> (- end at) 9) (eql (slice text at (inc end)) (store-journal-mark count line)))
					(push lines line)
					(setq at (inc end)))
				((setq more :nil))))
		(list name (exfat-chain vol start size no_fat) size count at lines)))

(defun store-journal-open (store)
	;the two journals of a store that has just had its map read, the
	;older first: what each has that is later than the map is taken, and
	;the later is added to from where it ends. One that is not there is
	;made. How many entries were taken
	(defq vol (get :vol store) took 0
		want (min +store_journal_size (>> (* (get :cluster_count vol) (exfat-cluster-size vol)) 6))
		journals (sort (filter (const identity) (map (# (store-journal-read store %0 want)) '("journal.b" "journal")))
			(# (- (elem-get %0 3) (elem-get %1 3)))))
	(each (lambda (journal)
			(each (lambda (line)
					(when (defq entry (store-entry-read line))
						(defq was (store-find store (first entry)))
						(when (or (not was) (eql :after (store-vv-cmp (elem-get entry +store_entry_vv) (elem-get was +store_entry_vv))))
							(store-map-insert store (first entry) entry)
							(++ took))))
				(elem-get journal 5)))
		journals)
	;the map written may not yet have all of the older, a save is to be
	;written before it is begun again
	(when (and (> +store_journal_size 0) (nempty? journals))
		(bind '(name clusters size count at &ignore) (last journals))
		(def store :journal clusters :journal_size size :journal_count count :journal_at at :journal_name name
			:journal_covered :nil :journal_other (if (> (length journals) 1) (slice (first journals) 0 4))))
	took)

(defun store-gone-read (store data)
	; (store-gone-read store data) -> count
	;the lines of a file of the gone into :gone, how many. Of two of a path
	;the later is kept, whichever file it is in
	(defq lines (store-lines data) gone (get :gone store))
	(each (lambda (line)
			(when (defq entry (store-entry-read line))
				(defq was (. gone :find (first entry)))
				(when (or (not was) (eql :after (store-vv-cmp (elem-get entry +store_entry_vv) (elem-get was +store_entry_vv))))
					(unless was (def store :gones (inc (get :gones store))))
					(. (store-grow gone (get :gones store) +store_held_most) :insert (first entry) entry))))
		lines)
	(length lines))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the path map written, a step at a time
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;
; The map is written as files of +store_part_bytes at most, paths.<save>.
; <n>, and the file paths says which they are: the digest of the map, the
; save and how many, and the files of the gone. It is written last, and
; the save is done when it is: the files of the save before are removed
; after it. Till then a store opens to the save before and both journals.
;
; A save begins with changes going to the other journal, and writes the
; map as it was then: an entry that changes in a bucket not yet written is
; kept as it was for it, (store-map-insert). So the digest of the map as it
; began is that of what is written, and the journal has all that is later.
;
; The gone are written a file of those gone since the save before, gone.
; <n>, and all of them again, in files after those, when those added since
; have half as many: so each is written so many times at most.

(defun store-moment (store)
	; (store-moment store) -> moment
	;a walk of the path map as it is now, (store-moment-next)
	(push (get :moments store) (defq moment (list 0 (get :num_buckets (get :map store)) (Fmap 101))))
	moment)

(defun store-moment-end (store moment)
	; (store-moment-end store moment)
	;a walk is over, done or not
	(def store :moments (filter (# (nql %0 moment)) (get :moments store))))

(defun store-moment-next (store moment)
	; (store-moment-next store moment) -> :nil | (entry ...)
	;the entries of the next bucket of the map as they were at the moment,
	;:nil when there are no more, and the walk is done
	(cond
		((< (defq at (elem-get moment +moment_bucket)) (elem-get moment +moment_buckets))
			(defq pairs (elem-get (get :buckets (get :map store)) at) entries (list) i 0
				stash (ifn (. (elem-get moment +moment_before) :find at) (pmap)))
			(while (< i (length pairs))
				(defq name (elem-get pairs i))
				(unless (pfind stash name) (push entries (elem-get pairs (inc i))))
				(setq i (+ i 2)))
			(each (lambda ((& was)) (unless (eql was :none) (push entries was))) (partition stash 2))
			(elem-set moment +moment_bucket (inc at))
			entries)
		(:t (store-moment-end store moment) :nil)))

(defun store-save-begin (store)
	; (store-save-begin store)
	;a save of the path map as it is now, (store-save-step). Not if one is
	;under way
	(unless (get :save store)
		(store-journal-switch store)
		(defq gone (get :gone_new store)
			all (> (* 2 (+ (get :gone_extra store) (length gone))) (+ (get :gone_base store) 1024)))
		;numbers of files never had before, so what a save that was not
		;done left is not what one writes
		(defq hi (max (get :gone_hi store) (get :gone_next store)))
		;what changes the members or the pins ends in a save, and the
		;digest is of them too
		(def store :gone_new (list) :dirty :nil :digest :nil :save_next (defq gen (inc (get :save_next store))))
		(def store :save (list :paths gen 0 0 (list) 0 0
				(cat (get :digest_paths store)) (store-moment store) gone all
				(if all (inc hi) (get :gone_lo store)) hi (cat (get :save_clean store)) 0 (get :paths store)))
		(def store :save_clean (list))))

(defun store-save-part (store saving name)
	;the lines made so far, a file of that name. :nil if there is no room
	(defq lines (elem-get saving +save_lines))
	(elem-set saving +save_lines (list))
	(elem-set saving +save_bytes 0)
	(exfat-save (get :vol store) name (store-text lines)))

(defun store-save-lines (saving entries)
	;the lines of these entries to those of the file being made
	(defq lines (elem-get saving +save_lines) byte_count (elem-get saving +save_bytes))
	(each (# (setq byte_count (+ byte_count (length (push lines (store-entry-line %0))) 1))) entries)
	(elem-set saving +save_bytes byte_count))

(defun store-save-step (store &optional until)
	; (store-save-step store [until]) -> :nil | :t
	;more of a save, till it is time until, if there is one, one thing at
	;least: a bucket of the map, a file written, some of the gone, the
	;file paths, or a file of the save before removed. :t if there is more
	;to do. One that can not write a file, there is no room, is given up:
	;the journal is not begun again till one is written
	(defq saving (get :save store) vol (get :vol store) once :t)
	(exfat-begin vol)
	(while (and saving (or once (not until) (< (pii-time) until)))
		(setq once :nil)
		(task-breathe)
		(defq phase (elem-get saving +save_phase) ok :t full (>= (elem-get saving +save_bytes) +store_part_bytes))
		(cond
			;the map as it was when the save began, a bucket at a time, a file
			;when there is enough for one, and at the end
			((eql phase :paths)
				(cond
					((and (not full) (defq entries (store-moment-next store (elem-get saving +save_moment))))
						(store-save-lines saving entries))
					((nempty? (elem-get saving +save_lines))
						(setq ok (store-save-part store saving (cat "paths." (str (elem-get saving +save_gen)) "." (str (elem-get saving +save_parts)))))
						(elem-set saving +save_parts (inc (elem-get saving +save_parts))))
					;then the gone, all of them, a bucket at a time, or those since
					(:t (elem-set saving +save_phase :gone)
						(elem-set saving +save_bucket 0)
						(elem-set saving +save_buckets (if (elem-get saving +save_all) (get :num_buckets (get :gone store)) 0)))))
			((eql phase :gone)
				(cond
					((elem-get saving +save_all)
						(cond
							((and (not full) (< (defq at (elem-get saving +save_bucket)) (elem-get saving +save_buckets)))
								(defq pairs (elem-get (get :buckets (get :gone store)) at) entries (list) i 1)
								(while (< i (length pairs)) (push entries (elem-get pairs i)) (setq i (+ i 2)))
								(store-save-lines saving entries)
								(elem-set saving +save_bucket (inc at)))
							((nempty? (elem-get saving +save_lines))
								(elem-set saving +save_gone_hi (inc (elem-get saving +save_gone_hi)))
								(setq ok (store-save-part store saving (cat "gone." (str (elem-get saving +save_gone_hi))))))
							((elem-set saving +save_phase :write))))
					;those since, a file when there is enough for one, and at the end
					((and (not full) (< (elem-get saving +save_gone_at) (length (elem-get saving +save_gone))))
						(defq at (elem-get saving +save_gone_at) names (elem-get saving +save_gone)
							end (min (length names) (+ at 1024)) gone (get :gone store))
						(elem-set saving +save_gone_at end)
						(store-save-lines saving (filter (const identity) (map! (# (. gone :find %0)) (list names) at end))))
					((nempty? (elem-get saving +save_lines))
						(elem-set saving +save_gone_hi (inc (elem-get saving +save_gone_hi)))
						(setq ok (store-save-part store saving (cat "gone." (str (elem-get saving +save_gone_hi))))))
					((elem-set saving +save_phase :write))))
			;the file that says it is done, and the others that are small
			((eql phase :write)
				(enum-bind +save saving gen clean)
				(setq ok (exfat-save vol "paths" (store-text (list
					(cat "digest " (join (map (const str) (elem-get saving +save_sum)) " "))
					(cat "parts " (str gen) " " (str (elem-get saving +save_parts)) " " (str (elem-get saving +save_paths)))
					(cat "gone " (str (elem-get saving +save_gone_lo)) " " (str (elem-get saving +save_gone_hi))
						" " (str (if (elem-get saving +save_all) (get :gones store) (get :gone_base store)))
						" " (str (if (elem-get saving +save_all) 0 (+ (get :gone_extra store) (length (elem-get saving +save_gone))))))))))
				(when ok
					(exfat-save vol "members" (store-text (get :members store)))
					(exfat-save vol "retired" (store-text (get :retired store)))
					(exfat-save vol "pins" (store-text (get :pins store)))
					(exfat-save vol "pinned" (store-text (store-pinned-lines store)))
					;what the save before was in goes, and so do the gone written again
					(each! (# (push clean (cat "paths." (str (get :save_gen store)) "." (str (!))))) '() 0 (get :save_parts store))
					(cond
						((elem-get saving +save_all)
							(each! (# (push clean (cat "gone." (str (!))))) '() (get :gone_lo store) (inc (get :gone_hi store)))
							(def store :gone_base (get :gones store) :gone_extra 0))
						((def store :gone_extra (+ (get :gone_extra store) (length (elem-get saving +save_gone))))))
					(def store :save_gen gen :save_parts (elem-get saving +save_parts) :gone_next (elem-get saving +save_gone_hi)
						:gone_lo (elem-get saving +save_gone_lo) :gone_hi (elem-get saving +save_gone_hi) :journal_covered :t)
					;of a store with the one journal, it begins again now
					(unless (get :journal_other store) (store-journal-reset store))
					(elem-set saving +save_phase :clean)))
			;then what it no longer needs, a file at a time
			((nempty? (defq clean (elem-get saving +save_clean)))
				(defq name (pop clean))
				(if (exfat-find vol name) (exfat-delete vol name)))
			((def store :save (setq saving :nil))))
		;a file not written: given up, what it had written is removed later
		(unless ok
			(store-moment-end store (elem-get saving +save_moment))
			(def store :save_clean (cat (get :save_clean store)
					(map! (# (cat "paths." (str (elem-get saving +save_gen)) "." (str (!)))) '() 0 (elem-get saving +save_parts)))
				:gone_new (cat (get :gone_new store) (elem-get saving +save_gone))
				:gone_next (max (get :gone_next store) (elem-get saving +save_gone_hi))
				:save (setq saving :nil))))
	(exfat-end vol)
	(if saving :t))

(defun store-save-finish (store)
	; (store-save-finish store) -> store
	;a save under way is done now, all of it
	(while (store-save-step store))
	store)

(defun store-save (store)
	; (store-save store) -> store
	;the path map, the members and the pins, as they are now, written all
	;at once: a save under way is done, and one begun and done
	(task-breathe)
	(store-save-finish store)
	(store-save-begin store)
	(store-save-finish store)
	;nothing changed while it was written, so all the journals have is in
	;it: the one in use begins again, as when the other was begun
	(if (get :journal_covered store) (store-journal-reset store))
	store)

(defun store-save-busy? (store)
	; (store-save-busy? store) -> :nil | :t
	(if (get :save store) :t))

(defun store-journal-add (store entries)
	; (store-journal-add store entries) -> :nil | :t
	;entries of the path map are on the volume, at the end of the journal,
	;as the one write. Three quarters full, a save is begun, so it is done
	;before the journal is full; full, the save under way is done now, and
	;one begun, to the other journal. :nil if there is no journal, or the
	;entries are more than one holds
	(when (def? :journal store)
		(defq lines (map (const store-entry-line) entries)
			byte_count (reduce (# (+ %0 (length %1) 10)) lines 0))
		(when (> (+ (get :journal_at store) byte_count) (get :journal_size store))
			(store-save-finish store)
			(store-save-begin store))
		(when (<= (+ (defq at (get :journal_at store)) byte_count) (get :journal_size store))
			(defq count (get :journal_count store))
			(store-journal-write store at (apply (const cat) (cat (list "") (map (# (store-journal-mark count %0)) lines))))
			(exfat-sync (get :vol store))
			(def store :journal_at (+ at byte_count) :digest :nil)
			(if (> (* 4 (get :journal_at store)) (* 3 (get :journal_size store))) (store-save-begin store))
			:t)))

(defun store-count (store)
	;a store counts the changes to its path map from when it was opened,
	;and has for each path the count at its last change, so that another
	;member can be told only what is new since it last asked,
	;(store-since). The counts are of this opening of it, which has a
	;name, :epoch: one who knew the counts of another is told everything
	(def store :rev 0 :revs (Fmap (store-buckets (get :paths store) 101)) :dirty :nil
		:epoch (hex-encode (slice (sha256 (cat (str (pii-time)) (get :member store) (str (random 1000000)))) 0 8))))

(defun store-touch (store name)
	;a path is not as it was
	(def store :rev (inc (get :rev store)))
	(. (store-grow (get :revs store) (get :paths store)) :insert name (get :rev store)))

(defun store-later (store)
	;the path map or the members are not as they were, and it is not
	;written yet: what was learnt from another member can be learnt
	;again, so whoever keeps the store writes it when it has a moment,
	;(store-save), and till then :dirty says there is something to write
	(def store :digest :nil :dirty (ifn (get :dirty store) (pii-time))))

(defun store-at (store)
	; (store-at store) -> str
	;where its count of changes is now, to give back to (store-since)
	(cat (get :epoch store) " " (str (get :rev store))))

(defun store-since (store &optional at)
	; (store-since store [at]) -> (entry ...)
	;the entries of the path map, those deleted too, that are not as they
	;were at that count, as (store-at) gave it. All of them if it is not
	;given, or is of another opening of the store
	(defq parts (split (ifn at "") " ") revs (get :revs store) out (list))
	(cond
		((and (= (length parts) 2) (eql (first parts) (get :epoch store)))
			(defq rev (str-to-num (second parts)))
			(each (lambda (paths) (. paths :each (lambda (name entry)
					(if (> (ifn (. revs :find name) 0) rev) (push out entry)))))
				(list (get :map store) (get :gone store)))
			(sort out (# (cmp (first %0) (first %1)))))
		((store-entries store))))

(defun store-cluster-shift (size block_size)
	; (store-cluster-shift size block_size) -> num
	;the clusters of a store's volume no bigger than its blocks: a block is
	;a file, and takes a cluster at least, so of 64KB blocks on clusters
	;of 128KB, those of a volume over 32GB, half of it was never used. No
	;smaller than exFAT's own for its size, nor than 4096 bytes
	(defq shift 0)
	(while (< (<< 512 (inc shift)) (inc block_size)) (++ shift))
	(max 3 (min (exfat-cluster-shift size) shift)))

(defun store-make (device size id member &optional block_size label copies)
	; (store-make path | stream size id member [block_size label copies]) -> :nil | :t
	;a new store with nothing in it, on a new volume of that many bytes.
	;id is the store's, any str with no space in it, member the id of the
	;member whose it is, the system id of its machine in hex. A path is a
	;new file of the host, a stream is written where it is and must be
	;that long. copies is how many members keep a block, 3
	(when (and (exfat-format device size (ifn label "STORE") (store-cluster-shift size (ifn block_size +store_block_size)))
			(defq vol (exfat-mount device)))
		(def (defq store (env 1)) :vol vol :id id :member member
			:block_size (ifn block_size +store_block_size) :copies (ifn copies +store_copies)
			:map (Fmap 11) :gone (Fmap 11) :gones 0 :gone_new (list) :gone_lo 1 :gone_hi 0 :gone_next 0 :gone_base 0 :gone_extra 0
			:save :nil :save_gen 0 :save_parts 0 :save_next 0 :save_clean (list) :journal_covered :nil :moments (list) :digest_paths (nums 0 0 0 0) :objects 0 :paths 0 :members (list member) :retired (list) :pins (list) :pinned (Fmap 11) :held (Fmap 11) :held_saved :nil :blocks 0 :manifests (Fmap 11)
			:folders (Fset 11) :folder_next 0 :folder_count 0)
		(store-count store)
		(exfat-begin vol)
		(store-head-save store)
		(exfat-mkdir vol "blocks")
		(exfat-end vol)
		(store-journal-open store)
		(store-save store)
		:t))

(defun store-blocks-found (store &optional going)
	; (store-blocks-found store [going]) -> :nil | ((name folder) ...)
	;every block that is kept here, whatever is in it, as the volume has
	;it, and the folder it is in. With going, it is asked before each
	;folder is read, the long part of a big store's open, and if it says
	;:nil the walk is given up, :nil. A block is in a folder of blocks/,
	;so the folders are listed one after another, no walk of a tree: the
	;blocks of one share the one string of its path
	(defq vol (get :vol store) out (list))
	(some (lambda (entry)
			(cond
				((not (second entry)) :nil)
				((and going (not (going))) (setq out :nil) :t)
				(:t (defq folder (first entry) path (cat "blocks/" folder)
						prefix (if (starts-with "w" folder) "" folder))
					(each (lambda (file)
							(unless (second file) (push out (list (hex-decode (cat prefix (first file))) path))))
						(exfat-dir vol entry))
					:nil)))
		(ifn (exfat-list vol "blocks") '()))
	out)

(defun store-held-save (store)
	; (store-held-save store) -> store
	;the names of the blocks kept here, and their folders, as the file
	;held: what a store is opened with next time, in place of reading
	;every folder of blocks/, which of a million blocks took minutes. Each
	;folder, how many, then their names as they are, 32 bytes each; and at
	;the end how many in all, so that a file not all written is not taken
	(defq groups (Fmap 101) parts (list +store_held_magic +store_lf) total 0)
	(. (get :held store) :each (lambda (name folder)
			(unless (defq names (. groups :find folder)) (. groups :insert folder (setq names (list))))
			(push names name)))
	(. groups :each (lambda (folder names)
			(push parts folder " " (str (length names)) +store_lf)
			(each (# (push parts %0)) names)
			(setq total (+ total (length names)))))
	(push parts "end " (str total) +store_lf)
	(exfat-save (get :vol store) "held" (apply (const cat) parts))
	(def store :held_saved :t)
	store)

(defun store-names (data at count)
	; (store-names data at count) -> (name ...)
	;names one after another in a str, 32 bytes each, count of them from at
	(map! (lambda () (defq name_at (+ at (<< (!) 5))) (slice data name_at (+ name_at 32))) '() 0 count))

(defun store-held-read (store)
	; (store-held-read store) -> :nil | ((folder names) ...)
	;the blocks kept here as the file held has them, (store-held-save). :nil
	;if there is none, or it is not whole
	(when (and (defq data (exfat-load (get :vol store) "held"))
			(starts-with (cat +store_held_magic +store_lf) data))
		(defq at (inc (length +store_held_magic)) out (list) total 0 whole :nil)
		(while (and (not whole) (< at (length data)) (defq end (find +store_lf data at)))
			(bind '(folder count) (split (slice data at end) " "))
			(setq count (str-to-num (ifn count "-1")) at (inc end))
			(cond
				((eql folder "end") (setq whole (if (= count total) :t :bad)))
				((or (< count 0) (> (+ at (* count 32)) (length data))) (setq whole :bad))
				(:t (push out (list folder (store-names data at count)))
					(setq at (+ at (* count 32)) total (+ total count)))))
		(if (eql whole :t) out)))

(defun store-held-stale (store)
	; (store-held-stale store) -> store
	;what is kept here is about to change: the file held is no longer
	;what is kept, and goes, before the change is made
	(when (get :held_saved store)
		(def store :held_saved :nil)
		(exfat-delete (get :vol store) "held"))
	store)

(defun store-blocks (store)
	; (store-blocks store) -> (name ...)
	;every block that is kept here, whatever is in it, as the volume has it
	(map (const first) (store-blocks-found store)))

(defun store-map-size (store paths)
	;the path map of a store as it is opened, a bucket for every
	;+store_held_per of so many paths. Made again only if that is not what
	;it is: each is put in its bucket again
	(defq buckets (max 101 (/ paths +store_held_per)))
	(if (/= buckets (get :num_buckets (get :map store))) (. (get :map store) :resize buckets)))

(defun store-open-line (store line out)
	;an entry of the map as it was written, as the store is opened. One
	;gone since, or that goes now, a member retired, is not had in the
	;map: it is pushed to out, it is in the digest that was written.
	;
	;The rest go in the map as (store-map-insert) would put them, less what
	;has no part in an open, nothing walks the map nor plans yet and the
	;digest is the one written, and less a find of each, a save has a path
	;once: 100k read 257 -> 173 ms
	(when (defq entry (store-entry-read line))
		(defq name (first entry) gone (get :gone store) was (. gone :find name))
		(cond
			((and was (nql :after (store-vv-cmp (elem-get entry +store_entry_vv) (elem-get was +store_entry_vv))))
				(push out entry))
			((store-settled? store entry)
				(push out entry)
				(store-map-insert store name entry))
			(:t (when was
					(. gone :erase name)
					(def store :gones (dec (get :gones store))))
				(def store :paths (inc (get :paths store))
					:objects (if (elem-get entry +store_entry_deleted) (get :objects store) (inc (get :objects store))))
				(. (store-grow (get :map store) (get :paths store) +store_held_most) :insert name entry)))))

(defun store-open-leftovers (store gen hi)
	;the files a save that was not done left, of another save than gen or
	;gone past hi, to be removed by the next, and no number of theirs had
	;again
	(defq vol (get :vol store) most_gen gen most_gone hi)
	(each (lambda ((name &ignore))
			(defq words (split name "."))
			(cond
				((and (= (length words) 3) (eql (first words) "paths"))
					(defq g (str-to-num (second words)))
					(setq most_gen (max most_gen g))
					(if (/= g gen) (push (get :save_clean store) name)))
				((and (= (length words) 2) (eql (first words) "gone"))
					(setq most_gone (max most_gone (str-to-num (second words)))))))
		(ifn (exfat-list vol "") '()))
	(def store :save_next most_gen :gone_next most_gone))

(defun store-open (device member &optional going)
	; (store-open path | stream member [going]) -> :nil | :stopped | store
	;a store that is there. :nil if the volume is not one. It is opened by
	;the member it was made for, or last opened by. Opened by another, a
	;machine given a new id, a disk moved to another machine, that member
	;takes the place of the one it was, in the members too: there is not
	;one more member, and (get :was store) is who it was. going is as
	;(store-blocks-found) has it: an open given up is :stopped, and has
	;written nothing but a journal where there was none
	(when (and (defq vol (exfat-mount device))
			(defq head (store-lines (exfat-load vol "store")))
			(nempty? head) (eql (first head) +store_magic))
		(def (defq store (env 1)) :vol vol :id "" :member member :was :nil
			:block_size +store_block_size :copies +store_copies
			:map (Fmap 101) :gone (Fmap 101) :gones 0 :gone_new (list) :gone_lo 1 :gone_hi 0 :gone_next 0 :gone_base 0 :gone_extra 0
			:save :nil :save_gen 0 :save_parts 0 :save_next 0 :save_clean (list) :journal_covered :nil :moments (list) :digest_paths (nums 0 0 0 0) :objects 0 :paths 0 :members (list) :retired (list) :pins (list) :pinned (Fmap 11)
			:folders (Fset 101) :folder_next 0 :folder_count 0)
		(defq had "")
		(each! (lambda (line)
				(defq at (find " " line) key (slice line 0 at) val (slice line (inc at) -1))
				(cond
					((eql key "store") (def store :id val))
					((eql key "member") (setq had val))
					((eql key "block") (def store :block_size (str-to-num val)))
					((eql key "copies") (def store :copies (str-to-num val))))) (list head) 1 -1)
		(def store :members (store-lines (exfat-load vol "members"))
			:retired (store-lines (exfat-load vol "retired"))
			:pins (store-lines (exfat-load vol "pins")))
		(store-pinned-read store (store-lines (exfat-load vol "pinned")))
		;a store of before there was such a thing has pins and has not said so
		(and (nempty? (get :pins store)) (not (. (get :pinned store) :find (get :member store)))
			(. (get :pinned store) :insert (get :member store) (cat (list 1) (get :pins store))))
		;the file paths: the digest of the map, the save and how many files
		;of it, and the files of the gone. Of a store of before, the map is
		;in it, and the gone are gone and gone.1 and on. Then the gone, the
		;map, and what the journals have since, each into the digest as it
		;goes in. What a save not done left is removed by the next
		(defq lines (store-lines (exfat-load vol "paths")) sum :nil gen 0 parts 0 range :nil out (list))
		(each (lambda (line)
				(defq words (split line " "))
				(cond
					((starts-with "digest " line) (setq sum (apply nums (map! (const str-to-num) (list words) 1 -1))))
					((starts-with "parts " line) (setq gen (str-to-num (second words)) parts (str-to-num (third words)))
						;how many paths, the map big enough for them before they are
						;read: grown as they were, 100k read 394 -> 296 ms
						(if (> (length words) 3) (store-map-size store (str-to-num (elem-get words 3)))))
					((starts-with "gone " line) (setq range (map! (const str-to-num) (list words) 1 -1)))))
			lines)
		(store-open-leftovers store gen (if range (second range) 0))
		(cond
			(range (bind '(lo hi base extra) range)
				(. (get :gone store) :resize (max 101 (/ (+ base extra) +store_held_per)))
				(def store :gone_lo lo :gone_hi hi :gone_base base :gone_extra extra)
				(each! (# (if (defq data (exfat-load vol (cat "gone." (str (!))))) (store-gone-read store data))) '() lo (inc hi)))
			(:t (defq n 0)
				(store-gone-read store (ifn (exfat-load vol "gone") ""))
				(while (defq data (exfat-load vol (cat "gone." (str (inc n))))) (store-gone-read store data) (++ n))
				;all written again, as files of now, at the next save
				(def store :gone_lo 1 :gone_hi n :gone_base 0 :gone_extra (+ (get :gones store) 1024))
				(if (exfat-find vol "gone") (push (get :save_clean store) "gone"))))
		(def store :digest_paths :nil :save_gen gen :save_parts parts :save_next (max gen (get :save_next store)))
		(each (# (store-open-line store %0 out)) lines)
		(each! (lambda () (if (defq data (exfat-load vol (cat "paths." (str gen) "." (str (!)))))
				(each (# (store-open-line store %0 out)) (store-lines data)))) '() 0 parts)
		;room for the paths there are and as many again, so the map does not
		;grow, a million made anew, while it is open: a bucket for every
		;+store_held_per, and it grows only at +store_held_most
		(store-map-size store (get :paths store))
		;the digest written is of what was written: what was not had as it
		;was read is taken out of it. Of a store of before, it is made
		(cond
			((and sum (= (length sum) 4))
				(def store :digest_paths sum)
				(each (# (store-digest-mix store %0)) out))
			(:t (def store :digest_paths (nums 0 0 0 0))
				(. (get :map store) :each (lambda (name entry) (store-digest-mix store entry)))))
		(store-journal-open store)
		(store-count store)
		;what went as it was read is written when there is a moment
		(if (nempty? (get :gone_new store)) (store-later store))
		;the names of the blocks it has, and where each is. Blocks are put
		;in the last folder of them, the highest wN, while it has room
		(def store :held (Fmap 1021) :blocks 0 :manifests (Fmap (store-buckets (get :objects store) 101)) :plan :nil :held_saved :nil)
		;asked first whatever way the blocks are had: an open told to stop
		;is given up, a quick one too
		(defq high -1 in_last 0 groups (if (or (not going) (going)) (store-held-read store)) walked (not groups))
		;of a store not closed as it should be, or of before there was the
		;file held, every folder of blocks/ is read, and the file written
		(when (and walked (or (not going) (going)))
			(defq found (store-blocks-found store going) at "")
			(setq groups (if found (list)))
			(each (lambda ((name folder))
					(unless (eql folder at) (push groups (list (setq at folder) (list))))
					(push (second (last groups)) name))
				(ifn found '())))
		(cond
			((not groups) :stopped)
			(:t
				;a bucket of the map for every so many blocks, a store has a
				;million of them, and the number of a folder once for all
				;its blocks, which come together
				;the map of the blocks kept never to grow: to double a map of a
				;million was 127 ms, at the first block put. A bucket for every
				;+store_held_per kept, and no fewer than one for every
				;+store_held_most clusters of the volume, the most blocks there
				;can be, so it never has more to a bucket than that: a find of
				;one not kept 1.3 us at most, 0.6 at 32 to a bucket
				(defq held (. (get :held store) :resize
					(max 1021 (/ (reduce (# (+ %0 (length (second %1)))) groups 0) +store_held_per)
						(/ (get :cluster_count vol) +store_held_most))))
				(each (lambda ((folder names))
						(each (# (. held :insert %0 folder)) names)
						(defq n (if (starts-with "blocks/w" folder) (str-to-num (slice folder (const (length "blocks/w")) -1)) -1))
						(when (>= n 0)
							(cond
								((> n high) (setq high n in_last (length names)))
								((= n high) (setq in_last (+ in_last (length names)))))))
					groups)
				(def store :folder_next (max 0 high) :folder_count in_last :blocks (. held :size) :held_saved (not walked))
				;blocks/ read now, not by the first block had or put: of a
				;million blocks it has 4000 folders, 7 ms to read, and more
				;as the store grows. It is read once, a folder is never gone
				(exfat-list vol "blocks")
				(when walked
					(exfat-begin vol)
					(store-held-save store)
					(exfat-end vol))
				(unless (eql had member)
					;it is this member's now
					(def store :was had
						:members (map (# (if (eql %0 had) member %0)) (get :members store)))
					(unless (find member (get :members store)) (push (get :members store) member))
					(exfat-begin vol)
					(store-head-save store)
					(exfat-end vol)
					(store-save store))
				store))))

(defun store-close (store)
	; (store-close store) -> :nil
	;all that it has is on the device: a save under way is done
	(store-save-finish store)
	(if (get :dirty store) (store-save store))
	(unless (get :held_saved store)
		(exfat-begin (get :vol store))
		(store-held-save store)
		(exfat-end (get :vol store)))
	(exfat-sync (get :vol store))
	:nil)

(defun store-resize (store device size)
	; (store-resize store path size) -> :nil | store
	;the store moved to a new volume of that many bytes, made there: every
	;file of this one copied to it as it is, the blocks above all, and
	;then the path map, the members and the pins written there as the
	;store has them, which a store that was full may not have had room to
	;write, and a journal of the new volume's own size. A copy on the one
	;machine, no member asked for anything: bigger, or smaller if what
	;there is fits. :nil if it can not be made or does not fit, and the
	;store is on the volume it was on, as it was. The old volume is left
	;as it was
	;the names the function given to (exfat-walk) uses are not names it
	;has, vol and path, it is called from inside it and would have those
	(store-close store)
	(defq resize_from (get :vol store) id (get :id store) resize_ok :nil)
	(when (and (exfat-format device size (slice id 0 (min 11 (length id))) (store-cluster-shift size (get :block_size store)))
			(defq resize_to (exfat-mount device)))
		(setq resize_ok :t)
		(exfat-begin resize_to)
		(exfat-walk resize_from "" (lambda (resize_path resize_entry)
				(task-breathe)
				(defq resize_at (if (starts-with "/" resize_path) (slice resize_path 1 -1) resize_path))
				(and resize_ok (nql resize_at "journal")
					(setq resize_ok (if (second resize_entry)
							(or (exfat-find resize_to resize_at) (exfat-mkdir resize_to resize_at))
							(exfat-save resize_to resize_at (exfat-load resize_from resize_at)))))))
		(exfat-end resize_to))
	(when resize_ok
		(def store :vol resize_to)
		(store-journal-open store)
		(store-save store)
		(exfat-sync resize_to)
		store))

(defun store-folder (store)
	; (store-folder store) -> path
	;the folder blocks are put in now, the next once one has so many
	(when (>= (get :folder_count store) +store_folder_blocks)
		(def store :folder_next (inc (get :folder_next store)) :folder_count 0))
	(cat "blocks/w" (str (get :folder_next store))))

(defun store-block-file (store name)
	; (store-block-file store name) -> path
	;where on the volume a block of that name is kept, or is to be put
	(defq hex (hex-encode name) folder (. (get :held store) :find name))
	(cond
		((not folder) (cat (store-folder store) "/" hex))
		((starts-with "blocks/w" folder) (cat folder "/" hex))
		((cat folder "/" (slice hex 2 -1)))))

(defun store-block-has? (store name)
	; (store-block-has? store name) -> :nil | :t
	;is a block of that name kept here. The names of what is kept are
	;held, read from the volume once as it is opened: to look one up on
	;the volume is to read two directories of it
	(if (. (get :held store) :find name) :t))

(defun store-block-get (store name)
	; (store-block-get store name) -> :nil | data
	;the block of that name. :nil if it is not kept here, and :nil if what
	;is kept is not it: it has gone wrong, and is no use to anyone
	;one that is not kept is known not to be, with no look at the volume:
	;a member is asked for many it has not got, by those looking for one
	(task-breathe)
	(and (store-block-has? store name)
		(defq found (exfat-load (get :vol store) (store-block-file store name)))
		(eql (sha256 found) name) found))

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

(defun store-manifest (store hash &optional parts)
	; (store-manifest store hash [parts]) -> :nil | (size names tree)
	;the object of that name, if all its manifest is kept here, as
	;(store-manifest-walk). One that has been read is held: a name is of
	;the one thing for ever, and what an object is made of is asked again
	;and again
	;one that is held is so while its blocks are all still kept here
	(defq known (get :manifests store))
	(cond
		((and (defq object (. known :find hash)) (every (# (store-block-has? store %0)) (third object)))
			(if parts (each (# (push (first parts) %0)) (third object)))
			object)
		((defq object (store-manifest-walk hash (# (store-block-get store %0)) parts))
			(. (store-grow known (get :objects store)) :insert hash object)
			object)))

(defun store-members (store)
	; (store-members store) -> (member ...)
	;who the members are meant to be, in order: every one that was ever
	;joined and has not been retired, away or not
	(sort (filter (# (not (find %0 (get :retired store)))) (get :members store))))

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

(defun store-holders (store name &optional among copies)
	; (store-holders store name [among copies]) -> (member ...)
	;the members that are to keep a block of that name, as many as there
	;are to be copies, the store's if it is not said, of the members, or
	;of those given, the ones that are there. Each member is given a
	;number made from its id and the name, and those with the greatest
	;keep it: so every member works out the same, nobody has to be asked,
	;and when a member comes or goes only the blocks that are its share
	;move
	;
	;What was worked out is kept, the members in the block's order, for
	;as long as it is asked of the same members: a member asks it of
	;every block it knows of each time it looks to its share, and it is a
	;hash and a sort for each
	(defq among (ifn among (store-members store)) key (join among " ") kept (def? :holders store)
		copies (if (and copies (> copies 0)) copies (get :copies store)))
	(unless (and kept (eql (first kept) key))
		(def store :holders (setq kept (list key (Fmap (store-buckets (store-span store) 101))))))
	(unless (defq order (. (second kept) :find name))
		(. (second kept) :insert name (setq order (store-rank name among (length among)))))
	(slice order 0 (min copies (length order))))

(defun store-pinned? (store name)
	; (store-pinned? store path) -> :nil | :t
	(if (some (# (starts-with %0 name)) (get :pins store)) :t))

(defun store-plans (store)
	; (store-plans store) -> (plan ...)
	;the plan there is, and the one being made, if they are
	(filter (# %0) (list (get :plan store) (get :plan_next store))))

(defun store-plan-want (store plan name)
	;a block this member is to keep: wanted, not another's, and missing
	;if it is not here
	(. (elem-get plan +plan_wanted) :insert name)
	(. (elem-get plan +plan_extras) :erase name)
	(unless (store-block-has? store name) (. (elem-get plan +plan_missing) :insert name)))

(defun store-plan-object (store plan path entry)
	; (store-plan-object store plan path entry) -> :nil | object
	;the manifest of a path's object, every block of it wanted, a big
	;one's are a tree of them, and the object if it is all here: its blocks
	;are each to be placed, (store-plan-block). If it is not all here,
	;what the object is made of is known when the rest of it comes
	(defq hash (elem-get entry +store_entry_hash) unknown (elem-get plan +plan_unknown)
		parts (list (list) (list)) object (store-manifest store hash parts))
	(each (# (store-plan-want store plan %0)) (cat (list hash) (first parts) (second parts)))
	(unless object
		(each (lambda (name)
				(defq paths (ifn (. unknown :find name) (list)))
				(unless (find path paths) (. unknown :insert name (cat paths (list path)))))
			(second parts)))
	object)

(defun store-plan-block (store plan name keep copies)
	;a block of an object: this member's to keep, or if not, others' with
	;who they are, and if it is here it is theirs to have. One of another
	;object too may have more keepers, or be mine for that one
	(defq holders (store-holders store name (elem-get plan +plan_among) copies) others (elem-get plan +plan_others))
	(cond
		((or keep (find (get :member store) holders)) (store-plan-want store plan name))
		((> (length holders) (length (ifn (. others :find name) '())))
			(. others :insert name holders)
			(and (not (. (elem-get plan +plan_wanted) :find name)) (store-block-has? store name)
				(. (elem-get plan +plan_extras) :insert name)))))

(defun store-plan-walk (store walk plans &optional until)
	; (store-plan-walk store walk plans [until]) -> :nil | :t
	;the paths of a walk into each of those plans, so many blocks at a
	;time, till it is time until, if there is one. :t when it has been
	;through them all. A path is as it is in the map when it is come to
	(defq paths (elem-get walk +walk_paths) done :nil)
	(while (and (not done) (or (not until) (< (pii-time) until)))
		(task-breathe)
		(cond
			;of the object at hand, the next of its blocks
			((< (defq next (elem-get walk +walk_next)) (length (defq blocks (elem-get walk +walk_blocks))))
				(enum-bind +walk walk keep copies)
				(defq end (min (length blocks) (+ next 64)))
				(each! (lambda (name) (each (# (store-plan-block store %0 name keep copies)) plans)) (list blocks) next end)
				(elem-set walk +walk_next end))
			;the next path
			((< (defq at (elem-get walk +walk_at)) (length paths))
				(elem-set walk +walk_at (inc at))
				(elem-set walk +walk_blocks '())
				(elem-set walk +walk_next 0)
				(defq path (elem-get paths at) entry (. (get :map store) :find path) object :nil)
				(when (and entry (not (elem-get entry +store_entry_deleted)))
					(each (# (setq object (store-plan-object store %0 path entry))) plans)
					(when object
						(elem-set walk +walk_blocks (second object))
						(elem-set walk +walk_keep (store-pinned? store path))
						(elem-set walk +walk_copies (elem-get entry +store_entry_copies)))))
			(:t (setq done :t))))
	done)

(defun store-plan-free (store &optional until)
	;what is kept to be let go of, let go of, 1024 at a time, till it is
	;time until if there is one. :t when it is all gone
	(defq free (get :plan_free store))
	(while (and free (or (not until) (< (pii-time) until)))
		(unless (. (first free) :empty 1024)
			(setq free (if (> (length free) 1) (rest free)))))
	(def store :plan_free free)
	(not free))

(defun store-plan-begin (store among)
	; (store-plan-begin store among)
	;a plan made anew, of every path as it is now, a walk at a time,
	;(store-plan-step). What is added meanwhile goes in it too
	(defq span (store-span store) paths (list))
	(. (get :map store) :each (lambda (path entry) (unless (elem-get entry +store_entry_deleted) (push paths path))))
	(store-plan-let-go store (get :plan_next store))
	(def store :plan_redo :nil :plan_walk (store-walk-new paths)
		:plan_next (list (join among " ") (Fset (store-buckets span 101)) (Fmap (store-buckets span 101)) (Fmap 11)
			(Fset (store-buckets span 101)) (Fset (store-buckets span 101)) among)))

(defun store-plan-busy? (store)
	; (store-plan-busy? store) -> :nil | :t
	;there is more to add to a plan, or one is being made
	(if (or (get :plan_adds store) (get :plan_next store) (get :plan_free store)) :t))

(defun store-plan-step (store &optional until)
	; (store-plan-step store [until]) -> :nil | :t
	;more of the plans worked on, till it is time until if there is one:
	;what is to be added to them first, then what is to be let go of, then
	;a plan being made anew, which when it is made is the plan, the old
	;one to be let go of. :t if there is more to do
	(cond
		((defq adds (get :plan_adds store))
			(if (store-plan-walk store adds (store-plans store) until) (def store :plan_adds :nil)))
		((get :plan_free store) (store-plan-free store until))
		((defq next (get :plan_next store))
			(when (store-plan-walk store (get :plan_walk store) (list next) until)
				(store-plan-let-go store (get :plan store))
				(def store :plan next :plan_next :nil :plan_walk :nil))))
	(store-plan-busy? store))

(defun store-plan-held (store name)
	;a block that is kept now
	(each (lambda (plan)
			(. (elem-get plan +plan_missing) :erase name)
			(and (not (. (elem-get plan +plan_wanted) :find name)) (. (elem-get plan +plan_others) :find name)
				(. (elem-get plan +plan_extras) :insert name))
			;a block of a manifest: what its object is made of may now be
			;known, and its paths are added again
			(when (defq paths (. (elem-get plan +plan_unknown) :find name))
				(. (elem-get plan +plan_unknown) :erase name)
				(store-plan-adds store paths)))
		(store-plans store)))

(defun store-plan-dropped (store name)
	;a block that is no longer kept
	(each (lambda (plan)
			(. (elem-get plan +plan_extras) :erase name)
			(if (. (elem-get plan +plan_wanted) :find name) (. (elem-get plan +plan_missing) :insert name)))
		(store-plans store)))

(defun store-block-put (store data)
	; (store-block-put store data) -> :nil | name
	;a block of this data is kept, and its name. If it is kept already
	;there is no more to do. :nil if there is no room for it
	(task-breathe)
	(defq vol (get :vol store) name (sha256 data))
	(cond
		((store-block-has? store name)
			;a sweep under way spares it: what it is of may not be set yet
			(if (defq sweep (get :sweep store)) (. (elem-get sweep +sweep_spared) :insert name))
			name)
		(:t (defq folder (store-folder store) file (cat folder "/" (hex-encode name)))
			(exfat-begin vol)
			;the folders of blocks are made as they are wanted and never go,
			;and to look for one was a read of the folder all the blocks are in
			(unless (. (get :folders store) :find folder)
				(unless (exfat-find vol folder) (exfat-mkdir vol folder))
				(. (get :folders store) :insert folder))
			(store-held-stale store)
			(defq kept (exfat-save vol file data))
			(exfat-end vol)
			(when kept
				(. (store-grow (get :held store) (inc (get :blocks store)) +store_held_most) :insert name folder)
				(def store :folder_count (inc (get :folder_count store)) :blocks (inc (get :blocks store)))
				(if (defq sweep (get :sweep store)) (. (elem-get sweep +sweep_spared) :insert name))
				(store-plan-held store name)
				name))))

(defun store-block-drop (store name)
	; (store-block-drop store name) -> :nil | :t
	(defq file (store-block-file store name))
	(when (store-block-has? store name)
		(store-held-stale store)
		(def store :blocks (dec (get :blocks store))))
	(. (get :held store) :erase name)
	(. (get :manifests store) :erase name)
	(store-plan-dropped store name)
	(exfat-delete (get :vol store) file))

(defun store-held (store)
	; (store-held store) -> (name ...)
	;the names of the blocks kept here, as they are held: what
	;(store-block-has?) goes by. No reading of the volume
	(defq out (list))
	(. (get :held store) :each (lambda (name &ignore) (push out name)))
	out)

;;;;;;;;;
; objects
;;;;;;;;;

(defun store-cut (store data)
	; (store-cut store data) -> (block ...)
	;an object as the blocks it is kept in, each the block size but the
	;last. One of nothing is no blocks
	(defq size (get :block_size store))
	(map! (lambda () (defq at (* (!) size)) (slice data at (min (length data) (+ at size))))
		'() 0 (/ (+ (length data) (dec size)) size)))

(defun store-stat (store name)
	; (store-stat store path) -> :nil | entry
	;what a path is now, :nil if there is no object of that name
	(and (defq entry (store-find store name)) (not (elem-get entry +store_entry_deleted)) entry))

(defun store-now (store name)
	; (store-now store path) -> hash
	;the name of the object a path is now, "" if there is none: what a
	;writer says it is setting it from
	(if (defq entry (store-stat store name)) (elem-get entry +store_entry_hash) ""))

(defun store-set (store name hash size from deleted &optional copies)
	;the one way a path is changed here. from is what the writer says it
	;is now, :nil if it does not say. How many copies there are to be of
	;it is of the path, and stays as it is unless it is given
	(defq was (store-find store name) member (get :member store))
	(cond
		((and from (nql from (store-now store name))) (list :stale (store-stat store name)))
		(:t (defq entry (list name hash size
					(store-vv-bump (if was (elem-get was +store_entry_vv) (list)) member) member (list member) deleted
					(ifn copies (if was (elem-get was +store_entry_copies) 0))))
			(store-map-insert store name entry)
			(store-touch store name)
			;to the journal, or with no journal, or one that is full, the
			;whole map
			(unless (store-journal-add store (list entry)) (store-save store))
			(list :ok entry))))

(defun store-sets (store sets)
	; (store-sets store sets) -> count
	; sets: ((path hash size deleted copies) ...)
	;paths changed as (store-set) with nothing said of what they are now,
	;many at once, the journal written the once for them all
	(defq member (get :member store)
		entries (map (lambda ((name hash size deleted copies))
				(defq was (store-find store name)
					entry (list name hash size (store-vv-bump (if was (elem-get was +store_entry_vv) (list)) member)
						member (list member) deleted copies))
				(store-map-insert store name entry)
				(store-touch store name)
				entry)
			sets))
	(and (nempty? entries) (not (store-journal-add store entries)) (store-save store))
	(length entries))

(defun store-commit (store name names size &optional from)
	; (store-commit store path names size [from]) -> (:ok entry) | (:stale entry) | (:full :nil) | (:missing names)
	;a path is set to the object of these blocks, which are kept here
	;already, provided it is now the object from: "" for none, :nil not
	;to say. :stale with what it is if it is not. :missing with those of
	;the blocks that are not kept here
	(defq missing (filter (# (not (store-block-has? store %0))) names))
	(cond
		((nempty? missing) (list :missing missing))
		((and from (nql from (store-now store name))) (list :stale (store-stat store name)))
		((defq hash (store-manifest-make size names (# (store-block-put store %0))))
			(store-set store name hash size from :nil))
		((list :full :nil))))

(defun store-commit-root (store name hash &optional from)
	; (store-commit-root store path hash [from]) -> (:ok entry) | (:stale entry) | (:missing names)
	;a path is set to the object of the manifest of that name, as
	;(store-commit), every block of the manifest and of the object kept
	;here already: what is not is :missing, the blocks of the manifest that
	;are not, or if they all are, those of the object. So the writer of a
	;big object sends the blocks of its manifest as blocks, and then only
	;the name of its top, (store-manifest-make)
	(defq parts (list (list) (list)))
	(cond
		((not (defq object (store-manifest store hash parts))) (list :missing (second parts)))
		((nempty? (defq missing (filter (# (not (store-block-has? store %0))) (second object))))
			(list :missing missing))
		((and from (nql from (store-now store name))) (list :stale (store-stat store name)))
		((store-set store name hash (first object) from :nil))))

(defun store-put (store name data &optional from)
	; (store-put store path data [from]) -> (:ok entry) | (:stale entry) | (:full :nil)
	;a path is set to an object of this data, provided it is now from, as
	;(store-commit). Nothing is kept if it is not
	(cond
		((and from (nql from (store-now store name))) (list :stale (store-stat store name)))
		(:t (defq vol (get :vol store) names (list))
			(exfat-begin vol)
			(each (# (push names (store-block-put store %0))) (store-cut store data))
			(exfat-end vol)
			;a block there was no room for has no name
			(if (notevery (const identity) names) (list :full :nil)
				(store-commit store name names (length data) from)))))

(defun store-delete (store name &optional from)
	; (store-delete store path [from]) -> (:ok entry) | (:stale entry) | (:none :nil)
	;there is no object of that name from now, provided it is from, as
	;(store-commit). Its blocks are there till they are swept
	(cond
		((not (store-stat store name)) (list :none :nil))
		((store-set store name "" 0 from :t))))

(defun store-rename (store from to &optional was)
	; (store-rename store from to [was]) -> (:ok entry) | (:stale entry) | (:none :nil)
	;the path to is set to the object from is, with its copies, and from is
	;then no more, provided to is now the object was, as (store-commit). The
	;two in one call: a service, one task, answers nothing between them
	(defq entry (store-stat store from))
	(cond
		((not entry) (list :none :nil))
		((and was (nql was (store-now store to))) (list :stale (store-stat store to)))
		(:t (defq got (store-set store to (elem-get entry +store_entry_hash) (elem-get entry +store_entry_bytes)
					was :nil (elem-get entry +store_entry_copies)))
			(store-set store from "" 0 :nil :t)
			got)))

(defun store-copies (store name &optional copies)
	; (store-copies store path [copies]) -> :nil | num | (:ok entry) | (:none :nil)
	;how many members are to keep the blocks of the object a path is: the
	;dial. As many as the store says, unless it is set, to more for what
	;must not be lost or is read a great deal, to fewer for what is big
	;and can be had again. 0 sets it back to what the store says.
	;
	;It is a write of the path like any other, by this member, and the
	;others hear of it as they do of any: then those that are now to keep
	;its blocks fetch them, and those that no longer are let go of them.
	;Without copies, what it is, :nil if there is no such object
	(defq entry (store-stat store name))
	(cond
		((not copies)
			(if entry (if (> (defq said (elem-get entry +store_entry_copies)) 0) said (get :copies store))))
		((not entry) (list :none :nil))
		((store-set store name (elem-get entry +store_entry_hash) (elem-get entry +store_entry_bytes) :nil :nil (max 0 copies)))))

;;;;;;;;;;;
; snapshots
;;;;;;;;;;;
;
; A snapshot is paths: of each object there is under a prefix, a path
; snapshots/<name>/<its path> set to the same object. No block is copied,
; an object is the list of its blocks and they never change, and those
; blocks are kept for as long as the snapshot is, a path names them. So
; every member has it as it has any path, and what a snapshot is of can
; be had, read, sent a gopher, as any object is.

(defq +store_snapshots "snapshots/")

(defun store-snapshot-name? (name)
	; (store-snapshot-name? name) -> :nil | :t
	;a name a snapshot may have: not empty, and no / or space in it
	(and (nempty? name) (not (find "/" name)) (not (find " " name)) :t))

(defun store-snap-end (store)
	; (store-snap-end store) -> :nil | (kind name got)
	;a snapshot, restore or drop is over, done or not, and what it came to:
	;how many set, of a restore (restored newer), :nil if it found no such
	;snapshot
	(when (defq snap (get :snap store))
		(store-moment-end store (elem-get snap +snap_moment))
		(def store :snap :nil)
		(bind '(kind name at prefix moment count newer found) snap)
		(list kind name (cond ((eql kind :restore) (if found (list count newer))) (count)))))

(defun store-snap-begin (store kind name &optional prefix)
	; (store-snap-begin store kind name [prefix]) -> :nil | :t
	;a snapshot, :snapshot, a restore of one, :restore, or its drop, :drop,
	;of the paths that begin so, all if not said, done a step at a time,
	;(store-snap-step), of the map as it is now. :nil if the name is not
	;one a snapshot may have. One under way is let go of
	(store-snap-end store)
	(when (store-snapshot-name? name)
		(def store :snap (list kind name (cat +store_snapshots name "/") (ifn prefix "") (store-moment store) 0 0 :nil))
		:t))

(defun store-snap-step (store &optional until)
	; (store-snap-step store [until]) -> :nil | :t
	;more of a snapshot, restore or drop, till it is time until, if there
	;is one, a bucket of the map at least, the paths set by it written to
	;the journal the once. :t if there is more to do. A path it has set
	;already is not set again, it may come round as it was
	(defq snap (get :snap store) once :t done (not snap))
	(while (and (not done) (or once (not until) (< (pii-time) until)))
		(setq once :nil)
		(task-breathe)
		(bind '(kind name at prefix moment &ignore) snap)
		(cond
			((defq entries (store-moment-next store moment))
				(defq sets (list) sets_at (cat at prefix))
				(each (lambda ((path hash byte_count vv writer seen deleted copies))
						(unless deleted
							(cond
								((eql kind :snapshot)
									(and (starts-with prefix path) (not (starts-with +store_snapshots path))
										(push sets (list (cat at path) hash byte_count :nil copies))))
								((eql kind :drop)
									(and (starts-with at path) (store-stat store path)
										(push sets (list path "" 0 :t copies))))
								((starts-with sets_at path)
									;a restore: the path as it was in the snapshot
									(elem-set snap +snap_found :t)
									(defq orig (slice path (length at) -1))
									(unless (eql (store-now store orig) hash) (push sets (list orig hash byte_count :nil copies))))
								;and one there is now that the snapshot has not
								((and (starts-with prefix path) (not (starts-with +store_snapshots path))
										(not (store-stat store (cat at path))))
									(elem-set snap +snap_newer (inc (elem-get snap +snap_newer)))))))
					entries)
				(elem-set snap +snap_count (+ (elem-get snap +snap_count) (store-sets store sets))))
			((setq done :t))))
	(not done))

(defun store-snapshot (store name &optional prefix)
	; (store-snapshot store name [prefix]) -> :nil | count
	;a snapshot of the objects whose paths begin so, all if not said, how
	;many, all at once, (store-snap-step). Not of the paths of other
	;snapshots. :nil if the name is not one a snapshot may have
	(when (store-snap-begin store :snapshot name prefix)
		(while (store-snap-step store))
		(third (store-snap-end store))))

(defun store-snapshots (store)
	; (store-snapshots store) -> ((name count) ...)
	;the snapshots there are, and how many objects each is of
	(defq out (Fmap 11) names (list))
	(each (lambda (entry)
			(defq after (slice (first entry) (length +store_snapshots) -1) name (slice after 0 (ifn (find "/" after) 0)))
			(when (nempty? name)
				(unless (. out :find name) (push names name))
				(. out :insert name (inc (ifn (. out :find name) 0)))))
		(store-list store +store_snapshots))
	(map (# (list %0 (. out :find %0))) (sort names)))

(defun store-restore (store name &optional prefix)
	; (store-restore store name [prefix]) -> :nil | (restored newer)
	;the objects whose paths begin so are as they were in the snapshot,
	;all of it if not said: each path that is not as it was is set back,
	;and one deleted since is had again. How many were set back, and how
	;many paths there are now under the prefix that the snapshot has not,
	;which are left. All at once, (store-snap-step). :nil if there is no
	;such snapshot
	(when (store-snap-begin store :restore name prefix)
		(while (store-snap-step store))
		(third (store-snap-end store))))

(defun store-snapshot-drop (store name)
	; (store-snapshot-drop store name) -> count
	;a snapshot is gone, its paths deleted, how many, all at once,
	;(store-snap-step). Its blocks are let go of by a sweep, if nothing
	;else is made of them
	(cond
		((store-snap-begin store :drop name)
			(while (store-snap-step store))
			(third (store-snap-end store)))
		(0)))

(defun store-walk (store name state visit &optional at)
	; (store-walk store path state visit [at]) -> :nil | (state)
	; (visit state data at count) -> (state next)
	;an object read a block at a time, where the reading says to go. The
	;function is given what it had, a block, which block it is and how
	;many there are, and gives what it has now and the block to read
	;next, :nil when it is done. It starts at the first, or at at. What
	;it has at the end is given in a list, so that an end of :nil can be
	;told from :nil: there is no such object, or a block it went to is
	;not kept here. A block there is not, past the end, is the end.
	;
	;This is how a search is sent to the data: what it has is small, and
	;with the function is all there is of it, so it can be carried on by
	;whoever has the next block
	(when (and (defq entry (store-stat store name))
			(defq object (store-manifest store (elem-get entry +store_entry_hash))))
		(defq names (second object) count (length names) lost :nil)
		(setd at 0)
		(while (and at (not lost) (< -1 at count))
			(cond
				((defq data (store-block-get store (elem-get names at)))
					(bind '(state at) (visit state data at count)))
				((setq lost :t))))
		(unless lost (list state))))

(defun store-fold (store name state step)
	; (store-fold store path state step) -> :nil | (state)
	; (step state data index) -> state
	;an object read a block at a time, in order, each given to a function
	;with what the last one gave: what it gives at the end, as (store-walk).
	;A name is found where a function is called from, not where it is
	;written: what (store-walk) calls its function must not be step, or
	;the step below would be this very lambda
	(store-walk store name state (lambda (state data at count) (list (step state data at) (inc at)))))

(defun store-get (store name)
	; (store-get store path) -> :nil | data
	;all of an object
	(if (defq got (store-fold store name (list) (lambda (parts data at) (push parts data))))
		(apply (const cat) (cat (list "") (first got)))))

(defun store-read (store name offset len)
	; (store-read store path offset len) -> :nil | data
	;part of an object, only the blocks that part is in are read
	(when (and (defq entry (store-stat store name))
			(defq object (store-manifest store (elem-get entry +store_entry_hash))))
		(defq size (get :block_size store) end (min (first object) (+ offset len))
			offset (clamp offset 0 end) parts (list "") lost :nil
			at (/ offset size))
		(while (and (not lost) (< (* at size) end))
			(if (defq data (store-block-get store (elem-get (second object) at)))
				(push parts (slice data (max 0 (- offset (* at size))) (min (length data) (- end (* at size)))))
				(setq lost :t))
			(++ at))
		(unless lost (apply (const cat) parts))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; members, and two of them comparing notes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun store-join (store members &optional retired later)
	; (store-join store members [retired later]) -> :nil | :t
	;these are members too, and those are retired, as another member has
	;it. Both only ever grow, so two that are put together are the same
	;whichever way round, and a member that is retired stays retired. Was
	;there anything new
	(defq new :nil)
	(each (lambda (who) (unless (find who (get :members store)) (push (get :members store) who) (setq new :t))) members)
	(each (lambda (who) (unless (find who (get :retired store)) (push (get :retired store) who) (setq new :t)))
		(ifn retired (list)))
	(when new
		(def store :members (sort (get :members store)) :retired (sort (get :retired store)))
		(if later (store-later store) (store-save store))
		:t))

(defun store-most? (store entry)
	; (store-most? store entry) -> :nil | :t
	;do most of the members have this entry, as far as is known here. At
	;most one of two entries written apart can be so
	(defq members (store-members store))
	(> (* 2 (length (filter (# (find %0 members)) (elem-get entry +store_entry_seen)))) (length members)))

(defun store-other-name (entry)
	; (store-other-name entry) -> path
	;the name an entry is kept under when another keeps its path: the
	;path, and the start of the name of its object. Every member makes
	;the same name of it
	(cat (elem-get entry +store_entry_path) "~" (slice (hex-encode (elem-get entry +store_entry_hash)) 0 8)))

(defun store-keeps (store a b)
	; (store-keeps store a b) -> a | b
	;of two entries for a path that were written apart, the one that
	;keeps it. One that most members have, over one that they have not.
	;Else the one written more times, and else the one whose object has
	;the greater name: that is only so that every member chooses the same
	(defq most_a (store-most? store a) most_b (store-most? store b)
		total_a (store-vv-total (elem-get a +store_entry_vv)) total_b (store-vv-total (elem-get b +store_entry_vv)))
	(cond
		((and most_a (not most_b)) a)
		((and most_b (not most_a)) b)
		((> total_a total_b) a)
		((> total_b total_a) b)
		((>= (cmp (elem-get a +store_entry_hash) (elem-get b +store_entry_hash)) 0) a)
		(b)))

(defun store-seen (a b)
	; (store-seen a b) -> (member ...)
	;the members that are in either list, once each, in order
	(defq out (cat a))
	(each (# (unless (find %0 out) (push out %0))) b)
	(sort out))

(defun store-meet (store entries &optional later)
	; (store-meet store entries [later]) -> (changed ...)
	;what another member has in its path map is set against what this one
	;has. The paths that are not as they were here, their entries now.
	;
	;An entry of theirs that comes after mine is taken, one that comes
	;before is not, mine will be taken there. The same entry: each now
	;knows the other has it. Two written apart: one keeps the path,
	;(store-keeps), with the counts of both, so that it comes after both
	;and whoever meets it next takes it; the other, if it is an object and
	;not a delete, is kept under another name, (store-other-name). Both
	;members come to the same, whichever does this. With later it is not
	;written to the volume now, (store-later)
	(defq map (get :map store) me (get :member store) changed (list))
	(each (lambda (theirs)
			(task-breathe)
			(bind '(name hash byte_count vv writer seen deleted copies) theirs)
			;a path gone here is as its delete was
			(defq mine (store-find store name) now :nil)
			(cond
				((not mine)
					(setq now (list name hash byte_count vv writer (store-seen seen (list me)) deleted copies)))
				(:t (defq how (store-vv-cmp vv (elem-get mine +store_entry_vv)) my_hash (elem-get mine +store_entry_hash))
					(cond
						((eql how :after)
							(setq now (list name hash byte_count vv writer (store-seen seen (list me)) deleted copies)))
						((eql how :before))
						((and (eql how :same) (eql hash my_hash) (= copies (elem-get mine +store_entry_copies)))
							;the one entry, and who has it is more than either knew
							(defq both (store-seen seen (elem-get mine +store_entry_seen)))
							(unless (= (length both) (length (elem-get mine +store_entry_seen)))
								(setq now (cat (slice mine 0 +store_entry_seen) (list both) (slice mine (inc +store_entry_seen) -1)))))
						(:t ;written apart, or come to the same counts by two ways
							(defq keeps (store-keeps store theirs mine) other (if (eql keeps theirs) mine theirs)
								both_vv (store-vv-merge vv (elem-get mine +store_entry_vv)))
							(setq now (list name (elem-get keeps +store_entry_hash) (elem-get keeps +store_entry_bytes) both_vv
									(elem-get keeps +store_entry_writer) (list me) (elem-get keeps +store_entry_deleted)
									;of two that were set apart, the more copies: to have too many is the lesser harm
									(max copies (elem-get mine +store_entry_copies))))
							(unless (or (elem-get other +store_entry_deleted)
									(eql (elem-get other +store_entry_hash) (elem-get keeps +store_entry_hash)))
								(defq aside (store-other-name other))
								(unless (. map :find aside)
									(store-map-insert store aside (defq kept (cat (list aside) (slice other 1 +store_entry_seen) (list (list me))
												(slice other (inc +store_entry_seen) -1))))
									(store-touch store aside)
									(push changed kept)))))))
			(when now
				(store-map-insert store name now)
				(store-touch store name)
				(push changed now)))
		entries)
	;to the journal, as a path set here is. One of the same counts as the
	;map has, more members known to have it and no more, is not taken
	;when the journal is read: it is learnt again
	(and (nempty? changed) (not (store-journal-add store changed))
		(if later (store-later store) (store-save store)))
	changed)

(defun store-digest (store)
	; (store-digest store) -> hash
	;the path map and the members, as one name: two members with the same
	;have nothing to tell each other. It is asked for by every member each
	;time it looks. Of the paths, it is kept as the map changes,
	;(store-digest-mix): made of every path each time something changed it
	;was 940 ms of a map of 220000. It is held till something changes
	(or (def? :digest store)
		(def store :digest (sha256 (store-text (cat (list (join (map (const str) (get :digest_paths store)) " "))
				(list "members") (store-members store) (list "retired") (sort (cat (get :retired store)))
				(list "pinned") (store-pinned-lines store)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; what it holds, and keeping it so
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun store-wanted (store &optional prefix)
	; (store-wanted store [prefix]) -> (held missing)
	;the blocks the objects of these paths are made of, as two sets of
	;names in hex: those kept here, and those that are not. The blocks of
	;its manifest are of an object too. An object whose manifest is not
	;all kept here has those of it missing, what its other blocks are is
	;not known
	(defq held (Fset (store-buckets (store-span store) 101)) missing (Fset 11))
	(each (lambda (entry)
			(defq parts (list (list) (list)))
			(when (defq object (store-manifest store (elem-get entry +store_entry_hash) parts))
				(each (# (. (if (store-block-has? store %0) held missing) :insert (hex-encode %0))) (second object)))
			(each (# (. held :insert (hex-encode %0))) (first parts))
			(each (# (. missing :insert (hex-encode %0))) (second parts)))
		(store-list store prefix))
	(list held missing))

(defun store-share-now (store among &optional until at_most)
	; (store-share-now store among [until at_most]) -> :nil | (wants extras)
	;this member's share, as (store-share), with no more time taken at
	;the plan than till it is time until, if there is one, the rest of it
	;done later, (store-plan-step), and no more than at_most of each, if
	;given: a store's are a million and more. :nil if there is no plan yet for these
	;members, and none of what is others' while what was set is still to
	;be added: a block of it may be mine now.
	;
	;A plan with more in it than there need be, a path deleted, is used as
	;it is while it is made anew: what it says is mine is mine or was, and
	;what it says is others' is theirs
	(defq key (join among " ") plan (get :plan store) next (get :plan_next store))
	(cond
		((and next (eql (elem-get next +plan_key) key)))
		((and plan (eql (elem-get plan +plan_key) key) (not (get :plan_redo store)))
			;one being made for others is let go
			(when next
				(store-plan-let-go store next)
				(def store :plan_next :nil :plan_walk :nil)))
		(:t (store-plan-begin store among)))
	(while (and (store-plan-step store until) (or (not until) (< (pii-time) until))))
	(when (and (defq plan (get :plan store)) (eql (elem-get plan +plan_key) key))
		(defq wants (list) extras (list) others (elem-get plan +plan_others))
		(. (elem-get plan +plan_missing) :some (lambda (name)
				(push wants name)
				(and at_most (>= (length wants) at_most))))
		(unless (get :plan_adds store)
			(. (elem-get plan +plan_extras) :some (lambda (name)
					(push extras (list name (. others :find name)))
					(and at_most (>= (length extras) at_most)))))
		(list wants extras)))

(defun store-share (store among)
	; (store-share store among) -> (wants extras)
	;this member's share, among the members that are there: the blocks it
	;is to keep and has not got, names, and those it has and is not to
	;keep, each (name holders), the members that are to.
	;
	;It is to keep every manifest, a member has to know what an object is
	;made of to look after any of it. Of the blocks of an object, those
	;whose keepers it is one of, (store-holders), and all of them if its
	;path is pinned. How many keepers a block has is its object's to say,
	;(store-copies), and one that two objects are made of has as many as
	;the one that asks for more. A block that no object is made of is
	;neither, that is for (store-sweep)
	;
	;What it is to keep is worked out the once, a plan, and kept up to
	;date: a path set adds its object to it, and what it wants and what
	;is others' are kept as blocks come and go. A tender asks this many
	;times a look, and to work it out each time was a walk of every block
	;of every object. Made anew only when the pins or who is there change,
	;or something was deleted or replaced, and this is the plan as it
	;would be made now, (store-share-now)
	(store-share-now store among))

(defun store-sweep-end (store)
	; (store-sweep-end store) -> :nil | num
	;a sweep is over, how many it let go of. Its sets are let go of a part
	;at a time, (store-plan-step): of a million blocks they are millions
	(when (defq sweep (get :sweep store))
		(def store :sweep :nil
			:plan_free (cat (ifn (get :plan_free store) (list))
				(list (elem-get sweep +sweep_live) (elem-get sweep +sweep_spared))))
		(elem-get sweep +sweep_gone)))

(defun store-sweep-begin (store)
	; (store-sweep-begin store)
	;a sweep, of every path as it is now, a step at a time,
	;(store-sweep-step). One under way is let go of
	(store-sweep-end store)
	(defq paths (list))
	(. (get :map store) :each (lambda (path entry) (unless (elem-get entry +store_entry_deleted) (push paths path))))
	(def store :sweep (list paths 0 '() 0 (Fset (store-buckets (store-span store) 101)) (Fset 11) -1 0 0)))

(defun store-sweep-step (store &optional until)
	; (store-sweep-step store [until]) -> :nil | :t
	;more of a sweep, till it is time until, if there is one. :t if there
	;is more to do. First what every path is made of, a manifest or 256
	;of its blocks at a time, then the blocks kept, a bucket of them at a
	;time: one that no object is made of, and that was not put since the
	;sweep began, is let go of. A path set meanwhile is walked before any
	;more are: its blocks may have been put before the sweep began
	(defq sweep (get :sweep store) done (not sweep) vol (get :vol store) once :t)
	(exfat-begin vol)
	;one thing at least, though it be time
	(while (and (not done) (or once (not until) (< (pii-time) until)))
		(setq once :nil)
		(task-breathe)
		(enum-bind +sweep sweep live paths)
		(cond
			;of the object at hand, the next of its blocks
			((< (defq next (elem-get sweep +sweep_next)) (length (defq blocks (elem-get sweep +sweep_blocks))))
				(defq end (min (length blocks) (+ next 256)))
				(each! (# (. live :insert %0)) (list blocks) next end)
				(elem-set sweep +sweep_next end))
			;the next path, the blocks of its manifest kept here, and its
			;object's if all its manifest is
			((< (defq at (elem-get sweep +sweep_at)) (length paths))
				(elem-set sweep +sweep_at (inc at))
				(elem-set sweep +sweep_blocks '())
				(elem-set sweep +sweep_next 0)
				(when (and (defq entry (. (get :map store) :find (elem-get paths at)))
						(not (elem-get entry +store_entry_deleted)))
					(defq parts (list (list) (list))
						object (store-manifest store (elem-get entry +store_entry_hash) parts))
					(each (# (. live :insert %0)) (first parts))
					(if object (elem-set sweep +sweep_blocks (second object)))))
			;the blocks kept, a bucket at a time. Should the map of them have
			;grown meanwhile it is gone through again from the start: those
			;kept are not let go of twice
			(:t (defq held (get :held store) bucket (elem-get sweep +sweep_bucket))
				(when (or (< bucket 0) (/= (elem-get sweep +sweep_buckets) (get :num_buckets held)))
					(elem-set sweep +sweep_buckets (get :num_buckets held))
					(setq bucket 0))
				(cond
					((>= bucket (elem-get sweep +sweep_buckets)) (setq done :t))
					(:t (defq pairs (elem-get (get :buckets held) bucket) spared (elem-get sweep +sweep_spared)
							drop (list) i 0)
						;a bucket is a list of name and folder after name and folder
						(while (< i (length pairs))
							(defq name (elem-get pairs i))
							(unless (or (. live :find name) (. spared :find name)) (push drop name))
							(setq i (+ i 2)))
						(each (# (if (store-block-drop store %0)
								(elem-set sweep +sweep_gone (inc (elem-get sweep +sweep_gone))))) drop)
						(elem-set sweep +sweep_bucket (inc bucket)))))))
	(exfat-end vol)
	(not done))

(defun store-sweep-busy? (store)
	; (store-sweep-busy? store) -> :nil | :t
	(if (get :sweep store) :t))

(defun store-sweep (store)
	; (store-sweep store) -> num
	;the blocks that no object is made of are let go of, how many, all at
	;once, (store-sweep-step). Not while an object is half written: its
	;blocks are kept before its path is set
	(store-sweep-begin store)
	(while (store-sweep-step store))
	(defq gone (store-sweep-end store))
	(store-plan-free store)
	gone)

(defun store-check-begin (store &optional mend)
	; (store-check-begin store [mend])
	;a check of every block on the volume, a step at a time,
	;(store-check-step). One under way is let go of
	(def store :check (list
		(map (# (cat "blocks/" (first %0))) (filter (const second) (ifn (exfat-list (get :vol store) "blocks") '())))
		0 '() "" 0 mend (list))))

(defun store-check-step (store &optional until)
	; (store-check-step store [until]) -> :nil | :t
	;more of a check, till it is time until, if there is one. :t if there
	;is more to do. A folder of blocks at a time, then each of its blocks
	;read: one whose data is not what its name says, or that is not known
	;to be kept, is wrong, and with mend let go of. One let go of since its
	;folder was listed is not
	(defq check (get :check store) done (not check) vol (get :vol store) once :t)
	(exfat-begin vol)
	;one thing at least, though it be time
	(while (and (not done) (or once (not until) (< (pii-time) until)))
		(setq once :nil)
		(task-breathe)
		(cond
			;of the folder at hand, the next of its blocks
			((< (defq next (elem-get check +check_next)) (length (defq files (elem-get check +check_files))))
				(elem-set check +check_next (inc next))
				(defq file (elem-get files next) name (hex-decode (cat (elem-get check +check_prefix) (last (split file "/")))))
				(when (and (not (store-block-get store name)) (exfat-find vol file))
					(push (elem-get check +check_bad) name)
					(when (elem-get check +check_mend)
						(if (store-block-has? store name) (store-block-drop store name) (exfat-delete vol file)))))
			;the next folder, the blocks in it
			((< (defq at (elem-get check +check_at)) (length (defq folders (elem-get check +check_folders))))
				(elem-set check +check_at (inc at))
				(defq folder (elem-get folders at) part (last (split folder "/")))
				(elem-set check +check_prefix (if (starts-with "w" part) "" part))
				(elem-set check +check_files (map (# (cat folder "/" (first %0)))
					(filter (# (not (second %0))) (ifn (exfat-list vol folder) '()))))
				(elem-set check +check_next 0))
			(:t (setq done :t))))
	(exfat-end vol)
	(not done))

(defun store-check-end (store)
	; (store-check-end store) -> :nil | (name ...)
	;a check is over, the blocks it found wrong
	(when (defq check (get :check store))
		(def store :check :nil)
		(elem-get check +check_bad)))

(defun store-check-busy? (store)
	; (store-check-busy? store) -> :nil | :t
	(if (get :check store) :t))

(defun store-check (store &optional mend)
	; (store-check store [mend]) -> (name ...)
	;the blocks kept here that are not what their names say, gone wrong
	;on the disk, all at once, (store-check-step). With mend they are let
	;go of, to be had again from another member that has them right
	(store-check-begin store mend)
	(while (store-check-step store))
	(store-check-end store))

(defun store-pin (store prefix &optional off)
	; (store-pin store prefix [off]) -> store
	;this member holds all of every object whose path begins so, wherever
	;else it is kept, and does not let go of it. With off it no longer
	;does
	(store-plan-forget store)
	(def store :pins (if off (filter (# (nql %0 prefix)) (get :pins store))
			(sort (if (find prefix (get :pins store)) (get :pins store) (cat (get :pins store) (list prefix))))))
	;and it is told to the others, with the path map: a count that this
	;member alone adds to, so what it said last is known to be the last
	(defq me (get :member store) was (. (get :pinned store) :find me))
	(. (get :pinned store) :insert me (cat (list (inc (if was (first was) 0))) (get :pins store)))
	(store-save store))

(defun store-pinned-take (store lines &optional later)
	; (store-pinned-take store lines [later]) -> :nil | :t
	;what another member says is pinned, taken in and kept
	(when (store-pinned-read store lines)
		(if later (store-later store) (store-save store))
		:t))

(defun store-pinned-by (store name)
	; (store-pinned-by store path) -> (member ...)
	;the members that hold all of the object of that path, as far as is
	;known here: it is under what they have pinned. Not one that is retired
	(defq out (list) retired (get :retired store))
	(. (get :pinned store) :each (lambda (member row)
			(and (not (find member retired)) (some! (# (starts-with %0 name)) (list row) :nil 1 -1) (push out member))))
	(sort out))

(defun store-pins-missing (store)
	; (store-pins-missing store) -> (name ...)
	;the blocks of what is pinned that are not kept here yet, in hex.
	;None, and what is pinned is all here: the machine can be taken away
	(defq out (list))
	(each (lambda (prefix)
			(. (second (store-wanted store prefix)) :each (# (unless (find %0 out) (push out %0)))))
		(get :pins store))
	(sort out))

(defun store-info (store)
	; (store-info store) -> (objects blocks free)
	;how many objects, how many blocks kept, and the room left in bytes
	;counted, not listed and put in order to be counted: it is asked often
	(list (get :objects store) (get :blocks store) (exfat-free (get :vol store))))

;module
(export-symbols '(store-make store-cluster-shift store-open store-close store-resize store-save
		store-save-begin store-save-step store-save-finish store-save-busy?
		store-members store-join store-most? store-other-name store-keeps store-meet store-digest
		store-entries store-holders store-rank store-seen store-share store-share-now store-plan-step store-plan-busy? store-plan-forget store-since store-at store-later
		store-block-put store-block-get store-block-has? store-block-drop store-blocks store-held store-block-file +store_folder_blocks
		store-cut store-manifest store-manifest-text store-tree-text store-manifest-read store-manifest-make store-manifest-walk
		store-find store-stat store-now store-names
		store-commit store-commit-root store-put store-delete store-rename store-copies store-get store-read store-fold store-walk store-list
		store-wanted store-sweep store-sweep-begin store-sweep-step store-sweep-end store-sweep-busy? store-check store-check-begin store-check-step store-check-end store-check-busy? store-pin store-pinned? store-pins-missing store-pinned-lines store-pinned-take store-pinned-by store-info
		store-vv-bump store-vv-cmp store-vv-merge store-vv-count store-vv-total store-vv-text store-vv-read
		store-entry-line store-entry-read store-journal-write
		store-snapshot store-snapshots store-restore store-snapshot-drop store-snapshot-name? +store_snapshots
		store-snap-begin store-snap-step store-snap-end store-sets
		+store_block_size +store_copies +store_manifest_names +store_entry_path +store_entry_hash +store_entry_bytes
		+store_entry_vv +store_entry_writer +store_entry_seen +store_entry_deleted +store_entry_copies))
(env-pop)
