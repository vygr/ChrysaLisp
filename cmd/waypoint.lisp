(import "lib/task/options.inc")
(import "lib/files/sync.inc")
(import "lib/streams/deflate.inc")
(import "lib/files/files.inc")

(defq usage `(
(("-h" "--help")
"Usage: waypoint [options]

    options:
        -h --help: this help info.
        -c --check: say where the tree is, and change nothing.

    Note the waypoint this machine's tree is at, the file waypoint at
    its root: the commit git has it at, when that was made, read from
    .git, and the top of its tree of hashes. Run it when the tree is
    exactly a commit of master or of a release, after a git pull; it is
    not noted if it is not.

    Only a tree that is exactly at its waypoint takes part in the herd,
    a sync to or from a machine that is not one of its own: a tree with
    a change of its own since is not, and nothing is pushed to it or
    taken from it. Pull and note the waypoint again and it is back.
    lib/files/sync.inc, Who takes a sync.

    It is exactly the commit if git's index is the commit's tree, each
    file is the size, time and mode the index has, and there is no file
    git does not know of and is not told to leave out. A file only
    touched is taken as changed till git status has looked at it.

    If this machine takes a sync, sync -a, the waypoint is offered to
    the others that do, and goes round the herd by itself.

    With -c, the waypoint it was last at and if it is still exactly that.")
(("-c" "--check") ,(opt-flag 'opt_c))
))

;the ends of git's files, a line's end and spaces, and how long the name
;of an object is, in bytes and written in hex
(defq +git_space (char-class " \t\n\r") +git_sha_size 20)
(defq +git_hex_size (* +git_sha_size 2))

;the kinds of an entry of a pack, git's own numbers: an object whole, or
;the changes to another, that one by how far back it is or by its name.
;An entry's first byte has its kind in 3 bits, over the 4 low ones of its size
(enums +git_kind 0
	(enum none)
	(group whole (enum commit tree blob tag))
	(enum spare ofs_delta ref_delta))
(defq +git_kind_shift 4 +git_kind_mask 7)

;a size is written 7 bits to a byte, and a bit that says there is more
(defq +git_more 0x80 +git_low 0x7f)

;what an instruction of a delta is: a copy from the base, and which bytes
;of where it is from and of how long it is are there; with no copy, how
;many bytes of its own follow. A copy of no length is of +git_copy_most
(bits +git_delta 0
	(bit from0 from1 from2 from3 size0 size1 size2 copy))
(defq +git_copy_most 0x10000)

;a pack's index, version 2: how many names there are to each first byte,
;then the names, then the sum of each, then the offset of each. So one of
;the lists starts, for each of the names, as far on as its field is in
;+git_idx_row. After them all are the offsets too big for 31 bits, the
;offset of one of those its place there and +git_idx_big
(structure +git_idx 0
	(uint magic version)
	(struct fanout (* 256 +int_size))
	(offset names))
(structure +git_idx_row 0
	(struct sha +git_sha_size)
	(uint sum offset))
(defq +git_idx_big 0x80000000)

;the index of the tree, .git/index, its head and then its entries: the
;times, the device, the inode, the mode, the owner, the size, the name of
;its blob, its flags, and its path. One that is extended, version 3, has
;another ushort of flags before the path
(structure +git_index 0
	(struct magic +int_size)
	(uint version count))
(structure +git_entry 0
	(uint ctime ctime_ns mtime mtime_ns device inode mode owner group bytes)
	(struct sha +git_sha_size)
	(ushort flags)
	(offset path))
(defq +git_entry_extended 0x4000 +git_entry_stage_shift 12 +git_entry_stage_mask 3
	;each entry is a whole number of these, with a 0 at least
	+git_entry_align 8)

(defun git-commit ()
	; (git-commit) -> :nil | commit
	;the commit git has the tree at: the one its HEAD names, by its ref, as
	;a file of its own or in the packed refs, or HEAD itself
	(when (defq head (load ".git/HEAD"))
		(setq head (trim head +git_space))
		(cond
			((starts-with "ref: " head)
				(defq ref (slice head 5 -1))
				(cond
					((defq one (load (cat ".git/" ref))) (trim one +git_space))
					((some (lambda (line)
								(defq parts (split line " "))
								(and (= (length parts) 2) (eql (second parts) ref) (first parts)))
							(split (ifn (load ".git/packed-refs") "") "\n")))))
			((= (length head) +git_hex_size) head))))

;the objects of git, read for the time of a commit. An object is a file of
;its own, loose, or in a pack, found by the pack's index; one in a pack may
;be a delta, the changes to another

(defq *idxs* :nil)

(defun git-unzip (stream)
	; (git-unzip stream) -> :nil | str
	;the zlib stream that is next in stream, unpacked
	(defq out (string-stream (cat "")))
	(if (inflate-decompress stream out :t) (str out)))

(defun git-loose (sha)
	; (git-loose sha) -> :nil | (type data)
	(and (defq z (load (cat ".git/objects/" (slice sha 0 2) "/" (slice sha 2 -1))))
		(defq raw (git-unzip (string-stream z)))
		(list (slice raw 0 (find " " raw)) (slice raw (inc (find "\x00" raw)) -1))))

(defun git-idx-find (idx sha)
	; (git-idx-find idx sha) -> :nil | offset
	;where in its pack an object is, by a pack index of version 2: the count
	;of names to each first byte, the names in order, their sums, their
	;offsets, and the offsets too big for 31 bits
	(defq b (str-to-num (cat "0x" (slice sha 0 2))) n (code-be idx +int_size (- +git_idx_names +int_size))
		lo (if (= b 0) 0 (code-be idx +int_size (+ +git_idx_fanout (* +int_size (dec b)))))
		hi (code-be idx +int_size (+ +git_idx_fanout (* +int_size b))) at :nil)
	(while (and (not at) (< lo hi))
		(defq mid (/ (+ lo hi) 2) i (+ +git_idx_names (* mid +git_sha_size))
			c (cmp (hex-encode (slice idx i (+ i +git_sha_size))) sha))
		(cond
			((= c 0) (setq at mid))
			((< c 0) (setq lo (inc mid)))
			((setq hi mid))))
	(when at
		(defq o (code-be idx +int_size (+ +git_idx_names (* n +git_idx_row_offset) (* at +int_size))))
		(if (bits? o +git_idx_big)
			(code-be idx +long_size (+ +git_idx_names (* n +git_idx_row_size) (* +long_size (logand o (const (dec +git_idx_big))))))
			o)))

(defun git-delta-size (d i)
	; (git-delta-size data index) -> (num index)
	(defq n 0 shift 0 b +git_more)
	(while (bits? b +git_more)
		(setq b (code d 1 i) i (inc i) n (logior n (<< (logand b +git_low) shift)) shift (+ shift 7)))
	(list n i))

(defun git-delta-apply (base d)
	; (git-delta-apply base delta) -> str
	;a delta's copies from base and its own bytes, after the sizes of the
	;base and of what it makes
	(bind '(& i) (git-delta-size d 0))
	(bind '(& i) (git-delta-size d i))
	(defq out (list))
	(while (< i (length d))
		(defq op (code d 1 i) i (inc i))
		(cond
			((bits? op +git_delta_copy)
				(defq off 0 size 0)
				(each (lambda (k)
						(when (bits? op (<< +git_delta_from0 k))
							(setq off (logior off (<< (code d 1 i) (* 8 k))) i (inc i)))) '(0 1 2 3))
				(each (lambda (k)
						(when (bits? op (<< +git_delta_size0 k))
							(setq size (logior size (<< (code d 1 i) (* 8 k))) i (inc i)))) '(0 1 2))
				(push out (slice base off (+ off (if (= size 0) +git_copy_most size)))))
			((> op 0)
				(push out (slice d i (+ i op)))
				(setq i (+ i op)))))
	(apply (const cat) out))

(defun git-pack-entry (pack at)
	; (git-pack-entry pack offset) -> :nil | (kind data [base])
	;the entry at offset in a pack: its kind and size, then it zipped. A
	;whole object is its kind, one of +git_kind_whole, and its bytes. A
	;delta is +git_kind_ofs_delta and the offset of its base, so far back
	;in the pack, or +git_kind_ref_delta and the name of its base, and the
	;changes to it
	(defq s (file-stream pack))
	(stream-seek s at +from_start)
	(defq b (read-char s) kind (logand (>> b +git_kind_shift) +git_kind_mask))
	(while (bits? b +git_more) (setq b (read-char s)))
	(cond
		((within kind +git_kind_whole) (if (defq data (git-unzip s)) (list kind data)))
		((= kind +git_kind_ofs_delta)
			(defq b (read-char s) n (logand b +git_low))
			(while (bits? b +git_more)
				(setq b (read-char s) n (logior (<< (inc n) 7) (logand b +git_low))))
			(if (defq delta (git-unzip s)) (list kind delta (- at n))))
		((= kind +git_kind_ref_delta)
			(defq sha (hex-encode (read-blk s +git_sha_size)))
			(if (defq delta (git-unzip s)) (list kind delta sha)))))

(defun git-find (sha)
	; (git-find sha) -> :nil | (:loose (type data)) | (:pack pack offset)
	(setq sha (to-upper sha))
	(unless *idxs*
		(setq *idxs* (map (# (list (cat (slice %0 0 -5) ".pack") (load %0))) (files-all ".git/objects/pack" '(".idx")))))
	(cond
		((defq obj (git-loose (to-lower sha))) (list :loose obj))
		((some (lambda ((pack idx)) (if (defq at (git-idx-find idx sha)) (list :pack pack at))) *idxs*))))

(defun git-object (sha)
	; (git-object sha) -> :nil | (type data)
	;an object of git by its name, loose or in a pack. One in a pack may be
	;a delta of another, which may be a delta of another: the deltas are
	;gathered back to a whole object, then put on it, the last first
	(defq deltas (list) obj :nil where (git-find sha))
	(while (and where (not obj))
		(cond
			((eql (first where) :loose) (setq obj (second where)))
			((defq entry (git-pack-entry (second where) (third where)))
				(bind '(kind data &optional base) entry)
				(cond
					((= kind +git_kind_ofs_delta) (push deltas data) (setq where (list :pack (second where) base)))
					((= kind +git_kind_ref_delta) (push deltas data) (setq where (git-find base)))
					((setq obj (list (elem-get '("" "commit" "tree" "blob" "tag") kind) data)))))
			((setq where :nil))))
	(when obj
		(defq data (second obj))
		(while (defq delta (pop deltas)) (setq data (git-delta-apply data delta)))
		(list (first obj) data)))

;is the tree exactly the commit ? As git status first looks: what git's
;index has is what the commit's tree has, nothing added to it or taken out;
;each file is the size and time and mode the index has for it; and there
;is no file git does not know of and is not told to leave out

(defun git-index ()
	; (git-index) -> :nil | str | ((path sha mode size mtime) ...)
	;the entries of .git/index, of version 2 or 3: a name of what is wrong if
	;it can not be read, or a merge is not finished
	(defq idx (load ".git/index") out (list) why :nil)
	(cond
		((nand idx (> (length idx) +git_index_size)
				(eql (slice idx +git_index_magic +git_index_version) "DIRC")) "no index of git can be read")
		((not (<= 2 (defq version (code-be idx +int_size +git_index_version)) 3)) (cat "the index of git is of version " (str version) ", which is not read"))
		(:t (defq i +git_index_size)
			(times (code-be idx +int_size +git_index_count)
				(unless why
					(defq flags (code-be idx +short_size (+ i +git_entry_flags))
						start (+ i +git_entry_path (if (bits? flags +git_entry_extended) +short_size 0))
						end (find "\x00" idx start))
					(if (/= (logand (>> flags +git_entry_stage_shift) +git_entry_stage_mask) 0) (setq why "a merge is not finished"))
					(push out (list (slice idx start end) (hex-encode (slice idx (+ i +git_entry_sha) (+ i +git_entry_flags)))
							(code-be idx +int_size (+ i +git_entry_mode)) (code-be idx +int_size (+ i +git_entry_bytes))
							(code-be idx +int_size (+ i +git_entry_mtime))))
					(setq i (+ i (logand (+ (- end i) +git_entry_align) (neg +git_entry_align))))))
			(ifn why out))))

(defun git-tree-files (sha)
	; (git-tree-files sha) -> :nil | ((path sha) ...)
	;every file of a tree of git, the trees in it gone into, a tree's entry
	;its mode, its name, a 0 and the name of its object, +git_sha_size bytes
	(defq out (list) todo (list (list "" sha)) bad :nil)
	(while (and (not bad) (defq job (pop todo)))
		(bind '(pre tsha) job)
		(cond
			((and (defq obj (git-object tsha)) (eql (first obj) "tree"))
				(defq data (second obj) i 0)
				(while (< i (length data))
					(defq sp (find " " data i) nul (find "\x00" data sp)
						name (cat pre (slice data (inc sp) nul))
						osha (hex-encode (slice data (inc nul) (+ nul 1 +git_sha_size))))
					(if (eql (slice data i sp) "40000")
						(push todo (list (cat name "/") osha))
						(push out (list name osha)))
					(setq i (+ nul 1 +git_sha_size))))
			((setq bad :t))))
	(unless bad out))

(defun git-dirty (commit)
	; (git-dirty commit) -> :nil | str
	;:nil if the tree is exactly that commit, or what is not
	(defq entries (git-index) obj (git-object commit))
	(cond
		((str? entries) entries)
		((nand obj (eql (first obj) "commit") (starts-with "tree " (second obj)))
			(cat "the commit " commit " can not be read from .git"))
		((not (defq files (git-tree-files (to-upper (slice (second obj) 5 (+ 5 +git_hex_size))))))
			"the tree of the commit can not be read from .git")
		(:t (defq staged (Fmap 101) why :nil)
			(each (lambda ((path sha)) (. staged :insert path sha)) files)
			(some (lambda ((path sha mode size mtime))
					(defq info (pii-fstat path) was (. staged :find path))
					(setq why (cond
							((not was) (cat path " is added, and not committed"))
							((nql was sha) (cat path " is changed, and not committed"))
							((not info) (cat path " is gone"))
							((or (/= (elem-get info +fstat_fsize) size) (/= (elem-get info +fstat_mtime) mtime))
								(cat path " is changed, or its time is: git status, then waypoint again"))
							((nql (bits? (elem-get info +fstat_mode) +file_mode_run) (bits? mode +file_mode_run))
								(cat path " is changed in who may run it")))))
				entries)
			(unless why
				(if (/= (length entries) (length files)) (setq why "a file of the commit is taken out, and not committed")))
			(unless why
				(defq known (Fset 101))
				(each (# (. known :insert (first %0))) entries)
				(if (defq extra (some (# (unless (. known :find %0) %0)) (sync-walk "." (sync-own-rules "."))))
					(setq why (cat extra " is not known to git"))))
			why)))

(defun git-commit-time (sha)
	; (git-commit-time sha) -> :nil | microseconds
	;when a commit was made, as its committer line says, seconds since 1970
	(and (defq obj (git-object sha)) (eql (first obj) "commit")
		(defq line (some (# (if (starts-with "committer " %0) %0)) (split (second obj) "\n")))
		(defq words (split line " ")) (>= (length words) 2)
		(* (str-to-num (elem-get words (- (length words) 2))) +second)))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq opt_c :nil args (options stdio usage)))
		(defq kept (sync-kept ".") top (sync-top "." kept)
			at (sync-waypoint "."))
		(cond
			(opt_c
				(cond
					((not at) (print "No waypoint noted, this tree takes no part in the herd."))
					((eql (third at) top)
						(print "At waypoint " (first at) ", exactly, it takes part in the herd."))
					(:t (print "Was at waypoint " (first at) ", changed since, it takes no part in the herd."))))
			((not (defq commit (git-commit)))
				(print "No commit to note, git has none here."))
			((defq why (git-dirty commit))
				(print "Not noted, the tree is not exactly the commit " commit ": " why "."))
			(:t (defq made (git-commit-time commit))
				(save (sync-waypoint-text commit (ifn made (pii-time)) top) "waypoint")
				(print "Waypoint " commit " noted, this tree takes part in the herd.")
				;this machine's sync, if it takes one, offers it to the herd
				(when (defq svc (some (# (if (eql (second %0) (hex-encode (system-id))) (first %0))) (sync-services)))
					(sync-tell svc (defq mbox (mail-mbox)) +sync_type_spread "")
					(and (defq reply (sync-hear mbox (const (* 5 +second)))) (= (first reply) 0)
						(print "It is offered to the herd.")))
				(unless made (print "The time of the commit could not be read from .git, the time now is kept in its place."))))))
