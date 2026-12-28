;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What an app makes at run time and keeps, so it is made the once. Kept by
; content: what it is and the text of the files whose code makes it, so a
; change to that code finds nothing kept and it is made again, never stale,
; and nothing is cleared by hand.
;
; Two places: on disk, under the tree's cache/ and the app's name,
; cache/space/, a file of the bytes made, for every run after
; and every node, (cache-made); and in this node's memory, an object made,
; shared by every app of the node while one of them holds it, (cache-kept),
; or (cache-find) and (cache-keep) of one made elsewhere, let go of by
; (cache-flush). What is fetched is kept under downloads/, the
; same way by the app, (url-kept-path) of lib/net/url.inc.
;
; A file is its length then its bytes: one that is short, half written as
; it is read, is taken for none. A thing is made with no lock held, so the
; children of a farm make theirs side by side, and written under the lock
; of the app's folder, service/lock, looked for again first, so it is
; written the once; and the folder is trimmed under it to what the app
; keeps at most, the least lately used first, or by a rule of the app's.
; A file read is written again if it was last written more than
; *cache_fresh* seconds before, so its time is when it was last used, and
; what an app uses each run, where it was last, is the last let go of: by
; the time it was made, what is made first, near where it starts, went
; first. A file's name is the key and what it is, (cache-file), so a rule
; knows what each is. Every app that keeps files under cache/ says how
; much it keeps: one that did not, and one whose nodes each wrote too
; little to be trimmed, had come to 1.7 GB.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././crypto/sha256.inc")
(import "service/lock/app.inc")

;module
(env-push)

;where what is made is kept, how long a file's hash is kept before it is
;trusted, as a file changed in the second it was hashed would keep its
;age, seconds, the bytes of a kept file's length, and the part of the
;most a trim leaves free, a quarter, which the nodes of the machine share
;between trims
(defq +cache_root "cache/" +cache_settle 2 +cache_head 8 +cache_trim 4 +cache_what 48)

;the hashes of the files of the node, (age hash), what is kept in its
;memory, and how much each app has written since this node last trimmed
;its folder, none before its first write, each made once for all the
;node's tasks
(unless (get '*cache_hashes* *root_env*) (def *root_env* '*cache_hashes* (Fmap 31)))
(unless (get '*cache_written* *root_env*) (def *root_env* '*cache_written* (Fmap 11)))
(unless (get '*cache_imports* *root_env*) (def *root_env* '*cache_imports* (Fmap 11)))
(unless (get '*cache_kept* *root_env*) (def *root_env* '*cache_kept* (Fmap 31)))
;how old a file read is, seconds, before it is written again, so its time
;is when it was last used
(unless (get '*cache_fresh* *root_env*) (def *root_env* '*cache_fresh* 600))

(defun cache-source (file)
	; (cache-source file) -> str
	;the hash of a file's text, kept till its age changes, and trusted only
	;of a file older than when it was hashed by +cache_settle
	(defq now (age file) kept (. *cache_hashes* :find file))
	(cond
		((and kept (= (first kept) now)) (second kept))
		(:t (defq hash (sha256 (ifn (load file) "")))
			(if (< now (- (/ (pii-time) +second) +cache_settle))
				(. *cache_hashes* :insert file (list now hash)))
			hash)))

(defun cache-uses (file text)
	; (cache-uses file text) -> paths
	;the files a file's text imports, the shaders it loads, the fields
	;among them, and the natives of the folder of one it binds them from,
	;its lisp.vp, any form so begun, a comment's too
	(reduce (lambda (out part)
			(cond
				((starts-with "import \q" part)
					(push out (path-to-absolute (first (split (slice part 8 -1) "\q")) file)))
				((starts-with "shader-load \q" part)
					(push out (path-to-absolute (first (split (slice part 13 -1) "\q")) file)))
				;a shader's text, taken to be made one of several
				((starts-with "shader-text \q" part)
					(push out (path-to-absolute (first (split (slice part 13 -1) "\q")) file)))
				;a field of lib/mesh/field.inc, a shader too
				((starts-with "field-load \q" part)
					(push out (path-to-absolute (first (split (slice part 12 -1) "\q")) file)))
				((starts-with "path-to-absolute \q" part)
					(push out (cat (path-dir file) "/lisp.vp"))))
			out)
		(split text "(") (list)))

(defun cache-imports (file)
	; (cache-imports file) -> paths
	;a file and all it imports, on through what those import, the shaders
	;they load and the natives they bind: the sources of what a file's
	;code makes. Kept by
	;the node while none of them has changed its age
	(defq kept (. *cache_imports* :find file))
	(or (and kept (every (lambda (f a) (= (age f) a)) (first kept) (second kept)) (first kept))
		(progn
			(defq files (list) todo (list file))
			(while (defq f (pop todo))
				(and (not (find f files)) (defq text (load f))
					(push files f)
					(each (# (push todo %0)) (cache-uses f text))))
			(. *cache_imports* :insert file (list files (map (const age) files)))
			files)))

(defun cache-key (what sources)
	; (cache-key what sources) -> str
	;the name of a thing made, by what it is and the text of its sources,
	;hex
	(hex-encode (sha256 (apply (const cat) (push (map (const cache-source) sources) what)))))

(defun cache-read (file)
	; (cache-read file) -> :nil | str
	;the bytes kept in a file, if it is whole
	(and (defq data (load file)) (>= (length data) +cache_head)
		(= (get-long data 0) (- (length data) +cache_head))
		(slice data +cache_head -1)))

(defun cache-what (name)
	; (cache-what name) -> str
	;what a kept file is, by its name, (cache-file): the part after its
	;key, or all of a name of no key
	(if (and (> (length name) 65) (eql (elem-get name 64) "-")) (slice name 65 -1) name))

(defun cache-trim (folder keep_most &optional spare rank)
	; (cache-trim folder keep_most [spare rank])
	;a folder's files over keep_most bytes in all let go of till they are
	;three quarters of it, but spare, the file just written: the least by
	;rank first, a function (what time size) -> num, what a file is,
	;(cache-what), and when it was last written, seconds, and its size,
	;by default its time, the least lately used first; a file's time is in
	;seconds, so many are as old as it. The folder with or without a / on
	;its end
	(if (ends-with "/" folder) (setq folder (slice folder 0 -2)))
	(bind '(names kinds) (dir-list folder))
	(defq files (list) total 0)
	(each (lambda (name kind)
			(when (and (eql kind "f") (nql (defq path (cat folder "/" name)) spare) (defq at (pii-fstat path)))
				(enum-bind +fstat at mtime fsize)
				(setq total (+ total fsize))
				(push files (list (if rank (rank (cache-what name) mtime fsize) mtime) fsize path))))
		names kinds)
	(when (> total keep_most)
		(defq want (/ (* keep_most 3) 4))
		(some (lambda ((& size path))
				(pii-remove path)
				(<= (setq total (- total size)) want))
			(sort files (# (- (first %0) (first %1)))))))

(defun cache-file (app what sources)
	; (cache-file app what sources) -> path
	;the file a thing is kept in: its key, (cache-key), then what it is,
	;each letter and digit of the first +cache_what of it, any other a _
	(defq name (apply (const cat) (map! (# (if (or (<= (code "a") (code %0) (code "z")) (<= (code "A") (code %0) (code "Z"))
			(<= (code "0") (code %0) (code "9"))) %0 "_")) (list what) 0 (min (length what) +cache_what))))
	(cat +cache_root app "/" (cache-key what sources) "-" name))

(defun cache-used (folder file data)
	; (cache-used folder file data)
	;a file read written again, under the lock of its folder, if it was
	;last written more than *cache_fresh* seconds ago, so its time is when
	;it was last used
	(when (< (age file) (- (/ (pii-time) +second) *cache_fresh*))
		(with-lock folder (save (cat (char (length data) +cache_head) data) file))))

(defun cache-made (app what sources make keep_most &optional rank)
	; (cache-made app what sources make keep_most [rank]) -> str
	;the bytes of a thing an app makes, kept under cache/ and the app's
	;name, "space": what it is, a str, sources the files whose code makes
	;it, and make, a function of none, that makes the bytes if they are
	;not kept or are of other sources; keep_most the bytes the app keeps
	;there, the same at every call of the app. A node trims the folder at
	;its first write, and again after it has written its share of the
	;quarter a trim leaves free, so all the nodes of the machine together
	;take it no further than its most. It was each node's eighth of the
	;most, counted from the node's start: nodes that each wrote less in a
	;run never trimmed, and 16 of them could take it to three times it. A
	;file read is written again if it is not fresh, (cache-used), and the
	;folder trimmed by rank if given, (cache-trim), the same at every call
	(defq folder (cat +cache_root app) file (cache-file app what sources))
	(cond
		((defq data (cache-read file)) (cache-used folder file data) data)
		(:t (defq data (make))
			(with-lock folder
				(unless (cache-read file)
					(save (cat (char (length data) +cache_head) data) file)
					(defq written (. *cache_written* :find app))
					(. *cache_written* :insert app
						(cond
							((and written (<= (setq written (+ written (length data)))
									(/ keep_most (* +cache_trim (length (lisp-nodes :t))))))
								written)
							(:t (cache-trim folder keep_most file rank) 0)))))
			data)))

(defun cache-find (what sources)
	; (cache-find what sources) -> :nil | obj
	;a thing kept in this node's memory, for all its tasks: what it is, a
	;str, and sources the files whose code made it
	(. *cache_kept* :find (cache-key what sources)))

(defun cache-keep (what sources obj)
	; (cache-keep what sources obj) -> obj
	;a thing made kept in this node's memory, while one of its tasks holds it
	(. *cache_kept* :insert (cache-key what sources) obj)
	obj)

(defun cache-kept (what sources make)
	; (cache-kept what sources make) -> obj
	;a thing kept in this node's memory, or made and kept: make, a
	;function of none, that makes it
	(ifn (cache-find what sources) (cache-keep what sources (make))))

(defun cache-flush ()
	; (cache-flush)
	;the things kept in this node's memory that nothing else holds let go
	;of: those held as often as a thing put in for the walk, held by the
	;map alone, its count what the map and the walk hold of each
	(. *cache_kept* :insert "" (list))
	(defq drop (list) alone 0)
	(. *cache_kept* :each (lambda (key val) (if (eql key "") (setq alone (getf val +obj_count 0)))))
	(. *cache_kept* :each (lambda (key val) (if (<= (getf val +obj_count 0) alone) (push drop key))))
	(each (# (. *cache_kept* :erase %0)) drop))

;module
(export-symbols '(cache-made cache-kept cache-find cache-keep cache-flush cache-key cache-source cache-read cache-trim cache-imports
	cache-file cache-what))
(env-pop)
