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
; keeps at most, if it says, the oldest first, a file read written again
; once an hour so those used stay.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/crypto/sha256.inc")
(import "service/lock/app.inc")

;module
(env-push)

;where what is made is kept, how long a file's hash is kept before it is
;trusted, as a file changed in the second it was hashed would keep its
;age, seconds, the bytes of a kept file's length, how long a file read is
;left before it is written again as used, seconds, and how much of the
;most is written by a node between trims of a folder
(defq +cache_root "cache/" +cache_settle 2 +cache_head 8 +cache_fresh 3600 +cache_trim 8)

;the hashes of the files of the node, (age hash), what is kept in its
;memory, and how much each app has written since its folder was trimmed,
;each made once for all the node's tasks
(unless (get '*cache_hashes* *root_env*) (def *root_env* '*cache_hashes* (Fmap 31)))
(unless (get '*cache_written* *root_env*) (def *root_env* '*cache_written* (Fmap 11)))
(unless (get '*cache_imports* *root_env*) (def *root_env* '*cache_imports* (Fmap 11)))
(unless (get '*cache_kept* *root_env*) (def *root_env* '*cache_kept* (Fmap 31)))

(defun cache-source (file)
	; (cache-source file) -> str
	;the hash of a file's text, kept till its age changes, and trusted only
	;of a file older than when it was hashed by +cache_settle
	(defq now (age file) kept (. *cache_hashes* :find file))
	(cond
		((and kept (= (first kept) now)) (second kept))
		(:t (defq hash (sha256 (ifn (load file) "")))
			(if (< now (- (/ (pii-time) 1000000) +cache_settle))
				(. *cache_hashes* :insert file (list now hash)))
			hash)))

(defun cache-uses (file text)
	; (cache-uses file text) -> paths
	;the files a file's text imports, the shaders it loads, and the
	;natives of the folder of one it binds them from, its lisp.vp, any
	;form so begun, a comment's too
	(reduce (lambda (out part)
			(cond
				((starts-with "import \q" part)
					(push out (path-to-absolute (first (split (slice part 8 -1) "\q")) file)))
				((starts-with "shader-load \q" part)
					(push out (path-to-absolute (first (split (slice part 13 -1) "\q")) file)))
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

(defun cache-trim (folder keep_most &optional spare)
	; (cache-trim folder keep_most [spare])
	;a folder's files over keep_most bytes in all let go of, the oldest
	;first, till they are three quarters of it, but spare, the file just
	;written: a file's age is in seconds, so many are as old as it
	(bind '(names kinds) (dir-list folder))
	(defq files (list) total 0)
	(each (lambda (name kind)
			(when (and (eql kind "f") (nql (defq path (cat folder "/" name)) spare) (defq at (pii-fstat path)))
				(setq total (+ total (second at)))
				(push files (list (first at) (second at) path))))
		names kinds)
	(when (> total keep_most)
		(defq want (/ (* keep_most 3) 4))
		(some (lambda ((& size path))
				(pii-remove path)
				(<= (setq total (- total size)) want))
			(sort files (# (- (first %0) (first %1)))))))

(defun cache-made (app what sources make &optional keep_most)
	; (cache-made app what sources make [keep_most]) -> str
	;the bytes of a thing an app makes, kept under cache/ and the app's
	;name, "space": what it is, a str, sources the files whose code makes
	;it, and make, a function of none, that makes the bytes if they are
	;not kept or are of other sources; keep_most the bytes the app keeps,
	;all if not said
	(defq folder (cat +cache_root app) file (cat folder "/" (cache-key what sources)))
	(cond
		((defq data (cache-read file))
			;one used and not written for a while written again, so the
			;oldest are those least used
			(and keep_most (< (age file) (- (/ (pii-time) 1000000) +cache_fresh))
				(with-lock folder (save (cat (char (length data) +cache_head) data) file)))
			data)
		(:t (defq data (make))
			(with-lock folder
				(unless (cache-read file)
					(save (cat (char (length data) +cache_head) data) file)
					(when keep_most
						(defq written (+ (ifn (. *cache_written* :find app) 0) (length data)))
						(when (> written (/ keep_most +cache_trim))
							(cache-trim folder keep_most file)
							(setq written 0))
						(. *cache_written* :insert app written))))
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
(export-symbols '(cache-made cache-kept cache-find cache-keep cache-flush cache-key cache-source cache-read cache-trim cache-imports))
(env-pop)
