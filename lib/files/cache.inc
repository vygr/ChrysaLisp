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
; it is read, is made again. Two nodes making the one thing make the same
; bytes, so a second write of it harms nothing.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/crypto/sha256.inc")

;module
(env-push)

;where what is made is kept, how long a file's hash is kept before it is
;trusted, as a file changed in the second it was hashed would keep its
;age, seconds, and the bytes of a kept file's length
(defq +cache_root "cache/" +cache_settle 2 +cache_head 8)

;the hashes of the files of the node, (age hash), and what is kept in its
;memory, each made once for all the node's tasks
(unless (get '*cache_hashes* *root_env*) (def *root_env* '*cache_hashes* (Fmap 31)))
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

(defun cache-key (what sources)
	; (cache-key what sources) -> str
	;the name of a thing made, by what it is and the text of its sources,
	;hex
	(hex-encode (sha256 (apply (const cat) (push (map (const cache-source) sources) what)))))

(defun cache-made (app what sources make)
	; (cache-made app what sources make) -> str
	;the bytes of a thing an app makes, kept under cache/ and the app's
	;name, "space": what it is, a str, sources the files whose
	;code makes it, and make, a function of none, that makes the bytes
	;if they are not kept or are of other sources
	(defq file (cat +cache_root app "/" (cache-key what sources)))
	(cond
		((and (defq data (load file)) (>= (length data) +cache_head)
				(= (get-long data 0) (- (length data) +cache_head)))
			(slice data +cache_head -1))
		(:t (defq data (make))
			(save (cat (char (length data) +cache_head) data) file)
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
(export-symbols '(cache-made cache-kept cache-find cache-keep cache-flush cache-key cache-source))
(env-pop)
