;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Where Low Water's maps, words and music come from and are kept, and the
; job and the answer of the child that fetches them, fetch_child.lisp:
; Anthony Green's own project on GitHub, at one commit of it, each file
; known by its hash, kept in the tree's downloads/low_water/, the once.
;
; They are his, GPL-3.0-or-later. None of them is in this tree.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/jobs.inc")
(import "lib/net/url.inc")

(defq +fetch_from (cat "https://raw.githubusercontent.com/atgreen/low-water/"
		"efa1b17af17e946b2752586b0cbee872bd9bd1f5/")
	+fetch_folder "downloads/low_water"
	;a file of it, its path there and its sha256
	+fetch_game ''("src/game.lisp" "28e8b91ae7cd6656124100f8395c410966e139be24c4f5809588c297e5e04136")
	+fetch_music ''("assets/music/mission-exploration.wav" "c00d89a21cdf6ba830232235b50a7a3e46ba1424890c503602330beb57acc0da"))

;the job, a file's hash, 64 letters, and its path, and the answer, why it
;was not kept, or nothing if it was
(defq +fetch_hash_size 64)
(structure +fetch_ask +job_size
	(struct hash +fetch_hash_size)
	(offset name))

(structure +fetch_told +job_reply_size
	(offset why))

(defun fetch-path (file)
	; (fetch-path (name hash)) -> path
	;where a file is kept: one of Lisp as a .txt, as it is not ours to run,
	;nor for (check) and the like to take for a source file of the tree
	(defq path (url-kept-path +fetch_folder (cat +fetch_from (first file))))
	(if (ends-with ".lisp" path) (cat path ".txt") path))

(defun fetch-kept? (file)
	; (fetch-kept? file) -> :t | :nil
	;has it been fetched: it has its name only once it is whole
	(> (age (fetch-path file)) 0))

(defun fetch-job (file)
	; (fetch-job file) -> job
	(cat (str-alloc +job_size) (second file) (first file)))
