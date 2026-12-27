;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the brains of Robots' crew, a file each, (nn-save)'s with some notes on it:
; those of the game, one for each of the crew, that go with it; those the
; training offers, ./train.lisp, the best it has of each; and the user's bench,
; as many as they like. Which of them are in the game, and which of the crew are
; in the squad and which are left out of it, is the user's to say, in the Telemetry app, so nothing here loads a robot or a view.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/tree.inc")
(import "./crew.inc")

;a brain as its file has it: how many turns it learnt for, what it was worth in
;its exams, a hundred thousand all, and who it is from, each :nil if it is not known
(enums +brain 0
	(enum tag description kind params learnt worth from))
;one that is listed: whose it is, a +crew, its file, which it is of all there
;are, a hash of its numbers, and its notes
(enums +kept 0
	(enum who file hash learnt worth from))

;where those of the game are, and those of the training
(defq +brains_game "apps/demos/robots/nets/" +brains_new "cache/robots/new/" +brains_new_from "your training"
	;who is in the squad, their names, a file of the bench's folder
	+brains_squad "squad.tre"
	;each file read, by its path, (stamp kept), read again only when it changes
	*brains_read* (Fmap 31))

;module
(env-push)

(defun brain-file (who &optional folder)
	; (brain-file who [folder]) -> path
	;where the brain of one of the crew is, of those of the game, or of a folder
	(cat (ifn folder +brains_game) (first (elem-get +crew_frames who)) ".tre"))

(defun brain-read (file)
	; (brain-read file) -> :nil | brain
	;a +brain, whatever notes its file has
	(when (defq stream (file-stream file))
		(defq brain (catch (tree-load stream) (list)))
		(and (list? brain) (> (length brain) +brain_params) (eql (first brain) :nn)
			(slice (cat brain (map (const (lambda (&ignore) :nil)) +crew_frames)) 0 +brain_size))))

(defun brain-write (file brain)
	; (brain-write file brain)
	;there under its name only once it is whole
	(defq made (cat file ".new"))
	(tree-save (file-stream made +file_open_write) brain)
	(pii-rename made file))

(defun brain-listed (who file)
	; (brain-listed who file) -> :nil | (who file hash learnt worth from)
	;one there is as it is listed, a +kept, its file read only if it has changed
	(defq stamp (str (pii-fstat file)) had (. *brains_read* :find file))
	(cond
		((= (age file) 0) :nil)
		((and had (eql (first had) stamp)) (second had))
		((defq brain (brain-read file))
			(enum-bind +brain brain params learnt worth from)
			(. *brains_read* :insert file (list stamp (defq kept (list who file (hash params) learnt worth (cond ((str? from) from) ((starts-with +brains_new file) +brains_new_from))))))
			kept)))

(defun brains-game (&optional folder)
	; (brains-game [folder]) -> (kept | :nil ...)
	;the brain each of the crew has in the game
	(map! (# (brain-listed (!) (brain-file (!) folder))) '() 0 +crew_size))

(defun brains-bench (folder)
	; (brains-bench folder) -> (kept ...)
	;those of a bench, by whose they are and then as they came: a file each, whose
	;it is and a number
	(defq names (map (const first) (partition (split (pii-dirlist folder) ",") 2)))
	(reduce (lambda (out frame)
			(defq who (!) start (cat (first frame) " "))
			(cat out (filter (const identity) (map (# (brain-listed who (cat folder start (str %0) ".tre")))
				(sort (filter (const identity) (map (# (and (starts-with start %0) (ends-with ".tre" %0) (str-to-num (slice %0 (length start) -5)))) names)) (const -))))))
		+crew_frames (list)))

(defun brains-home ()
	; (brains-home) -> path
	;the folder of the user's bench
	(cat (get :home *env*) "robots_brains/"))

(defun brains-fielded (folder)
	; (brains-fielded folder) -> (who ...)
	;those of the crew that are in the squad, all of them till one is taken out of
	;it, (brain-field)
	(defq all (map! (const !) '() 0 +crew_size) stream (file-stream (cat folder +brains_squad)) names (if stream (catch (tree-load stream) (list)))
		in (if (list? names) (filter (# (find (first (elem-get +crew_frames %0)) names)) all) (list)))
	(if (empty? in) all in))

(defun brain-field (who in? folder)
	; (brain-field who in? folder) -> :t | :nil
	;one of the crew in the squad, or not in it: never the last there is, :nil
	(defq now (brains-fielded folder) in (filter (# (or (/= %0 who) in?)) (if (find who now) now (cat now (list who)))))
	(when (nempty? in)
		(tree-save (file-stream (cat folder +brains_squad) +file_open_write) (map (# (first (elem-get +crew_frames %0))) in))
		:t))

(defun brains-squad (folder &optional game)
	; (brains-squad folder [game]) -> (kept | :nil ...)
	;(brains-game), but none for those that are not in the squad
	(defq in (brains-fielded folder))
	(map (# (if (find (!) in) %0)) (brains-game game)))

(defun brains-offered (game bench &optional folder)
	; (brains-offered game bench [folder]) -> (kept ...)
	;all there are to be had that the game has not: the training's, and the bench's,
	;each once
	(defq seen (map (# (if %0 (elem-get %0 +kept_hash))) game))
	(filter (lambda (kept)
			(defq key (elem-get kept +kept_hash))
			(unless (find key seen) (push seen key)))
		(cat (filter (const identity) (map! (# (brain-listed (!) (brain-file (!) (ifn folder +brains_new)))) '() 0 +crew_size)) bench)))

(defun brain-bench (kept folder)
	; (brain-bench kept folder) -> :t | :nil
	;a copy of one put on a bench, if that has none the same
	(bind '(who file key &ignore) kept)
	(defq bench (brains-bench folder))
	(unless (some (# (eql (elem-get %0 +kept_hash) key)) bench)
		(defq n 1 name (cat folder (first (elem-get +crew_frames who)) " "))
		(while (/= 0 (age (cat name (str n) ".tre"))) (++ n))
		(brain-write (cat name (str n) ".tre") (brain-read file))
		:t))

(defun brain-use (kept folder &optional game)
	; (brain-use kept folder [game])
	;one put in the game, for the one of the crew it is of, and the one that was
	;there put on the bench of that folder; one of the bench is there no more, and the
	;one it is of is in the squad
	(bind '(who file &ignore) kept)
	(defq brain (brain-read file) at (brain-file who game) was (brain-listed who at))
	(if was (brain-bench was folder))
	(brain-write at brain)
	(if (starts-with folder file) (pii-remove file))
	(brain-field who :t folder))

(defun brains-better (game offered)
	; (brains-better game offered) -> (kept ...)
	;of those to be had the best for each of the crew, if it was worth more in its
	;exams than the one in the game was, or that is not known
	(filter (const identity) (map (lambda (now)
			(defq who (!) best :nil most (ifn (if now (elem-get now +kept_worth)) -1))
			(each (lambda (kept)
					(defq worth (elem-get kept +kept_worth))
					(and worth (= (elem-get kept +kept_who) who) (> worth most) (setq best kept most worth)))
				offered)
			best)
		game)))

;module
(export-symbols '(brain-file brain-read brain-write brain-listed brains-game brains-home brains-fielded brain-field brains-squad brains-bench brains-offered brain-bench brain-use brains-better))
(env-pop)
