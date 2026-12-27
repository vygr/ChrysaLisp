;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; the record Telemetry keeps of each training: what it said of itself, its
; start, its networks and best, and its history, lib/task/watch.inc
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/task/watch.inc")

;the kinds of which only the last is kept
(defq +record_last ''(:start :nets :best))

(defun record-with (record thing)
	; (record-with record thing) -> record | :nil
	;a training's record as it is once it has said a thing, :nil no other
	(defq kind (first thing))
	(cond
		((eql kind :start) (list thing))
		((find kind +record_last) (cat (filter (lambda ((k &ignore)) (nql k kind)) record) (list thing)))
		((find kind +watch_history) (watch-trim (cat record (list thing))))
		((eql kind :cleared) (filter (lambda ((k &ignore)) (not (find k +watch_history))) record))))

(defun records-of (kept first_name)
	; (records-of kept first_name) -> ((name things) ...)
	;the records of a file, those of it that are of a kind kept; a file of before
	;has the things of one alone, the first there was
	(and (nempty? kept) (list? (first kept)) (sym? (first (first kept)))
		(setq kept (list (list first_name kept))))
	(map (lambda ((name things)) (list name (filter (lambda (thing) (and (list? thing) (nempty? thing)
			(or (find (first thing) +record_last) (find (first thing) +watch_history)))) things)))
		(filter (# (and (list? %0) (= (length %0) 2) (list? (second %0)))) kept)))

(defun measured-points (measures id)
	; (measured-points measures id) -> ((which num) ...)
	;of measures, (step ((id gain) ...)) each, one candidate's, by which of them
	(reduce (lambda (out (& gains))
			(if (defq gain (some (lambda ((k v)) (if (eql k id) v)) gains)) (push out (list (!) gain)))
			out) measures (list)))
