(report-header "Storage: the runner of a scene, what it tells the app and how it ends")
(defq main :nil)
(import "service/storage/scene.inc")
;a scene of this test's own in the place of a real one, that says a line
;and is recorded more than are sent at once: ./replay.lisp runs a real one
(defq sr_lines (map! (# (cat (str (!)) " m-a block+ B" (str (!)))) '() 0 1000) sr_asked :nil)
(redefun scene-run (name say record wait)
	(setq sr_asked (list name wait))
	(when (eql name "ours")
		(say "it begins")
		(each record sr_lines)
		(record :nil)
		(say "it ends")
		'(3 1)))
(import "apps/system/storage/run.lisp")

(defun sr-run (what)
	; (sr-run what) -> (lots end)
	;the lines of each lot it told, and the last it said
	(defq box (mail-mbox) lots (list) end :nil)
	(child-run (cat (hex-encode box) "\n" what))
	(while (mail-poll (list box))
		(defq msg (split (mail-read box) "\n"))
		(if (eql (first msg) "lines") (push lots (rest msg)) (setq end (first msg))))
	(list lots end))

(defun sr-say (line)
	; (sr-say line) -> :nil | text
	;what the scene said, of a line that has it after its time
	(defq parts (split line " "))
	(if (eql (third parts) "say") (join (slice parts 3 -1) " ")))

(bind '(sr_lots sr_end) (sr-run "ours\nwait"))
(assert-list-eq "it runs the scene it was told, as long as it takes" '("ours" :t) sr_asked)
(assert-eq "at the end how many held, how many did not, and how many lots" (cat "end 3 1 " (str (length sr_lots))) sr_end)
(assert-true "a thousand lines are not one lot, nor is a lot more than there is room for"
	(and (> (length sr_lots) 1) (every (# (<= (length %0) +run_most)) sr_lots)))
(defq sr_all (list) sr_said (list))
(each (# (each (# (if (defq said (sr-say %0)) (push sr_said said) (push sr_all %0))) %0)) sr_lots)
(assert-list-eq "every line is told, the once" (sort (cat sr_lines)) (sort sr_all))
(assert-list-eq "what the scene said is among them, as said" '("it begins" "it ends") (sort sr_said))

(bind '(sr_lots sr_end) (sr-run "no such scene"))
(assert-list-eq "not told to wait, it does not for ever" '("no such scene" :nil) sr_asked)
(assert-list-eq "one that is not there has no checks, and no lines" '(() "end - - 0") (list sr_lots sr_end))
