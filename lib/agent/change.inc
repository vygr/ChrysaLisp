;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A change to files that a helper asks for, an edit command line, cmd/edit.lisp,
; of as many files as it likes: made on copies, shown as diff has it, and put in
; the place of the files only if the user says so. What was shown is what is
; written, all of it or none.
;
; A script of edit is Lisp, all of it, and runs before there is a diff to look
; at. So it is read first, and not run unless every word of it is one of
; +change_words, a command of lib/text/edit.inc, or a variable of its own. There is
; no (while) nor (until) among them: a loop with no end gives no way, so nothing
; could stop it, and it would hold its node for good.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/options.inc")
(import "./run.inc")
(import "./settings.inc")
(import "././task/cmd.inc")
(import "././text/edit.inc")
(import "././files/cache.inc")
(import "service/lock/app.inc")

;module
(env-push)

(defq +change_words ''(quote # lambda defq setq bind progn if ifn when unless cond case and or not times for
		each each! map map! filter reduce some every list first second third last rest most slice cat str length
		elem-get push pop find rfind split join trim trim-start trim-end starts-with ends-with pad = /= < > <= >= eql nql
		+ - * / % ++ -- inc dec min max abs neg num? str? list? empty? nempty? sort partition str-to-num to-upper to-lower
		char code ! identity const)
	;where nothing is ever changed: what is built, what git keeps, what is made as apps run, and keys
	+change_never ''("obj/" ".git" "cache/" "keys/" "mesh_key" "sync_from" "waypoint")
	;where the copies are, how long the whole of an edit may take, and how much of it all is shown
	;and how much of them is kept, of those a session that was ended left behind
	+change_folder "cache/agent/" +change_typed 60 +change_keep (* 64 1024 1024) +change_patience (* 300 +second) +change_lines 2000)

(defun script-forms (script)
	; (script-forms str) -> (form ...)
	;as edit reads one
	(defq in (string-stream script) forms (list) form :t next (code " "))
	(while form
		(bind '(form next) (read in next))
		(if form (push forms form)))
	forms)

(defun script-own (forms)
	; (script-own forms) -> (sym ...)
	;the variables a script makes, by (defq), a (bind) and the arguments of a (lambda)
	(defq own (list) stack (cat forms) syms (lambda (form)
		(defq todo (list form))
		(while (defq item (pop todo))
			(if (list? item) (each (# (push todo %0)) item) (if (sym? item) (push own item))))))
	(while (defq form (pop stack))
		(when (and (list? form) (nempty? form))
			(each (# (if (list? %0) (push stack %0))) form)
			(case (first form)
				(defq (each! (# (if (= (logand (!) 1) 1) (syms %0))) (list form) 1))
				((lambda bind) (if (> (length form) 1) (syms (second form)))))))
	own)

(defun script-refuses (script)
	; (script-refuses str) -> :nil | str
	;why a script of edit is not run, :nil if it may be
	(defq forms :nil)
	(catch (setq forms (script-forms script)) :t)
	(cond
		((not forms) "the script can not be read, look at its brackets and what is in { }")
		(:t (defq own (script-own forms) stack (cat forms) bad :nil typed :nil)
			(while (and (not bad) (not typed) (defq form (pop stack)))
				(cond
					((list? form) (each (# (push stack %0)) form))
					;a long text typed out again in capitals has come misspelt more than once
					((not (sym? form)) (setq typed (and (str? form) (> (length form) +change_typed)
							(eql form (to-upper form)) (nql form (to-lower form)))))
					((or (find form +change_words) (find (first form) ":&%")))
					((starts-with "edit-" form) (unless (lambda-func? (get form)) (setq bad form)))
					;a variable of its own is no name that is anything already
					((and (find form own) (not (find (first form) "*+")) (not (def? form *root_env*))))
					((setq bad form))))
			(cond
				(typed "do not type the text out in capitals, select it and use edit-upper: (when (edit-find {its first words}) (edit-cursors) (edit-select-paragraph) (edit-upper))")
				(bad (cat "a script may not use " (str bad) ": only the edit- commands, plain Lisp of numbers, strings and lists, each, map and times for a loop, and variables it makes by defq"))))))

(defun change-path (path)
	; (change-path path) -> :nil | path
	;a file that may be changed, as it is from the root of the system
	(while (starts-with "./" path) (setq path (slice path 2 -1)))
	(unless (or (empty? path) (starts-with "/" path) (find ":" path) (find "\\" path) (ends-with "/" path)
			(ends-with +settings_name path)
			(some (# (eql %0 "..")) (split path "/"))
			(some (# (starts-with %0 (to-lower path))) +change_never))
		path))

(defun change-line (stages)
	; (change-line stages) -> (script paths) | str
	;an edit, the last of a pipe, as (pipe-split) has it: its script and the files named, or why it can not be had
	(defq words (rest (options-split (second (last stages)))) script :nil paths (list) why :nil)
	(while (and (not why) (nempty? words))
		(defq word (first words) words (rest words))
		(cond
			((and (find word '("-c" "--cmd")) (nempty? words)) (setq script (first words) words (rest words)))
			((find word '("-q" "--quiet")))
			((starts-with "-" word) (setq why (cat "edit is for you with -c and no other option, not " word)))
			((push paths word))))
	(cond
		(why)
		((not script) "edit wants -c and a script in quotes")
		((script-refuses script))
		((list script paths))))

(defun change-run (line input change_wait)
	; (change-run line str lambda) -> :nil | str
	;what a command line prints, all of it, given input to read, :nil if it is left off or takes too long
	(bind '(out &optional why) (line-run line input change_wait +change_patience))
	(unless why out))

(defun change-drop (files)
	; (change-drop files)
	;the copies let go of
	(each (# (task-slice) (if (/= 0 (age (second %0))) (pii-remove (second %0)))) files))

(defun change-broke (files change_wait)
	; (change-broke files lambda) -> :nil | str
	;what brackets says of the first copy of a source file whose brackets do not match, if those of the file did, or it is new
	(defq source (filter (lambda ((file copy was)) (some (# (ends-with %0 file)) '(".lisp" ".inc" ".vp" ".shader"))) files) why :nil)
	(when (nempty? source)
		(each (lambda (row)
				(unless why
					(when (defq found (some (lambda ((file copy was)) (if (starts-with (cat copy " ") row) (list file copy was))) source))
						(bind '(file copy was) found)
						(if (or (not was) (empty? (ifn (change-run (cat "brackets -q " file) "" change_wait) "")))
							(setq why (cat "it would break " file (slice row (length copy) -1)))))))
			(split (ifn (change-run "brackets -q" (join (map (const second) source) "\n") change_wait) "") "\n")))
	why)

(defun change-look (files mark change_wait)
	; (change-look files mark lambda) -> change | str
	;what the copies have that the files have not, by diff
	(defq none (cat mark "none") shown (list) lines 0 more 0 less 0
		changed (filter (lambda ((file copy was)) (task-slice)
			(and (/= 0 (age copy)) (nql was (hash (load copy))))) files))
	(change-drop (filter (# (not (find %0 changed))) files))
	(save "" none)
	;each by diff itself, many at once over the nodes, the answers in any order
	(defq jobs (map (lambda ((file copy was)) (cat "diff " (if was file none) " " copy)) changed) said (Fmap 101) over :nil)
	(each (lambda ((job answer)) (. said :insert job answer))
		(pipe-farm (cat jobs) :nil (lambda (what &ignore)
				(if (eql what :tick) (if (setq over (or over (eql (change_wait) :stop))) :stop '())))))
	(each (lambda ((file copy was) job)
			(defq diffs (split (ifn (. said :find job) "") "\n"))
			(push shown (cat (if was "--- " "--- new: ") file))
			(each (lambda (row)
					(if (starts-with "> " row) (++ more))
					(if (starts-with "< " row) (++ less))
					(if (<= (++ lines) +change_lines) (push shown row)))
				diffs))
		changed jobs)
	(pii-remove none)
	(if (> lines +change_lines) (push shown (cat "and " (str (- lines +change_lines)) " lines more")))
	(cond
		(over (change-drop changed) "it was stopped")
		((empty? changed) "the edit changes nothing: was what it looks for found?")
		((some (# (unless (. said :find %0) %0)) jobs) (change-drop changed) "its diffs could not all be had")
		((defq why (change-broke changed change_wait)) (change-drop changed) why)
		((pmap :files changed :shown (join shown "\n")
			:sum (cat (str (length changed)) (if (= (length changed) 1) " file, " " files, ") (str more) (if (= more 1) " line in, " " lines in, ") (str less) " out")))))

(defun change-make (line change_wait)
	; (change-make line lambda) -> change | str
	;what an edit would do, done to copies: a pmap, :files ((path copy was) ...), a file's copy and the hash of what it
	;was, :nil for a new one, :sum in a line and :shown, the diffs; or why there is none
	(defq stages (pipe-split line) found (change-line stages) mark (cat +change_folder (str (pii-time)) "_") files (list) why :nil)
	(cond
		((str? found) found)
		(:t (bind '(script paths) found)
			(cache-trim +change_folder +change_keep)
			(defq piped (> (length stages) 1))
			(if piped (setq paths (cat paths (filter (const nempty?) (split (ifn (change-run (join (map! (const second) (list stages) 0 -2) " | ") "" change_wait) "") "\n")))))
			(each (lambda (path)
					(task-slice)
					(defq file (change-path path))
					(cond
						(why)
						((not file) (setq why (cat path " may not be changed")))
						((some (# (eql (first %0) file)) files))
						((defq text (load file))
							(save text (defq copy (cat mark (str (length files)) "_" (last (split file "/")))))
							(push files (list file copy (hash text))))
						((or piped (ends-with "/" path)) (setq why (cat path " is not there")))
						((push files (list file (cat mark (str (length files)) "_" (last (split file "/"))) :nil)))))
				paths)
			(cond
				(why (change-drop files) why)
				((empty? files) "there are no files to edit")
				((not (defq said (change-run (cat "edit -c \q" script "\q") (join (map (const second) files) "\n") change_wait)))
					(change-drop files) "the edit was stopped, or took too long")
				((defq bad (some (# (if (starts-with "Error" %0) %0)) (split said "\n")))
					(change-drop files) bad)
				((change-look files mark change_wait))))))

(defun change-do (change)
	; (change-do change) -> :nil | why
	;the copies put in the place of the files, if each is still as it was, or none of them
	(defq files (pfind change :files) done (list) why :nil)
	(if (defq other (some (lambda ((file copy was)) (task-slice)
				(defq now (load file))
				(if (or (= 0 (age copy)) (if was (nql was (if now (hash now))) now)) file)) files))
		(setq why (cat other " has been changed since, or its copy is gone, so nothing was written"))
		(each (lambda ((file copy was))
				(task-slice)
				(unless why
					(defq before (load file) text (load copy))
					(push done (list file before))
					(with-write-lock file (save text file))
					(unless (eql text (load file)) (setq why (cat file " could not be written, and all was put back")))))
			files)
		(if why (each (lambda ((file before)) (if before (save before file) (pii-remove file))) done)))
	(change-drop files)
	why)

;module
(export-symbols '(script-refuses change-path change-make change-do change-drop))
(env-pop)
