;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A helper that is a language model, service/model/app.inc, with the commands of the system
; for its hands. What it is told at the start is ./briefing.md. It asks for a
; command line, that is looked at first and then run, and what that prints goes
; back to it, and so on till it has its answer.
;
; What it runs only reads: every command of a line is to be one of +agent_reads,
; none of which writes a file, starts a node or goes out on a network. But for an
; edit at the end of a line, ./change.inc, which is done to copies, and to the
; files only if the user says so.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./run.inc")
(import "././net/json.inc")
(import "service/model/app.inc")
(import "./change.inc")
(import "./settings.inc")

;module
(env-push)

(defq +agent_briefing (cat (path-to-file) "briefing.md")
	+agent_reads ''("files" "grep" "cat" "head" "tail" "wc" "stat" "diff" "sort" "unique" "slice" "sed" "hash" "dump" "check" "brackets" "forward" "tca")
	+agent_pictures ''(".cwb" ".svg" ".png" ".jpg" ".jpeg" ".cpm" ".tga")
	;a file is shown whole if it has no more lines than this, else the piece of it is to be said
	+agent_whole 200
	;how many times it may ask for something of one question, how long a command has, and how much of what it
	;prints goes back
	+agent_turns 24 +agent_patience (* 30 +second) +agent_most 16000
	;and how much of a change that was made
	+agent_shown 3000)

(defun agent-words (text)
	; (agent-words str) -> (str ...)
	;the words of a command, but not what is in quotes
	(split (reduce (lambda (out part) (if (= (logand (!) 1) 0) (cat out part) out)) (split (cat text " ") "\q") "") " "))

(defun agent-names (line)
	; (agent-names line) -> (str ...)
	;the command of each part of a pipe
	(map (lambda ((& text)) (slice text 0 (bskipn +char_class_white_space text 0))) (pipe-split line)))

(defun agent-edits? (line)
	; (agent-edits? line) -> :nil | :t
	;does a command line end in an edit
	(eql (last (agent-names line)) "edit"))

(defun agent-picture? (file)
	; (agent-picture? path) -> :nil | :t
	(some (# (ends-with %0 file)) +agent_pictures))

(defun agent-shows (line)
	; (agent-shows line) -> :nil | (path ...)
	;the pictures a command line would have shown, if it is a show
	(and (= (length (defq names (agent-names line))) 1) (eql (first names) "show")
		(reduce (lambda (out word)
				(if (and (> (!) 0) (nempty? word)) (push out (if (starts-with "./" word) (slice word 2 -1) word)) out))
			(agent-words line) (list))))

(defun agent-piece (line)
	; (agent-piece line) -> (from to)
	;what is in quotes in a show: the text its first line has, :nil if none is said, and the one of the line after its last
	(defq quoted (reduce (lambda (out part) (if (= (logand (!) 1) 1) (push out part) out)) (split (cat line " ") "\q") (list)))
	(list (if (nempty? quoted) (first quoted)) (if (> (length quoted) 1) (trim (second quoted)) "")))

(defun file-rows (text)
	; (file-rows str) -> (str ...)
	;its lines, the empty ones too, which (split) leaves out
	(defq rows (list))
	(lines! (# (push rows %0) :nil) (string-stream text))
	rows)

(defun file-piece (text from to)
	; (file-piece str from to) -> str
	;of a text what the file handler of Docs shows of it, no more than so much
	(defq rows (file-rows text) at (if from (ifn (some (# (if (found? %0 from) (!))) rows) 0) 0) end at)
	(if from
		(while (and (< (++ end) (length rows)) (if (eql to "") (nempty? (trim (elem-get rows end))) (not (found? (elem-get rows end) to)))))
		(setq end (length rows)))
	(slice (defq piece (join (slice rows at end) "\n")) 0 (min +agent_shown (length piece))))

(defun agent-refuses (line &optional edits)
	; (agent-refuses line [edits]) -> :nil | str
	;why a command line is not run, :nil if it may be: of one that edits, what comes before that
	(defq names (agent-names line) stages (pipe-split line))
	(when edits (setq names (most names) stages (most stages)))
	(cond
		((some (const empty?) names) "a command is missing")
		((some (# (or (starts-with "keys/" %0) (find (last (split %0 "/")) (list "mesh_key" +settings_name))))
				(map (# (if (starts-with "./" %0) (slice %0 2 -1) %0)) (filter (const nempty?) (agent-words line))))
			"the keys of this machine are not for you")
		((some (# (and (> (!) 0) (eql %0 "dump"))) names) "dump is the first of a line, and its file is named")
		((defq other (some (# (unless (find %0 +agent_reads) %0)) names))
			(cat "there is no " other " for you: only " (join +agent_reads ", ") ", show, and edit at the end of a line"))
		;a folder given to one that reads files is nothing to it, and it says nothing of that. What is in quotes is no path
		((defq folder (some (lambda ((& text))
				(unless (starts-with "files" text)
					(some (# (if (ends-with "/" %0) %0)) (agent-words text)))) stages))
			(cat folder " is a folder, and only files looks in one: files " folder " | grep -f \qtext\q"))))

(defun agent-run (line agent_wait)
	; (agent-run line lambda) -> str
	;what a command line prints, run to its end, or for as long as it may go on, or till (agent_wait) gives :stop
	(bind '(out &optional over) (line-run line "" agent_wait +agent_patience (* 4 +agent_most)))
	(if (> (defq size (length out)) +agent_most)
		(setq out (slice out 0 +agent_most) over (ifn over (cat "and " (str (- size +agent_most)) " characters more: ask for less"))))
	(cond
		;code and the like: none of it is of use to a model, and it would be sent with every question after
		((find (char 0) out) (cat "(it printed " (str size) " bytes that are not text)"))
		(over (cat out "\n(" over ")"))
		((empty? out) "(it printed nothing)")
		(out)))

(defclass Agent (url model agent_told &optional session key) :nil
	; (Agent url model lambda [session key]) -> agent
	;one that asks the Model service, and has hands: a new session, or one there is by its id, "last" the last spoken in.
	;What it does is told as it does it, (agent_told kind text): as (chat-ask) has it, and a command it runs, :command,
	;and what came of that, :output. If that gives :stop it leaves off. A change it would make is told as :change, its
	;diffs, and is made only if that gives :yes.
	;A picture to be shown is told as :picture, its path, and a piece of a file as :piece, if that gives :shown it was
	(def this :told agent_told :id (ifn session "") :request (pmap :url url :key key :model (and model (nempty? model) model) :effort "low" :about (load +agent_briefing)
		;the one tool it has
		:tools (list (pmap :type "function" :function (pmap :name "run"
			:description "Runs one ChrysaLisp command line and gives back what it prints."
			:parameters (pmap :type "object" :properties (pmap :command (pmap :type "string" :description "the command line")) :required (list "command")))))))

	(defmethod :change (line)
		; (. agent :change line) -> str
		;an edit: made to copies, shown, and made to the files if that is what is wanted
		(defq change (change-make line (lambda () ((get :told this) :wait ""))))
		(cond
			((str? change) (cat "no change was made: " change))
			((nql ((get :told this) :change (cat (pfind change :sum) "\n" (pfind change :shown))) :yes)
				(change-drop (pfind change :files))
				"no change was made: the user said no to it. Run nothing more now, ask what they would have instead. If they ask for the same again, do it, by another script than this one, which was not right")
			((defq why (change-do change)) (cat "no change was made: " why))
			((cat +agent_made (pfind change :sum) "\n" (slice (defq shown (pfind change :shown)) 0 (min (length shown) +agent_shown))))))

	(defmethod :show_piece (file from to)
		; (. agent :show_piece path from to) -> str
		;a file, or from the first line with a text to the one with another, to the next empty line if that is ""
		(cond
			((not (defq text (if (pii-fstat file) (load file)))) (cat "there is no " file))
			((find (char 0) text) (cat file " is not text"))
			((and from (not (found? text from))) (cat "there is no " (str from) " in " file))
			((and (not from) (> (length (file-rows text)) +agent_whole)) (cat file " is long, say which piece: show " file " \qa text of its first line\q"))
			(:t (defq piece (slice (str (cat (list file) (if from (list from to) '()))) 1 -2))
				(cond
					((nql ((get :told this) :piece piece) :shown) "it can not be shown here: tell the user its path and line")
					;and what it is, or it would have to guess at what it has to say of it
					((cat +agent_pieced piece "\n" (file-piece text from to)))))))

	(defmethod :show (files from to)
		; (. agent :show (path ...) from to) -> str
		;pictures, or a piece of one file, for the user to look at, if who is told has a place for them
		(cond
			((and (= (length files) 1) (or from (not (agent-picture? (first files))))) (. this :show_piece (first files) from to))
			((empty? files) "show takes the paths of pictures")
			((defq lost (some (# (unless (and (agent-picture? %0) (pii-fstat %0)) %0)) files))
				(cat lost " is no picture there is: only " (join +agent_pictures ", ")))
			((notevery (# (eql ((get :told this) :picture %0) :shown)) files) "no picture can be shown here: tell the user its path")
			((cat +agent_showed (join files " ")))))

	(defmethod :call (call)
		; (. agent :call (id name given)) -> str
		;what came of one tool it called
		(bind '(& name given) call)
		(defq line :nil)
		(catch (setq line (pfind (json-to-tre given) :command)) :t)
		(cond
			((nql name "run") (cat "there is no tool " name ", only run"))
			((not (str? line)) "it takes a command, a string")
			(:t ((get :told this) :command line)
				(defq out (cond
						((defq files (agent-shows line)) (bind '(from to) (agent-piece line)) (. this :show files from to))
						((agent-edits? line)
							(if (defq why (agent-refuses line :t)) (cat "not run: " why) (. this :change line)))
						((defq why (agent-refuses line)) (cat "not run: " why))
						((agent-run line (lambda () ((get :told this) :wait "")))))
					;a server elsewhere would have any key that it was given
					out (secrets-hide out))
				;of a change that was made its diffs have been seen
				(unless (or (starts-with +agent_showed out) (starts-with +agent_pieced out))
					((get :told this) :output (if (starts-with +agent_made out) (first (split out "\n")) out)))
				out)))

	(defmethod :turn (&rest more)
		; (. agent :turn key value ...) -> answer
		(defq request (cat (get :request this)))
		(each (lambda ((key val)) (pinsert request key val)) (partition (cat (list :id (get :id this)) more) 2))
		(defq answer (model-turn request (get :told this)))
		(if (pfind answer :id) (def this :id (pfind answer :id)))
		(def this :timings (pfind answer :timings))
		answer)

	(defmethod :say (text)
		; (. agent :say text) -> :nil | why
		;something said to it, and all it does about that, :nil if it came to an end of its own accord
		(defq answer (. this :turn :do "ask" :words text) turns 0)
		(while (and (not (pfind answer :why)) (nempty? (defq calls (ifn (pfind answer :calls) '()))))
			(setq answer (if (> (++ turns) +agent_turns) (pmap :why "it has asked for enough")
				(. this :turn :do "outputs" :outputs (map (# (list (first %0) (. this :call %0))) calls)))))
		(pfind answer :why)))

;module
(export-symbols '(agent-edits? agent-refuses agent-run +agent_most))
(export-classes '(Agent))
(env-pop)
