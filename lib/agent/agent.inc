;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A helper that is a language model, service/model/app.inc, with the commands of the system
; for its hands. What it is told at the start is ./briefing.md. It asks for a
; command line, that is looked at first and then run, and what that prints goes
; back to it, and so on till it has its answer.
;
; It only reads: every command of a line is to be one of +agent_reads, none of
; which writes a file, starts a node or goes out on a network.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././task/pipe.inc")
(import "././net/json.inc")
(import "service/model/app.inc")

;module
(env-push)

(defq +agent_briefing (cat (path-to-file) "briefing.md")
	+agent_reads ''("files" "grep" "cat" "head" "tail" "wc" "diff" "sort" "unique" "slice" "sed" "hash" "dump" "check" "brackets" "forward" "tca")
	;how many times it may ask for something of one question, how long a command has, how often it is seen if that is
	;to be stopped, and how much of what it prints goes back
	+agent_turns 24 +agent_patience (* 30 +second) +agent_tick (/ +second 10) +agent_most 16000)

(defun agent-words (text)
	; (agent-words str) -> (str ...)
	;the words of a command, but not what is in quotes
	(split (reduce (lambda (out part) (if (= (logand (!) 1) 0) (cat out part) out)) (split (cat text " ") "\q") "") " "))

(defun agent-refuses (line)
	; (agent-refuses line) -> :nil | str
	;why a command line is not run, :nil if it may be
	(defq names (map (lambda ((& text)) (slice text 0 (bskipn +char_class_white_space text 0))) (pipe-split line)))
	(cond
		((some (const empty?) names) "a command is missing")
		((defq other (some (# (unless (find %0 +agent_reads) %0)) names))
			(cat "there is no " other " for you: only " (join +agent_reads ", ")))
		;a folder given to one that reads files is nothing to it, and it says nothing of that. What is in quotes is no path
		((defq folder (some (lambda ((& text))
				(unless (starts-with "files" text)
					(some (# (if (ends-with "/" %0) %0)) (agent-words text)))) (pipe-split line)))
			(cat folder " is a folder, and only files looks in one: files " folder " | grep -f -n \qtext\q"))))

(defun agent-run (line agent_wait)
	; (agent-run line lambda) -> str
	;what a command line prints, run to its end, or for as long as it may go on, or till (agent_wait) gives :stop
	(defq tick (mail-mbox) pipe (Pipe line (list tick)) out "" till (+ (pii-time) +agent_patience) over :nil)
	(cond
		((not pipe) "it could not be started")
		(:t ;it is given nothing to read
			(. pipe :eof)
			(mail-timeout tick +agent_tick 0)
			(while (and (not over) (defq said (. pipe :read)))
				(cond
					((str? said)
						(setq out (cat out said))
						(if (> (length out) (* 4 +agent_most)) (setq over "there is more, it was stopped")))
					(:t (mail-read tick)
						(mail-timeout tick +agent_tick 0)
						(cond
							((eql (agent_wait) :stop) (setq over "stopped"))
							((> (pii-time) till) (setq over "it took too long, and was stopped"))))))
			(mail-timeout tick 0 0)
			(if over (. pipe :abort) (. pipe :close))
			(if (> (defq size (length out)) +agent_most)
				(setq out (slice out 0 +agent_most) over (ifn over (cat "and " (str (- size +agent_most)) " characters more: ask for less"))))
			(cond
				(over (cat out "\n(" over ")"))
				((empty? out) "(it printed nothing)")
				(out)))))

(defclass Agent (url model agent_told &optional session) :nil
	; (Agent url model lambda [session]) -> agent
	;one that asks the Model service, and has hands: a new session, or one there is by its id, "last" the last spoken in.
	;What it does is told as it does it, (agent_told kind text): as (chat-ask) has it, and a command it runs, :command,
	;and what came of that, :output. If that gives :stop it leaves off
	(def this :told agent_told :id (ifn session "") :request (pmap :url url :model model :effort "low" :about (load +agent_briefing)
		;the one tool it has
		:tools (list (pmap :type "function" :function (pmap :name "run"
			:description "Runs one ChrysaLisp command line and gives back what it prints."
			:parameters (pmap :type "object" :properties (pmap :command (pmap :type "string" :description "the command line")) :required (list "command")))))))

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
				(defq out (if (defq why (agent-refuses line)) (cat "not run: " why) (agent-run line (lambda () ((get :told this) :wait "")))))
				((get :told this) :output out)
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
(export-symbols '(agent-refuses agent-run +agent_most))
(export-classes '(Agent))
(env-pop)
