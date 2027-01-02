;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A session, one talk with a language model that is carried on with, kept in a
; file of the user's home from one time to the next. Its talk is as ./chat.inc
; has one. What the model is told of itself and the tools it has are not of it: they
; are the front's, that asks, and may be others each time.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "././files/config.inc")

;module
(env-push)

(defq +session_version 100 +session_start "talk_" +session_end ".tre"
	;its title is so much of the first that is said, and what commands printed goes once a talk is so long
	+session_title 48 +session_most 200000 +session_gone "(no longer kept, run it again if it is wanted)")

(defun session-new (id)
	; (session-new id) -> session
	(scatter (Emap) :version +session_version :id id :title "" :when 0 :talk (list)))

(defun session-file (home id)
	; (session-file home id) -> path
	(cat home +session_start id +session_end))

(defun session-ids (home)
	; (session-ids home) -> (id ...)
	;those kept there
	(reduce (lambda (ids (name kind))
			(if (and (eql kind "f") (starts-with +session_start name) (ends-with +session_end name))
				(push ids (slice name (const (length +session_start)) (const (dec (neg (length +session_end)))))) ids))
		(partition (split (ifn (pii-dirlist home) "") ",") 2) (list)))

(defun session-load (home id)
	; (session-load home id) -> session
	(config-kept (session-file home id) +session_version (session-new id)))

(defun session-save (home session)
	; (session-save home session) -> session
	(config-keep (session-file home (. session :find :id)) session))

(defun session-drop (home id)
	; (session-drop home id)
	;gone for good
	(defq file (session-file home id))
	(with-write-lock file (pii-remove file)))

(defun find-str (text texts)
	; (find-str str strs) -> :nil | :t
	(some (# (eql text %0)) texts))

(defun session-waits (session)
	; (session-waits session) -> (id ...)
	;the tools it called that have no answer yet: each is to have one before anything else is said
	(defq talk (. session :find :talk) at (length talk) done (list) waits :nil)
	(while (and (not waits) (>= (-- at) 0))
		(defq message (elem-get talk at))
		(cond
			((eql (pfind message :role) "tool") (push done (pfind message :tool_call_id)))
			((setq waits (filter (# (not (find-str %0 done))) (map (# (pfind %0 :id)) (ifn (pfind message :tool_calls) '())))))))
	(ifn waits '()))

(defun session-outputs (session outputs)
	; (session-outputs session ((id text) ...)) -> session
	;what came of the tools it called, one that is not among them never run
	(each (lambda (id)
			(push (. session :find :talk) (pmap :role "tool" :tool_call_id id
				:content (ifn (some (lambda ((of text)) (if (eql of id) text)) outputs) "(it was not run)"))))
		(session-waits session))
	session)

(defun session-words (session words)
	; (session-words session words) -> session
	;something said to it
	(session-outputs session '())
	(if (empty? (. session :find :title))
		(. session :insert :title (slice words 0 (min +session_title (length words)))))
	(push (. session :find :talk) (pmap :role "user" :content words))
	session)

(defun session-answer (session text calls)
	; (session-answer session text ((id name given) ...)) -> session
	;what it said, and the tools it called
	(unless (and (empty? text) (empty? calls))
		(defq message (pmap :role "assistant" :content text))
		(if (nempty? calls)
			(pinsert message :tool_calls (map (lambda ((id name given))
				(pmap :id id :type "function" :function (pmap :name name :arguments given))) calls)))
		(push (. session :find :talk) message))
	session)

(defun session-trim (session)
	; (session-trim session) -> session
	;what commands printed is let go of once there is too much, all of it at once, as what a server has read of a talk
	;it need not read again till some of it is changed, but never that of what was asked last
	(defq talk (. session :find :talk) last_words (length talk))
	(until (or (<= (-- last_words) 0) (eql (pfind (elem-get talk last_words) :role) "user")))
	(if (> (reduce (# (+ %0 (length (pfind %1 :content)))) talk 0) +session_most)
		(each! (# (if (eql (pfind %0 :role) "tool") (pinsert %0 :content +session_gone))) (list talk) 0 (max 0 last_words)))
	session)

(defun session-messages (session about)
	; (session-messages session about) -> (message ...)
	;all of it as a server is to have it, what it is told of itself first
	(cat (list (pmap :role "system" :content about)) (. session :find :talk)))

;module
(export-symbols '(session-new session-ids session-load session-save session-drop session-outputs session-words session-answer
	session-trim session-messages +session_most))
(env-pop)
