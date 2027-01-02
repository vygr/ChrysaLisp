;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The Model service, @Model: a language model for any app to ask. It keeps the
; sessions, lib/agent/session.inc, of the user of this system, and asks the
; server that has the model, lib/agent/chat.inc.
;
; It runs no tool a model calls: that goes back to the front that asked, which
; runs it or not, and says what came of it. So all that can be had of the service is
; words.
;
; A request is a tree, a pmap, its :do one of:
;	"ask"		:words, to the session :id, "" for a new one, "last" for the last that was spoken in
;	"outputs"	:outputs ((id text) ...), of the tools it called, to go on with
;	"stop"		leave off, :id
;	"here"		the front of :id is still there
;	"list"		-> ((id title when) ...), the last spoken in first
;	"open"		:id -> :talk, all that was said in it
;	"drop"		:id, gone for good
; The first two have with them :about, what it is told of itself, :tools, :url of the server, :effort,
; :model or :nil for the first the server has, and :front, where what it says is sent as it comes.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/tree.inc")

(structure +model_rpc 0
	(netid reply_id))

;a front says it is there each beat, and is told the service is. Either has gone if it says nothing for the lease
(defq +agent_made "the change was made, "	;what a talk has of a change to files that was made, then its :sum and its diffs
	+agent_showed "on the user's screen now: "	;and of pictures that were shown, then their paths
	+agent_pieced "this piece of it is on the user's screen now: "	;and of a piece of a file, as the file handler of Docs has it
	+model_beat (* 2 +second) +model_lease (* 10 +second) +model_look (/ +second 10))

(defun model-service ()
	; (model-service) -> :nil | net_id
	(mail-lowest "@Model"))

(defun model-tell (request)
	; (model-tell request)
	;a request that has no answer, if there is a service
	(if (defq service (model-service)) (mail-send service (cat (str-alloc +model_rpc_size) (tree-str request)))))

(defun model-ask (request)
	; (model-ask request) -> :nil | answer
	;a request, the service started if there is none
	(if (defq answer (mail-ask (mail-await model-service "service/model/app.lisp" +kn_call_run +model_lease)
			(cat (str-alloc +model_rpc_size) (tree-str request)) +model_lease))
		(str-tree answer)))

(defun model-sessions ()
	; (model-sessions) -> ((id title when) ...)
	(ifn (model-ask (pmap :do "list")) '()))

(defun model-talk (id)
	; (model-talk id) -> :nil | (message ...)
	;all that was said in a session, as lib/agent/chat.inc has a talk, :nil if there is none
	(if (defq answer (model-ask (pmap :do "open" :id id))) (pfind answer :talk)))

(defun model-drop (id)
	; (model-drop id) -> :nil | why
	;a session gone for good
	(pfind (ifn (model-ask (pmap :do "drop" :id id)) (pmap :why "the Model service does not answer")) :why))

(defun model-turn (request model_told)
	; (model-turn request lambda) -> answer
	;an "ask" or an "outputs", and all that is said to it, told as it comes, (model_told kind text), as (chat-ask) has
	;it, :stop to leave off. The answer is a pmap: :id of the session, :calls ((id name given) ...), :timings, and :why
	;if it did not end of its own accord
	(defq model_front (mail-mbox) model_held (list) model_next 0 model_end :nil model_stopped :nil
		model_id :nil model_heard (pii-time) model_beat model_heard request (cat request))
	(pinsert request :front (hex-encode model_front))
	(defq model_first (ifn (model-ask request) (pmap :why "the Model service does not answer")))
	(if (pfind model_first :why) (setq model_end model_first) (setq model_id (pfind model_first :id)))
	(until model_end
		(when (defq msg (mail-read-timeout model_front +model_look))
			(setq model_heard (pii-time))
			(push model_held (str-tree msg))
			;mail comes in any order, so each has its number
			(while (defq model_event (some (# (if (= (pfind %0 :n) model_next) %0)) model_held))
				(++ model_next)
				(each (lambda ((kind text)) (if (eql (model_told kind text) :stop) (setq model_stopped :t))) (pfind model_event :bits))
				(setq model_end (pfind model_event :end)))
			(setq model_held (filter (# (>= (pfind %0 :n) model_next)) model_held)))
		(if (eql (model_told :wait "") :stop) (setq model_stopped :t))
		(defq model_now (pii-time))
		(when (or (>= (- model_now model_beat) +model_beat) (eql model_stopped :t))
			(model-tell (pmap :do (if (eql model_stopped :t) "stop" "here") :id model_id))
			(if model_stopped (setq model_stopped :said))
			(setq model_beat model_now))
		(if (> (- model_now model_heard) +model_lease)
			(setq model_end (pmap :why "the Model service has gone"))))
	(unless (pfind model_end :id) (pinsert model_end :id model_id))
	model_end)
