(import "./app.inc")
(import "lib/agent/session.inc")

(enums +select 0
	(enum main child timer))

(enums +turn 0
	;one question that is being answered: its number, the child at it, its front, and how many were sent there, when
	;each of them was last heard
	(enum number child front sent child_heard front_heard))

;it goes when nothing is asked of it for so long, all it has being kept. A child that says nothing for so long has
;gone, a server that has its model to load says it is there meanwhile
(defq +model_idle (* 600 +second) +model_quiet (* 120 +second) +model_tick +second)

(defq *sessions* (Fmap 11) *turns* (Fmap 11)
	;the model each server has, by its url, as it was last found, and the url each turn is of
	*models* (Fmap 1) *urls* (Fmap 11) *numbers* 0 *asked* (pii-time) *select* :nil)

(defun model-home ()
	;the home of the user of this system, as usr/env.inc has it
	(cat "usr/" (ifn (get '*env_node_user*) (load "usr/current")) "/"))

(defun model-session (home id)
	;one that is kept there, :nil if there is none
	(or (. *sessions* :find (cat home id))
		(when (some (# (eql id %0)) (session-ids home))
			(. *sessions* :insert (cat home id) (defq session (session-load home id)))
			session)))

(defun model-known (home)
	; (model-known home) -> ((id title when) ...)
	(sort (map (lambda (id)
				(defq session (model-session home id))
				(list id (. session :find :title) (. session :find :when)))
			(session-ids home))
		(lambda ((& & a) (& & b)) (if (> a b) -1 1))))

(defun model-event (turn bits end)
	;what has come, to its front, numbered
	(mail-send (elem-get turn +turn_front) (tree-str (pmap :n (elem-get turn +turn_sent) :bits bits :end end)))
	(elem-set turn +turn_sent (inc (elem-get turn +turn_sent))))

(defun model-end (id turn why text calls timings)
	;the turn of a session is over
	(. *turns* :erase id)
	(defq session (. *sessions* :find id))
	(session-answer session text calls)
	(. session :insert :when (pii-time))
	(session-save (slice id 0 (rfind "/" id)) session)
	(model-event turn '() (pmap :id (. session :find :id) :why why :calls calls :timings timings)))

(defun model-start (home session request)
	; (model-start home session request) -> answer
	;the talk as it is put to the server by a child, here, where what it sends comes in its order
	(defq id (. session :find :id) child (open-child "service/model/child.lisp" +kn_call_pin) now (pii-time))
	(cond
		((not (task-started? child)) (pmap :why "no task could be started for it"))
		(:t (session-trim session)
			(defq url (pfind request :url) body (pmap :model (ifn (pfind request :model) (. *models* :find url)) :messages (session-messages session (pfind request :about))
				:reasoning_effort (pfind request :effort)))
			(if (nempty? (defq tools (pfind request :tools))) (pinsert body :tools tools))
			(. *urls* :insert (cat home id) url)
			(. *turns* :insert (cat home id) (list (++ *numbers*) child (hex-decode (pfind request :front)) 0 now now))
			(mail-send child (tree-str (pmap :service (hex-encode (elem-get *select* +select_child)) :id (cat home id)
				:turn *numbers* :url url :body body)))
			(pmap :id id))))

(defun model-request (request)
	; (model-request request) -> answer
	(defq home (model-home) id (ifn (pfind request :id) "") session :nil)
	(case (pfind request :do)
		("list" (model-known home))
		("ask"
			(if (eql id "last") (setq id (if (nempty? (defq known (model-known home))) (first (first known)) "")))
			(when (eql id "")
				(setq id (str (pii-time)))
				(. *sessions* :insert (cat home id) (session-new id)))
			(cond
				((not (setq session (model-session home id))) (pmap :why "there is no such session"))
				((. *turns* :find (cat home id)) (pmap :why "it is still answering"))
				(:t (model-start home (session-words session (pfind request :words)) request))))
		("outputs"
			(cond
				((not (setq session (model-session home id))) (pmap :why "there is no such session"))
				((. *turns* :find (cat home id)) (pmap :why "it is still answering"))
				(:t (model-start home (session-outputs session (pfind request :outputs)) request))))
		("open"
			(if (setq session (model-session home id)) (pmap :talk (. session :find :talk)) (pmap :why "there is no such session")))
		("drop"
			(cond
				((not (model-session home id)) (pmap :why "there is no such session"))
				((. *turns* :find (cat home id)) (pmap :why "it is still answering"))
				(:t (session-drop home id) (. *sessions* :erase (cat home id)) (pmap))))
		("stop"
			(if (defq turn (. *turns* :find (cat home id))) (mail-send (elem-get turn +turn_child) "stop"))
			:nil)
		("here"
			(when (defq turn (. *turns* :find (cat home id)))
				(elem-set turn +turn_front_heard (pii-time))
				;one of no number says only that the service is there
				(mail-send (elem-get turn +turn_front) (tree-str (pmap :n -1))))
			:nil)
		(:t (pmap :why "it is asked for what it has not"))))

(defun model-heard (said)
	;what a child says, unless its turn is over
	(defq id (pfind said :id) turn (. *turns* :find id))
	(when (and turn (= (elem-get turn +turn_number) (pfind said :turn)))
		(elem-set turn +turn_child_heard (pii-time))
		(if (nempty? (pfind said :bits)) (model-event turn (pfind said :bits) :nil))
		(when (defq end (pfind said :end))
			;it is asked for again if all did not go well, the server may have another by now
			(. *models* :insert (. *urls* :find id) (unless (pfind end :why) (pfind end :model)))
			(model-end id turn (pfind end :why) (pfind end :text) (pfind end :calls) (pfind end :timings)))))

(defun model-tend (now)
	;a front that has gone is not answered, and a child that has is not waited for
	(defq gone (list))
	(. *turns* :each (lambda (id turn)
		(if (> (- now (elem-get turn +turn_front_heard)) +model_lease) (mail-send (elem-get turn +turn_child) "stop"))
		(if (> (- now (elem-get turn +turn_child_heard)) +model_quiet) (push gone id))))
	(each (# (model-end %0 (. *turns* :find %0) "the model's server has gone quiet" "" '() :nil)) gone))

(defun main ()
	(setq *select* (task-mboxes +select_size))
	(defq main_mbox (elem-get *select* +select_main) entry (mail-declare main_mbox "@Model" "Model Service 0.1") running :t)
	(while running
		(mail-timeout (elem-get *select* +select_timer) +model_tick 0)
		(defq idx (mail-select *select*) msg (mail-read (elem-get *select* idx)) now (pii-time))
		(case idx
			(+select_main
				(setq *asked* now)
				(catch (when (defq answer (model-request (str-tree (slice msg +model_rpc_size -1))))
						(mail-send (getf msg +model_rpc_reply_id) (tree-str answer)))
					(progn (print "Model service: " %0) :t)))
			(+select_child (model-heard (str-tree msg)))
			(:t (model-tend now)
				(when (not (. *turns* :empty?)) (setq *asked* now))
				(if (or (> (- now *asked*) +model_idle)
						(and (. *turns* :empty?) (mail-single "@Model" main_mbox)))
					(setq running :nil))))))

(main)
