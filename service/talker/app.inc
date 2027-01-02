;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; The Talker service, @Talker: a language model that this machine has itself, in
; its GPU's memory, lib/language/talk.inc, for whoever of the system asks. It is
; there only while it is of use: the model is put there by the first question,
; and it goes, and the memory with it, when nothing was asked for a while.
;
; It answers one question at a time, in the events a server of one would send,
; lib/agent/chat.inc. Who waits for theirs is told it is there meanwhile.
;
; A request is a tree, a pmap, its :do one of:
;	"ask"	:folder the model was given out in, :body as a server is asked, and :front, where what comes is sent
;	"stop"	leave off what is for :front
;	"here"	:front is still there
;	"state"	-> :state, a str
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "lib/collections/tree.inc")

(structure +talker_rpc 0
	(netid reply_id))

;how often each says to the other it is there, and how long till one that does not has gone
(defq +talker_beat +second +talker_lease (* 30 +second) +talker_look (/ +second 10))

(defun talker-service ()
	; (talker-service) -> :nil | net_id
	(mail-lowest "@Talker"))

(defun talker-send (service request)
	(mail-send service (cat (str-alloc +talker_rpc_size) (tree-str request))))

(defun talker-state ()
	; (talker-state) -> str
	(ifn (and (defq service (talker-service))
			(defq answer (mail-ask service (cat (str-alloc +talker_rpc_size) (tree-str (pmap :do "state"))) +second)))
		"model unloaded" answer))

(defun talker-ask (folder body talker_told)
	; (talker-ask folder body lambda) -> :nil | why
	;a question put to the model of a folder, and each event of its answer told, (talker_told event), or (talker_told :nil)
	;now and then. If that gives :stop it is left off. What went wrong but for what the events say
	(defq talker_front (mail-mbox) talker_held (list) talker_next 0 talker_going :t talker_why :nil talker_heard (pii-time) talker_beat 0
		talker_way (pmap :front (hex-encode talker_front)) talker_mbox (mail-await talker-service "service/talker/app.lisp" +kn_call_pin +talker_lease))
	(cond
		((not talker_mbox) "the model's service did not start")
		(:t (talker-send talker_mbox (cat talker_way (pmap :do "ask" :folder folder :body body)))
			(while talker_going
				(when (defq talker_msg (mail-read-timeout talker_front +talker_look))
					(setq talker_heard (pii-time))
					(push talker_held (str-tree talker_msg))
					;mail comes in any order, so each has its number
					(while (defq talker_one (some (# (if (= (pfind %0 :n) talker_next) %0)) talker_held))
						(++ talker_next)
						(and (pfind talker_one :event) (eql (talker_told (pfind talker_one :event)) :stop) (setq talker_why "stopped"))
						(when (pfind talker_one :end)
							(setq talker_going :nil talker_why (or (pfind talker_one :why) talker_why))))
					(setq talker_held (filter (# (>= (pfind %0 :n) talker_next)) talker_held)))
				(if (eql (talker_told :nil) :stop) (setq talker_why "stopped"))
				(defq talker_now (pii-time))
				(when (> (- talker_now talker_beat) +talker_beat)
					(setq talker_beat talker_now)
					(talker-send talker_mbox (cat talker_way (pmap :do (if talker_why "stop" "here")))))
				(if (> (- talker_now talker_heard) +talker_lease)
					(setq talker_going :nil talker_why "the model's service has gone")))
			talker_why)))
