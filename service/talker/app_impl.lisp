(import "./app.inc")
(import "lib/agent/chat.inc")
(import "lib/language/talk.inc")

(enums +select 0
	(enum main timer))

;one that waits for an answer: where it is sent, the model and what is asked, how many mails were sent, when it was last
;heard, and if it is to be left off
(enums +asked 0
	(enum front folder body sent heard stop))

(defq
	;the model goes when nothing was asked for so long
	+talker_idle (* 600 +second))

(defq *talk* :nil *folder* "" *drafter* "" *asked* (list) *state* "model unloaded" *select* :nil *main* :nil *beat* 0)

(defun talker-tell (one event &optional end why)
	;what has come, to who asked, numbered
	(mail-send (elem-get one +asked_front) (tree-str (pmap :n (elem-get one +asked_sent) :event event :end end :why why)))
	(elem-set one +asked_sent (inc (elem-get one +asked_sent))))

(defun talker-request (msg)
	;one thing asked of it
	(defq request (str-tree (slice msg +talker_rpc_size -1)) front (pfind request :front)
		one (if front (some (# (if (eql (hex-encode (elem-get %0 +asked_front)) front) %0)) *asked*)))
	(if one (elem-set one +asked_heard (pii-time)))
	(case (pfind request :do)
		("state" (mail-send (getf msg +talker_rpc_reply_id)
			;a talk it has not heard, or not since it was loaded, is a while to hear
			(if (defq part (and *talk* (get :part *talk*))) (str "model reading the talk " part "%") *state*)))
		("ask" (push *asked* (list (hex-decode front) (pfind request :folder) (pfind request :body) 0 (pii-time) :nil)))
		("stop" (if one (elem-set one +asked_stop :t)))))

(defun talker-tend ()
	;what has come meanwhile, as it loads or answers, and a word to all who wait. :stop if the first is to be left off
	(while (mail-poll (list *main*)) (talker-request (mail-read *main*)))
	(defq now (pii-time) one (first *asked*))
	(when (> (- now *beat*) +talker_beat)
		(setq *beat* now)
		(each (# (talker-tell %0 :nil)) *asked*))
	(if (or (elem-get one +asked_stop) (> (- now (elem-get one +asked_heard)) +talker_lease)) :stop))

(defun talker-close ()
	(when *talk*
		(. *talk* :close)
		(setq *talk* :nil *folder* "" *state* "model unloaded")))

(defun talker-has (folder)
	; (talker-has path) -> :nil | why
	;the model of that folder in memory, and what guesses for it as the user has it set
	(defq drafter (elem-get (model-settings) 3))
	(cond
		((and *talk* (eql folder *folder*) (eql drafter *drafter*)) :nil)
		((not (pii-fstat (cat folder "/config.json"))) (cat "there is no model in " folder))
		((language-taken) "another ChrysaLisp of this machine has a model in memory, and there is not room for two")
		((eql (chat-state +model_url) "model loaded") (cat "the server at " +model_url " has its model in memory, and there is not room for two. Ask again when it has let go of it"))
		(:t (talker-close)
			(setq *state* "model loading 0%" *talk* (Talk folder :nil (if (nempty? drafter) drafter)))
			(. *talk* :load (lambda (layer layers)
				(setq *state* (str "model loading " (/ (* (inc layer) 100) layers) "%"))
				(talker-tend)))
			(setq *folder* folder *drafter* drafter *state* "model loaded")
			:nil)))

(defun talker-answer (one)
	;the first that waits is answered
	(defq why :nil)
	(catch (unless (setq why (talker-has (elem-get one +asked_folder)))
			(. *talk* :ask (elem-get one +asked_body) (lambda (event)
				(if event (talker-tell one event))
				(talker-tend))))
		(progn
			;what there is of it may be no use after that
			(talker-close)
			(setq why (cat "the model stopped: " %0))))
	(talker-tell one :nil :t why)
	(setq *asked* (rest *asked*)))

(defun main ()
	(setq *select* (task-mboxes +select_size) *main* (elem-get *select* +select_main))
	(defq entry (mail-declare *main* "@Talker" "Talker Service 0.1") running :t last_asked (pii-time))
	(while running
		(mail-timeout (elem-get *select* +select_timer) +second 0)
		(defq idx (mail-select *select*) msg (mail-read (elem-get *select* idx)))
		(if (= idx +select_main)
			(catch (talker-request msg) (progn (print "Talker service: " %0) :t)))
		(while (nempty? *asked*)
			(talker-answer (first *asked*))
			(setq last_asked (pii-time)))
		(if (or (> (- (pii-time) last_asked) +talker_idle) (mail-single "@Talker" *main*))
			(setq running :nil)))
	(talker-close))

(main)
