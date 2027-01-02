(report-header "The Model service: sessions, tools, and leaving off")

(import "service/model/app.inc")
(import "lib/agent/agent.inc")
(import "lib/agent/chat.inc")

;a server that is not a model, and talks of this test's own, in the home of the user of the tests
(defq mo_child (open-child "tests/service/data/model_server.lisp" +kn_call_pin) mo_reply (mail-mbox))
(mail-send mo_child mo_reply)
(defq mo_url (cat "http://127.0.0.1:" (ifn (mail-read-timeout mo_reply (* 5 +second)) "0") "/v1") mo_told (list) mo_ids (list)
	mo_tell (lambda (kind text) (if (nql kind :wait) (push mo_told (list kind text))) :nil)
	mo_say (lambda (agent words) (clear mo_told) (defq why (. agent :say words)) (unless (some (# (eql %0 (get :id agent))) mo_ids) (push mo_ids (get :id agent)))
		(if why (push mo_told why)) why))

(assert-list-eq "how much of a model is loaded, and that there is no server" '("model loading 25%" "no server") (list (chat-state mo_url) (chat-state "http://127.0.0.1:1/v1")))

(defq mo_agent (Agent mo_url :nil mo_tell))
(assert-eq "asked, it ends of its own accord" :nil (mo_say mo_agent "hello"))
(assert-list-eq "and what it thinks and says is told in its order" '((:thought "Hm") (:text "2 heard")) mo_told)
(defq mo_other (Agent mo_url :nil mo_tell))
(mo_say mo_other "another")
(mo_say mo_agent "run files LLM.md")
(assert-list-eq "a tool it calls is run here, and it goes on with what that gave"
	'((:text "I run it") (:command "files LLM.md") (:output "LLM.md\n") (:text "It printed ") (:text "LLM.md\n")) mo_told)
(defq mo_last (Agent mo_url :nil mo_tell "last"))
(mo_say mo_last "and")
(assert-list-eq "the last session is carried on with, all that was said in it heard" (list (get :id mo_agent) '((:thought "Hm") (:text "8 heard")))
	(list (get :id mo_last) mo_told))
(assert-list-eq "the sessions there are, the last spoken in first" '("hello" "another")
	(map (const second) (filter (lambda ((id &ignore)) (some (# (eql %0 id)) mo_ids)) (model-sessions))))

;a change it asks for, said no to and then yes
(defq mo_file (cat "tests/scratch/tmp_model_" (str (pii-time)) ".txt") mo_answer :no mo_shown ""
	mo_hands (Agent mo_url :nil (lambda (kind text) (when (eql kind :change) (setq mo_shown text) mo_answer)))
	mo_line (cat "run edit -c \q(when (edit-find {two}) (edit-cursors) (edit-insert {2}))\q " mo_file))
(save "one\ntwo\n" mo_file)
(mo_say mo_hands mo_line)
(assert-list-eq "a change is shown, and not made if the answer is no" '(:t "one\ntwo\n") (list (found? mo_shown "< two\n---\n> 2") (load mo_file)))
(setq mo_answer :yes)
(mo_say mo_hands mo_line)
(assert-eq "and made if it is yes" "one\n2\n" (load mo_file))
(pii-remove mo_file)

;a server asks for a key, and another will not be told how hard to think
(defq mo_keyed (Agent mo_url :nil mo_tell :nil "k-1"))
(mo_say mo_keyed "who asks")
(assert-list-eq "the key goes with what is asked" '((:text "[Bearer k-1]")) mo_told)
(assert-eq "what it will not be told is left out, and it is asked again" :nil (mo_say mo_keyed "not so hard"))

(defq mo_stop (Agent mo_url :nil (lambda (kind text) (if (eql kind :text) :stop))))
(assert-eq "told to, it leaves off" "stopped" (mo_say mo_stop "for ever"))
(assert-eq "no such session" "there is no such session" (. (Agent mo_url :nil mo_tell "../x") :say "a"))
(assert-eq "no server" "no model answers at http://127.0.0.1:9/v1" (mo_say (Agent "http://127.0.0.1:9/v1" :nil mo_tell) "a"))
(mail-send mo_child "")
(each (# (pii-remove (cat "usr/" (ifn (get '*env_node_user*) (load "usr/current")) "/talk_" %0 ".tre"))) mo_ids)
