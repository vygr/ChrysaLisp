(report-header "The Model service: sessions, tools, and leaving off")

(import "service/model/app.inc")
(import "lib/agent/agent.inc")

;a server that is not a model, and talks of this test's own, in the home of the user of the tests
(defq mo_child (open-child "tests/service/data/model_server.lisp" +kn_call_pin) mo_reply (mail-mbox))
(mail-send mo_child mo_reply)
(defq mo_url (cat "http://127.0.0.1:" (ifn (mail-read-timeout mo_reply (* 5 +second)) "0") "/v1") mo_told (list) mo_ids (list)
	mo_tell (lambda (kind text) (if (nql kind :wait) (push mo_told (list kind text))) :nil)
	mo_say (lambda (agent words) (clear mo_told) (defq why (. agent :say words)) (unless (some (# (eql %0 (get :id agent))) mo_ids) (push mo_ids (get :id agent)))
		(if why (push mo_told why)) why))

(defq mo_agent (Agent mo_url :nil mo_tell))
(assert-eq "asked, it ends of its own accord" :nil (mo_say mo_agent "hello"))
(assert-list-eq "and what it thinks and says is told in its order" '((:thought "Hm") (:text "2 heard")) mo_told)
(defq mo_other (Agent mo_url :nil mo_tell))
(mo_say mo_other "another")
(mo_say mo_agent "look")
(assert-list-eq "a tool it calls is run here, and it goes on with what that gave"
	'((:text "I look") (:command "files LLM.md") (:output "LLM.md\n") (:text "It printed ") (:text "LLM.md\n")) mo_told)
(defq mo_last (Agent mo_url :nil mo_tell "last"))
(mo_say mo_last "and")
(assert-list-eq "the last session is carried on with, all that was said in it heard" (list (get :id mo_agent) '((:thought "Hm") (:text "8 heard")))
	(list (get :id mo_last) mo_told))
(assert-list-eq "the sessions there are, the last spoken in first" '("hello" "another")
	(map (const second) (filter (lambda ((id &ignore)) (some (# (eql %0 id)) mo_ids)) (model-sessions))))

(defq mo_stop (Agent mo_url :nil (lambda (kind text) (if (eql kind :text) :stop))))
(assert-eq "told to, it leaves off" "stopped" (mo_say mo_stop "for ever"))
(assert-eq "no such session" "there is no such session" (. (Agent mo_url :nil mo_tell "../x") :say "a"))
(assert-eq "no server" "no model answers at http://127.0.0.1:9/v1" (mo_say (Agent "http://127.0.0.1:9/v1" :nil mo_tell) "a"))
(mail-send mo_child "")
(each (# (pii-remove (cat "usr/" (ifn (get '*env_node_user*) (load "usr/current")) "/talk_" %0 ".tre"))) mo_ids)
