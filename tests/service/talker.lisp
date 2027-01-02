;assures service/talker/app service/talker/app_impl
(report-header "The service that has a model of this machine's own")

(import "lib/agent/chat.inc")

;it is started by who asks, says what is wrong, and is there for the next
(defq tr_heard (list) tr_ask (# (get :why (chat-ask %0 (pmap :messages (list (pmap :role "user" :content "hi"))) (lambda (kind text) (push tr_heard kind) (if (eql %1 :stop) :stop))))))
(assert-list-eq "a folder with no model in it, and then another" '("there is no model in /no/such/a" "there is no model in /no/such/b") (map (# (tr_ask %0 :nil)) '("/no/such/a" "/no/such/b")))
(assert-eq "and it has none in memory" "model unloaded" (chat-state "/no/such/a"))
