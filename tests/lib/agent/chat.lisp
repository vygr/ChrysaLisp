(import "lib/agent/chat.inc")

(report-header "A talk with a language model")

(defq tc_heard (list) tc_reply (Chat-reply (lambda (kind said) (push tc_heard kind said)))
	tc_line (lambda (said) (cat "data: " (json-from-tre said) "\n\n"))
	tc_says (lambda (delta &optional ended) (tc_line (pmap :choices (list (pmap :delta delta :finish_reason ended)))))
	tc_calls (lambda (at id name given) (tc_says (pmap :tool_calls (list (pmap :index at :id id :function (pmap :name name :arguments given))))))
	tc_all (cat ": wait\n\n" (tc_says (pmap :role "assistant" :content "")) (tc_says (pmap :reasoning_content "Hm")) (tc_says (pmap :content "It is\n")) (tc_says (pmap :content "so."))
		(tc_calls 0 "c1" "run" "") (tc_calls 1 "c2" "run" "{}") (tc_calls 0 :nil :nil "{\qa\q:") (tc_calls 0 :nil :nil "1}") (tc_says (pmap) "tool_calls") "data: [DONE]\n\n"))
;as a network has it, cut anywhere
(each (# (. tc_reply :feed (slice tc_all %0 (min (length tc_all) (+ %0 7))))) (filter (# (= (% %0 7) 0)) (map! (const !) '() 0 (length tc_all))))
(assert-list-eq "what it thinks and says is told a bit at a time, in its order" '(:thought "Hm" :text "It is\n" :text "so.") tc_heard)
(assert-list-eq "two tools called side by side, each of several bits" '(("c1" "run" "{\qa\q:1}") ("c2" "run" "{}")) (get :calls tc_reply))
(assert-eq "and why it ended" "tool_calls" (get :ended tc_reply))
(. tc_reply :feed (tc_line (pmap :error (pmap :message "too long"))))
(assert-eq "what went wrong is known" "too long" (get :why tc_reply))
