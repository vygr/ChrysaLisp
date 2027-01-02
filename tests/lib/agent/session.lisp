(import "lib/agent/session.inc")

(report-header "A session with a language model")

(defq sn_it (session-new "1") sn_talk (# (map (lambda (message) (list (pfind message :role) (pfind message :content))) (. sn_it :find :talk))))
(session-answer (session-words sn_it "look at it") "I look" '(("c1" "run" "{}") ("c2" "run" "{}")))
(assert-eq "its title is the first that was said" "look at it" (. sn_it :find :title))
(session-outputs sn_it '(("c2" "two")))
(assert-list-eq "each tool it called has an answer, run or not, in the order they were called"
	'(("user" "look at it") ("assistant" "I look") ("tool" "(it was not run)") ("tool" "two")) (sn_talk))
(session-answer sn_it "so" '(("c3" "run" "{}")))
(session-words sn_it "no, stop")
(assert-list-eq "one never answered is, before anything else is said" '(("assistant" "so") ("tool" "(it was not run)") ("user" "no, stop"))
	(slice (sn_talk) 4 -1))
(session-answer sn_it "" '(("c4" "run" "{}")))
(session-outputs sn_it (list (list "c4" (pad "" +session_most "much "))))
(session-trim sn_it)
(assert-list-eq "too much, and what was printed goes, but not that of what was asked last" '(:t :nil)
	(map (# (found? (second (elem-get (sn_talk) %0)) "no longer kept")) '(3 -2)))
