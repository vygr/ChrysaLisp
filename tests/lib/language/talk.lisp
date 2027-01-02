(report-header "A talk with a model this machine has")

(import "lib/language/talk.inc")

(defq tk_tool (pmap :type "function" :function (pmap :name "run" :parameters (pmap :type "object" :properties (pmap :command (pmap :type "string") :many (pmap :type "integer")))))
	tk_laid (talk-laid (pmap :reasoning_effort "low" :tools (list tk_tool) :messages (list (pmap :role "system" :content "Be good.") (pmap :role "user" :content "hi")
		(pmap :role "assistant" :content "I look\n" :tool_calls (list (pmap :id "1" :function (pmap :name "run" :arguments "{\qcommand\q:\qls\q}"))))
		(pmap :role "tool" :tool_call_id "1" :content "a.b")))))
;a text that looks like one of the tokens that are no text is a text, only a sym is one
(assert-list-eq "laid out as the model was taught a talk is, and what it is told of itself apart"
	'(6 "system\nBe good." (<|im_start|> "user\nhi" <|im_end|> "\n" <|im_start|> "assistant\n" <think> </think> "I look" <tool_call>
		"\n<function=run>\n<parameter=command>\nls\n</parameter>\n</function>\n" </tool_call> <|im_end|> "\n" <|im_start|> "tool\na.b\n" <|im_end|> "\n" <|im_start|> "assistant\n" <think>))
	(list (length (filter (const sym?) (first tk_laid))) (last (filter! (const str??) (first tk_laid) 0 -3)) (second tk_laid)))
(assert-true "a tool is said in JSON with its spaces" (some (# (and (str?? %0) (found? %0 "{\qtype\q: \qfunction\q, \qfunction\q: {\qname\q: \qrun\q, "))) (first tk_laid)))
(assert-list-eq "a tool it calls: a text as it is, its own ends of lines too, and a number as one" '("run" "{\qcommand\q:\qa \\\qb\\\q > c\\n\q,\qmany\q:12}")
	(talk-given "\n<function=run>\n<parameter=command>\na \qb\q > c\n\n</parameter>\n<parameter=many>\n12\n</parameter>\n</function>\n" (list tk_tool)))
(assert-list-eq "a character that is not all there yet waits" '(1 1 4 4 6) (map (const talk-whole) '("a\xe2" "a\xe2\x80" "a\xe2\x80\x94" "a\xe2\x80\x94\xf0\x9f\x99" "a\xe2\x80\x94\xc3\xa9")))
