(import "lib/agent/agent.inc")

(report-header "A helper that is a language model")

(assert-list-eq "what reads may be run, and a pipe of it" '(:nil :nil :nil) (map (const agent-refuses)
	'("cat LLM.md" "files lib/ .inc | grep -f -n \qrm | x/ \q | head -c 3" "grep \q a/ \q LLM.md")))
(assert-list-eq "but not one other, wherever it is in the line, nor nothing" '("rm" "save" "lisp" "../apps/x" "missing") (map (# (elem-get (split (ifn (agent-refuses %0) "a b c d") " ") 3))
	'("rm LLM.md" "cat LLM.md | save x.md" "cat LLM.md ! lisp" "../apps/x" "cat LLM.md |")))
(assert-list-eq "an edit is one at the end of a line, and all before it only reads" '(:t :nil :t) (list (agent-edits? "files a/ | edit -c \q(a)\q") (agent-edits? "edit x | cat")
	(found? (agent-refuses "rm x | edit -c \q(a)\q" :t) "there is no rm")))
(assert-true "a folder is told of, as one that reads files says nothing of it" (found? (agent-refuses "grep -n \qx\q lib/") "files lib/"))
(assert-eq "what it prints comes back" "b\n" (agent-run "files LLM.md | sed -x -e \q.*\q -r b" (lambda () :nil)))
(assert-true "one that is stopped says so" (found? (agent-run "files . .inc | grep -f \qzzqq\q" (lambda () :stop)) "stopped"))
(assert-true "and one that says too much is cut" (<= +agent_most (length (agent-run "cat class/lisp/root.inc" (lambda () :nil))) (+ +agent_most 100)))
