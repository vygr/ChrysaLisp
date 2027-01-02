;one question of the window's: the agent asked, and what it says and does mailed there as it does it. On the window's
;node, so that what it mails comes in its order and it can see that the window is still there

(import "lib/agent/agent.inc")

(defun main ()
	(when (defq msg (child-said))
		(defq job (str-tree msg) key (pfind job :key) window (hex-decode (pfind job :window)) own (list (task-mbox))
			agent (Agent (pfind job :url) :nil (lambda (kind text)
					(if (nql kind :wait) (mail-send window (tree-str (pmap :key key :kind kind :text text))))
					(if (or (mail-poll own) (not (mail-validate window))) :stop))
				(pfind job :session))
			why (. agent :say (pfind job :words)))
		(mail-send window (tree-str (pmap :key key :end :t :why why :session (get :id agent) :timings (get :timings agent))))))
