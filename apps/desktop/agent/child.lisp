;one question of the window's: the agent asked, and what it says and does mailed there as it does it. On the window's
;node, so that what it mails comes in its order and it can see that the window is still there

(import "lib/agent/agent.inc")

(defun answer-wait ()
	; (answer-wait) -> :yes | :no | :stop
	;what the user says of a change, for as long as they take, if the window is still there
	(defq said :nil)
	(while (and (not said) (mail-validate window)) (setq said (mail-read-timeout (task-mbox) +second)))
	(case said ("yes" :yes) ("no" :no) (:t (setq stopped :t) :stop)))

(defun main ()
	(when (defq msg (child-said))
		(defq job (str-tree msg) key (pfind job :key) window (hex-decode (pfind job :window)) own (list (task-mbox)) stopped :nil
			agent (Agent (pfind job :url) (pfind job :model) (lambda (kind text)
					(if (nql kind :wait) (mail-send window (tree-str (pmap :key key :kind kind :text text))))
					(cond
						((or stopped (not (mail-validate window))) :stop)
						((eql kind :change) (answer-wait))
						((or (eql kind :picture) (eql kind :piece)) :shown)
						((mail-poll own) (setq stopped :t) :stop)))
				(pfind job :session) (pfind job :api_key))
			why (. agent :say (pfind job :words)))
		(mail-send window (tree-str (pmap :key key :end :t :why why :session (get :id agent) :timings (get :timings agent))))))
