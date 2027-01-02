;one question put to the server of a model, and what it says told to the service
;as it comes, a mail for all that came together. Any mail while it is at it is to leave off

(import "lib/agent/chat.inc")
(import "lib/collections/tree.inc")

(defun main ()
	(when (defq msg (child-said))
		(defq job (str-tree msg) service (hex-decode (pfind job :service)) own (list (task-mbox)) bits (list)
			tell (lambda (end)
				(mail-send service (tree-str (pmap :id (pfind job :id) :turn (pfind job :turn) :bits bits :end end)))
				(clear bits))
			url (pfind job :url) body (pfind job :body) model (ifn (pfind body :model) (chat-model url)))
		(cond
			((not model) (tell (pmap :why (cat "no model answers at " url) :text "" :calls '())))
			(:t (pinsert body :model model)
				(defq reply (chat-ask url body (lambda (kind text)
						(if (eql kind :wait) (tell :nil) (push bits (list kind text)))
						(if (mail-poll own) :stop))))
				(tell (pmap :why (get :why reply) :text (get :text reply) :calls (get :calls reply) :timings (get :timings reply) :model model))))))
