;a stand in for the server of a language model, tests/service/model.lisp. Sent a mailbox, it says there the port it
;is on, and at the next mail goes. It has a model called pretend, and what it says is by the last that was said to it

(import "service/net/app.inc")
(import "lib/net/json.inc")

(defun ms-bit (delta &optional ended)
	(cat "data: " (json-from-tre (pmap :choices (list (pmap :delta delta :finish_reason ended)))) "\n\n"))

(defun ms-says (messages)
	;the bits of its answer, each a string
	(defq said (last messages) words (pfind said :content))
	(cond
		((eql (pfind said :role) "tool")
			(list (ms-bit (pmap :content "It printed ")) (ms-bit (pmap :content words) "stop")))
		((starts-with "run " words)
			(list (ms-bit (pmap :content "I run it")) (ms-bit (pmap :tool_calls (list (pmap :index 0 :id "c1" :function (pmap :name "run"
				:arguments (json-from-tre (pmap :command (slice words 4 -1))))))) "tool_calls")))
		((eql words "who asks") (list (ms-bit (pmap :content (cat "[" ms_asks "]")) "stop")))
		((eql words "for ever") (map! (# (ms-bit (pmap :content "on "))) '() 0 150))
		(:t (list (ms-bit (pmap :reasoning_content "Hm")) (ms-bit (pmap :content (str (length messages) " heard")) "stop")))))

(defun ms-answer (in out)
	(defq line (read-line in) size 0 ms_asks "")
	(while (and (defq head (read-line in)) (nempty? (defq head (trim-end head "\r"))))
		(if (starts-with "authorization:" (to-lower head)) (setq ms_asks (trim (slice head (const (length "authorization:")) -1))))
		(if (starts-with "content-length:" (to-lower head)) (setq size (str-to-num (trim (slice head (const (length "content-length:")) -1))))))
	(cond
		((starts-with "GET" line)
			;its models, or how it is, a quarter of its weights loaded
			(defq body (json-from-tre (if (starts-with "GET /status" line)
				(pmap :weights (pmap :released :t :restoring :t) :memory_actual (pmap :current_bytes 25)
					:memory_plan (pmap :model (pmap :memory (pmap :target_weights_bytes 80 :draft_weights_bytes 20))))
				(pmap :data (list (pmap :id "pretend"))))))
			(write-blk out (cat "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: " (str (length body)) "\r\n\r\n" body)))
		(:t (defq body "")
			(while (< (length body) size) (setq body (cat body (read-blk in (- size (length body))))))
			;one that will not be told how hard to think
			(defq asked (json-to-tre body) hard (and (pfind asked :reasoning_effort) (eql (pfind (last (pfind asked :messages)) :content) "not so hard")))
			(write-blk out (cat "HTTP/1.1 " (if hard "400 Bad Request" "200 OK") "\r\nConnection: close\r\nTransfer-Encoding: chunked\r\n\r\n"))
			(catch (each (lambda (bit)
						(write-blk out (cat (int-to-hex-str (length bit)) "\r\n" bit "\r\n")) (stream-flush out) (task-sleep 20000))
					(if hard (list (json-from-tre (pmap :error (pmap :message "no such parameter: reasoning_effort"))))
						(push (ms-says (pfind asked :messages)) "data: [DONE]\n\n")))
				:t)
			(write-blk out "0\r\n\r\n")))
	(stream-flush out))

(defun main ()
	(when (defq reply (child-said))
		(defq offers (mail-mbox) port :nil tries 0 running :t)
		(until (or port (= (++ tries) 20))
			(defq at (+ 20000 (random 10000)))
			(if (net-listen-rpc at offers) (setq port at)))
		(mail-send reply (str (ifn port 0)))
		(while (and port running)
			(if (= (mail-select (list (task-mbox) offers)) 0)
				(setq running :nil)
				(if (defq conn (net-accept-rpc (mail-read offers))) (ms-answer (first conn) (second conn)))))))
