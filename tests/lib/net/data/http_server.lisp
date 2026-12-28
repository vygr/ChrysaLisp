;the server of tests/lib/net/http.lisp. Sent a mailbox, it says there the
;port it is on, answers the get of each connection by its path, and at the
;next mail goes, and says so
(import "service/net/app.inc")

(defq +pages ''(("/hello" 200 "hello" "") ("/moved" 301 "moved" "/hello")
	("/moved_far" 302 "moved" "http://127.0.0.1:%/hello") ("/round" 302 "round" "/round")
	("/object" 200 "{\qa\q: 3}" "") ("/array" 200 " [1, 2]" "") ("/broken" 200 "{\qa\q: [" "")
	("/refused" 429 "{\qa\q: 3}" "")))

(defun serve (conn port)
	;the one get of a connection answered, and the connection let go of
	(bind '(in out) conn)
	(when (defq line (read-line in))
		(defq path (second (split line " ")) page (some (# (if (eql (first %0) path) %0)) +pages))
		(while (and (defq head (read-line in)) (nql (trim-end head "\r") "")))
		(bind '(& status body to) (ifn page (list "" 404 "none" "")))
		(write-blk out (cat "HTTP/1.1 " (str status) " So\r\nConnection: close\r\nContent-Length: " (str (length body)) "\r\n"
			(if (eql to "") "" (cat "Location: " (join (split to "%") (str port)) "\r\n")) "\r\n" body))
		(stream-flush out)))

(defun main ()
	(when (defq reply (child-said))
		(defq offers (mail-mbox) port :nil tries 0 running :t)
		(until (or port (= (++ tries) 20))
			(defq at (+ 20000 (random 20000)))
			(if (net-listen-rpc at offers) (setq port at)))
		(mail-send reply (str (ifn port 0)))
		(while (and port running)
			(if (= (mail-select (list (task-mbox) offers)) 0)
				(setq running :nil)
				(if (defq conn (net-accept-rpc (mail-read offers))) (serve conn port))))
		(mail-send reply "gone")))
