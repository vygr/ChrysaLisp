(report-header "HTTP: a get, a moved address followed, JSON, and a task of its own")

;a server of this test's own, a task that takes a connection at a time and
;answers each get by its path, on a port of this machine
(import "lib/net/http.inc")
(import "lib/net/json_get.inc")
(import "lib/task/away.inc")

(ensure-net-service)
(defq ht_port 0 ht_child (open-child "tests/lib/net/data/http_server.lisp" +kn_call_pin) ht_reply (mail-mbox))
(mail-send ht_child ht_reply)
(defq ht_port (str-to-num (ifn (mail-read-timeout ht_reply (* 5 +second)) "0")) ht_site (str "http://127.0.0.1:" ht_port))
(assert-true "the server is up" (> ht_port 0))

(defun ht-get (path &optional dest)
	; (ht-get path [dest]) -> :nil | (status body)
	(if (defq resp (http-get (cat ht_site path) :nil dest))
		(list (pfind resp :status) (if dest "" (http-body-str resp)))))

(assert-list-eq "a get" '(200 "hello") (ht-get "/hello"))
(assert-list-eq "one that has moved, to a path of the host" '(200 "hello") (ht-get "/moved"))
(assert-list-eq "to a whole address" '(200 "hello") (ht-get "/moved_far"))
(assert-list-eq "round and round is followed so often and no more" '(302 "round") (ht-get "/round"))
(assert-list-eq "one that is not there" '(404 "none") (ht-get "/nothing"))
(defq ht_sink (memory-stream))
(ht-get "/moved" ht_sink)
(stream-seek ht_sink 0 +from_start)
(assert-eq "only the thing itself goes to a stream, not the page that says it moved" "hello" (read-blk ht_sink 100))

(assert-eq "JSON, an object" 3 (pfind (json-get (cat ht_site "/object")) :a))
(assert-list-eq "an array" '(1 2) (json-get (cat ht_site "/array")))
(assert-list-eq "not JSON, broken, and an error's page of it" '(:nil :nil :nil)
	(map (# (json-get (cat ht_site %0))) '("/hello" "/broken" "/refused")))

;the same by a task of its own, what it comes to mailed
(task-away "lib/net/json_get.inc" (list 'json-get (cat ht_site "/array")) ht_reply)
(assert-list-eq "by a task of its own" '(1 2) (away-value (mail-read-timeout ht_reply (* 10 +second))))
(task-away "lib/net/json_get.inc" '(throw "ht, a test" 0) ht_reply)
(assert-eq "one that throws is :nil" :nil (away-value (mail-read-timeout ht_reply (* 10 +second))))

(mail-send ht_child "")
(assert-eq "the server gone" "gone" (mail-read-timeout ht_reply (* 5 +second)))
