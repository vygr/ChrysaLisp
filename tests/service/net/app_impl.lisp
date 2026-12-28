(report-header "Net: the service, what it answers, on a machine that has no key")
(import "service/net/app.inc")
(import "service/net/door.inc")

;a service of this test's own, its name the test's and not @Net, as one of
;a session that keeps to itself and has a system id of its own: it does not
;read the machine's key, so it is on no network. It stops at a mail of
;nothing, where the machine's never does, and lets go of no socket but this
;test's
(defq ni_ready (mail-mbox) ni_done (mail-mbox) ni_name (cat "@NetTest" (hex-encode (slice ni_ready 0 4))))
(open-task (str `(progn
	(ffi "sys/mail/lisp_declare" ni-declare)
	(ffi "sys/mail/lisp_read" ni-read)
	(defq main :nil *env_node_sid* :t *env_node_solo* :t
		mail-declare (lambda (mbox name info) (ni-declare mbox ,ni_name info))
		mail-read (lambda (mbox) (if (eql (defq msg (ni-read mbox)) "") (throw "told to stop" :nil) msg)))
	(import "service/net/app_impl.lisp")
	(mail-send (hex-decode ,(hex-encode ni_ready)) (task-mbox))
	(catch (main) :t)
	(mail-send (hex-decode ,(hex-encode ni_done)) "gone")))
	(task-nodeid) +kn_call_pin 0 (mail-mbox))
(defq ni_svc (mail-read ni_ready))

(defun ni-ask (kind size &rest more)
	; (ni-ask kind size [msg text]) -> answer
	;asked, and what is answered, as long as it takes
	(bind '(&optional msg text) more)
	(defq reply (mail-mbox) msg (ifn msg (str-alloc size)))
	(mail-send ni_svc (cat (setf-> msg (+net_rpc_type kind) (+net_rpc_reply_id reply)) (ifn text "")))
	(mail-read reply))
(defun ni-status (&rest args)
	(net-status (apply ni-ask args)))
(defun ni-lines (kind size)
	;the parts of each line of an answer
	(map (# (split %0 " ")) (split (slice (ni-ask kind size) +net_rpc_reply_size -1) "\n")))

;with no key there is no link, no beacon and no mesh, and it is said
(assert-eq "no link to dial" -1 (ni-status +net_rpc_type_link +net_rpc_link_size :nil "127.0.0.1:1"))
(assert-eq "nor to listen for" -1 (ni-status +net_rpc_type_link +net_rpc_link_size :nil ":1"))
(assert-eq "no beacon" -1 (ni-status +net_rpc_type_beacon +net_rpc_beacon_size (setf-> (str-alloc +net_rpc_beacon_size) (+net_rpc_beacon_port 1))))
(assert-eq "no mesh" -1 (ni-status +net_rpc_type_discover +net_rpc_discover_size (setf-> (str-alloc +net_rpc_discover_size) (+net_rpc_discover_udp 0))))
(assert-list-eq "so no peers are known" '() (ni-lines +net_rpc_type_peers +net_rpc_peers_size))

;a machine a door closed on: where, what it said, as (net-refused) tells it.
;The last of each where, and the last 8 of them
(defun ni-refused (where head)
	(mail-send ni_svc (cat (setf-> (str-alloc +net_rpc_refused_size) (+net_rpc_type +net_rpc_type_refused)) where " " (hex-encode head))))
(assert-list-eq "none refused yet" '() (ni-lines +net_rpc_type_refusals +net_rpc_refusals_size))
(each! (# (ni-refused (cat "host" (str (!)) ":3333") "CLDOOR2")) '() 0 9)
(ni-refused "host3:3333" "CLDOOR3\x09\x00")
(defq ni_lines (ni-lines +net_rpc_type_refusals +net_rpc_refusals_size))
(assert-list-eq "the last 8, one asked again the last of them"
	(map (# (cat "host" (str %0) ":3333")) '(1 2 4 5 6 7 8 3)) (map (const first) ni_lines))
(assert-eq "what it said last, its bytes" "CLDOOR3\x09\x00" (hex-decode (to-upper (second (last ni_lines)))))
(assert-true "and how long ago, in seconds" (<= 0 (str-to-num (third (last ni_lines))) 600))

;a listener, a dial to it, the offer taken, and what each says to the other
(defq ni_offers (mail-mbox) ni_port 31900 ni_listener 0)
(defun ni-listen (port)
	(ni-ask +net_rpc_type_listen +net_rpc_listen_size (setf-> (str-alloc +net_rpc_listen_size)
		(+net_rpc_listen_accept_mbox ni_offers) (+net_rpc_listen_port port))))
(defun ni-open (port)
	; (ni-open port) -> (in out) | :nil
	(defq in (in-stream))
	(net-joined (ni-ask +net_rpc_type_connect +net_rpc_connect_size (setf-> (str-alloc +net_rpc_connect_size)
		(+net_rpc_connect_client_in_mbox (in-mbox in)) (+net_rpc_connect_port port)) "127.0.0.1") in))
(defun ni-accept (handle)
	; (ni-accept handle) -> (in out) | :nil
	(defq in (in-stream))
	(net-joined (ni-ask +net_rpc_type_accept +net_rpc_accept_size (setf-> (str-alloc +net_rpc_accept_size)
		(+net_rpc_accept_client_in_mbox (in-mbox in)) (+net_rpc_accept_conn_handle handle))) in))
(while (and (/= (net-status (defq ni_said (ni-listen ni_port))) 0) (< ni_port 31964)) (++ ni_port))
(setq ni_listener (getf ni_said +net_rpc_reply_handle))
(assert-true "a port listened on, and its handle" (> ni_listener 0))
(assert-eq "a port that is had is not had again" -1 (net-status (ni-listen ni_port)))
(assert-eq "no such connection offered" :nil (ni-accept 0))
(assert-true "a dial is made" (defq ni_dialled (ni-open ni_port)))
(defq ni_offer (mail-read ni_offers) ni_handle (getf ni_offer +net_msg_offer_conn_handle))
(assert-eq "who listens is offered it" +net_type_offer (getf ni_offer +net_msg_offer_type))
(assert-true "and has it" (defq ni_taken (ni-accept ni_handle)))
(assert-eq "the once" :nil (ni-accept ni_handle))
(bind '((ni_in ni_out) (ni_there ni_back)) (list ni_dialled ni_taken))
(write-line ni_out "from who dialled") (stream-flush ni_out)
(assert-eq "one way" "from who dialled" (read-line ni_there))
(write-line ni_back "from who listened") (stream-flush ni_back)
(assert-eq "and the other" "from who listened" (read-line ni_in))
;one end let go of, the other's stream ends
(net-close-rpc ni_dialled)
(setq ni_dialled :nil ni_in :nil ni_out :nil)
(assert-eq "an end let go of, the other's ends" :nil (read-line ni_there))
(net-close ni_listener)
(assert-eq "nobody there, and it is said" :nil (ni-open ni_port))

(mail-send ni_svc "")
(mail-read ni_done)
