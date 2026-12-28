(report-header "Net: the host's sockets from Lisp, over the loopback")
(import "service/net/door.inc")
(import "./././net/listen.inc")

(ffi "service/net/lisp_init" ns-init)
(ffi "service/net/lisp_deinit" ns-deinit)
(ffi "service/net/lisp_udp_bind" ns-udp-bind)
(ffi "service/net/lisp_udp_send" ns-udp-send)
(ffi "service/net/lisp_udp_recv" ns-udp-recv)
(ffi "service/net/lisp_links" ns-links)
(ffi "service/net/lisp_drop" ns-drop)

(defun ns-until (is)
	; (ns-until is) -> val
	;what (is) gives when it is not :nil or a 0, waited for as long as it takes
	(while (or (not (defq got (is))) (eql got 0)) (task-sleep 1000))
	got)
(defun ns-can (handle flag)
	(ns-until (lambda () (bits? (net-poll handle) flag))))

(assert-eq "the sockets are started, as often as asked" 0 (ns-init))

;a connection: who dials, who listens, and who is accepted
(bind '(ns_port ns_listener) (test-listen 31700))
(assert-true "a listener" (> ns_listener 0))
(assert-eq "a port that is had is not had again" 0 (net-listen ns_port))
(assert-eq "none to accept yet" 0 (net-accept ns_listener))
(defq ns_a (net-connect "127.0.0.1" ns_port) ns_b (ns-until (lambda () (net-accept ns_listener))))
(ns-can ns_a +net_poll_out)
(assert-eq "nothing to read yet is nothing, and no end" "" (net-recv ns_b 100))
(assert-eq "nothing is ready to read" :nil (bits? (net-poll ns_b) +net_poll_in))
(assert-eq "sent, how many bytes" 6 (net-send ns_a "ab\x00cde"))
(ns-can ns_b +net_poll_in)
(assert-eq "no more read than is asked for" "ab" (net-recv ns_b 2))
(assert-eq "and then the rest, a 0 in it" "\x00cde" (net-recv ns_b 100))
(net-send ns_b "back")
(ns-can ns_a +net_poll_in)
(assert-eq "the other way" "back" (net-recv ns_a 100))
(assert-eq "closed" 0 (net-close ns_a))
(assert-eq "the once" -1 (net-close ns_a))
(ns-can ns_b +net_poll_in)
(assert-eq "its other end reads that it has ended" :nil (net-recv ns_b 100))
(each (const net-close) (list ns_b ns_listener))
;a dial with nobody there: the port was this test's
(defq ns_a (net-connect "127.0.0.1" ns_port))
(assert-true "nobody there is an error" (ns-can ns_a +net_poll_error))
(net-close ns_a)
(test-cases
	(net-poll ns_a) +net_poll_error
	(net-send ns_a "x") -1
	(net-recv ns_a 10) :nil
	(net-accept ns_a) 0
	(net-poll 0) +net_poll_error
	(net-poll -1) +net_poll_error
	(net-close 0) -1)

;UDP: one on a port the system gives, one on the first of its own that is
;free. Two may be let share one, so what comes is known by its words
(defq ns_said (cat "udp " (hex-encode (random-bytes 8))) ns_u1 (ns-udp-bind 0) ns_uport 31780 ns_u2 0)
(while (and (<= (setq ns_u2 (ns-udp-bind ns_uport)) 0) (< ns_uport 31844)) (++ ns_uport))
(assert-true "two of them" (and (> ns_u1 0) (> ns_u2 0)))
(assert-eq "nothing has come" :nil (ns-udp-recv ns_u1 100))
(assert-eq "sent, how many bytes" (length ns_said) (ns-udp-send ns_u1 "127.0.0.1" ns_uport ns_said))
(bind '(ns_data ns_from ns_back) (ns-until (lambda () (ns-udp-recv ns_u2 100))))
(assert-eq "what came" ns_said ns_data)
(assert-eq "and where from" "127.0.0.1" ns_from)
(ns-udp-send ns_u2 ns_from ns_back "to you")
(assert-eq "the port it came from is the one to answer to" "to you" (first (ns-until (lambda () (ns-udp-recv ns_u1 100)))))
(assert-eq "an address of no form is not sent to" -1 (ns-udp-send ns_u1 "not.an.address" ns_uport "x"))
(each (const net-close) (list ns_u1 ns_u2))
(assert-eq "one closed sends nothing" -1 (ns-udp-send ns_u1 "127.0.0.1" ns_uport "x"))
(assert-eq "and has nothing" :nil (ns-udp-recv ns_u1 100))

;the links of this node, each a record
(assert-true "each link a record" (every (# (= (length %0) +link_size)) (ns-links)))

(assert-error "init of nothing" (ns-init 1) "(net-init) wrong_types")
(assert-error "deinit of nothing" (ns-deinit 1) "(net-deinit) wrong_types")
(assert-error "a host is a str" (net-connect 1 2) "(net-connect host port) wrong_types")
(assert-error "a port to dial is a num" (net-connect "127.0.0.1" "80") "(net-connect host port) wrong_types")
(assert-error "a port to listen on is a num" (net-listen "80") "(net-listen port) wrong_types")
(assert-error "accept of a handle" (net-accept) "(net-accept handle) wrong_types")
(assert-error "send of a str" (net-send 0 1) "(net-send handle str) wrong_types")
(assert-error "recv of a handle and how many" (net-recv 0) "(net-recv handle max_len) wrong_types")
(assert-error "close of a handle" (net-close "1") "(net-close handle) wrong_types")
(assert-error "poll of a handle" (net-poll :nil) "(net-poll handle) wrong_types")
(assert-error "udp bind of a port" (ns-udp-bind) "(net-udp-bind port) wrong_types")
(assert-error "udp send of all four" (ns-udp-send 0 "127.0.0.1" "x") "(net-udp-send handle host port str) wrong_types")
(assert-error "udp recv of a handle and how many" (ns-udp-recv 0 "1") "(net-udp-recv handle max_len) wrong_types")
(assert-error "links of nothing" (ns-links 1) "(net-links) wrong_types")
(assert-error "drop of nothing" (ns-drop 1) "(net-drop) wrong_types")
