(report-header "Net: what the network's parts agree on, with the host and with the kernel")
(import "service/net/struct.inc")

;the host's names for what (net-poll) answers and for the room of an
;address, in its source: one made another there and not here is a poll
;taken for something else
(defq st_words (split (load "src/host/net.cpp") (const (char-class " \t\r\n,;{}"))))
(defun st-says (name)
	; (st-says name) -> :nil | num
	;the number the host has for a name
	(some (lambda (word is num) (and (eql word name) (eql is "=") (str-to-num num)))
		st_words (rest st_words) (slice st_words 2 -1)))
(test-cases
	(st-says "net_poll_in") +net_poll_in
	(st-says "net_poll_out") +net_poll_out
	(st-says "net_poll_error") +net_poll_error
	(st-says "net_ip_size") +net_ip_size)

;three ports, no two the one, below those a system gives out by itself
(defq st_ports (list +mesh_tcp_port +disco_udp_port +mesh_take_port))
(assert-eq "no two ports the same" 3 (length (unique (sort (cat st_ports) (const -)))))
(assert-true "each a port of its own to have" (every (# (< 1024 %0 32768)) st_ports))

;what a link is started with, a connection, whether it is sealed, and two
;keys, one for each way, that do not lie over each other
(defq st_conn (setf-> (str-alloc +net_conn_size)
	(+net_conn_handle 7) (+net_conn_sealed 1)
	(+net_conn_send_key (pad "" +aead_key_size "s")) (+net_conn_recv_key (pad "" +aead_key_size "r"))))
(assert-eq "its connection" 7 (getf st_conn +net_conn_handle))
(assert-eq "sealed" 1 (getf st_conn +net_conn_sealed))
(assert-eq "the key it seals with" (pad "" +aead_key_size "s") (getf st_conn +net_conn_send_key))
(assert-eq "the key it opens with" (pad "" +aead_key_size "r") (getf st_conn +net_conn_recv_key))
