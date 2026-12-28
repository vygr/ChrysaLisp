;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; What the parts of the network agree on, for VP and for Lisp: the Net
; service, its door and gate, the tasks of a link, and the host's calls
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "sys/crypto/struct.inc")

;where a machine listens: the TCP port of its links, the UDP port of the
;others' beacons, and the UDP port of 127.0.0.1 where a session of it that
;gave the first to a desktop hears that it is free again
(defq +mesh_tcp_port 3333 +disco_udp_port 3334 +mesh_take_port 3335)

;what (net-poll) answers of a handle, there is something to read, it can be
;written to, it has gone wrong: net_poll_in and on, src/host/net.cpp
(bits +net_poll 0
	(bit in out error))

;the room for an address the host writes as text, net_ip_size of
;src/host/net.cpp
(defq +net_ip_size 64)

;what service/net/conn, the first task of a link, is started with: its
;connection, 1 if it is sealed, and the key it seals with and the one it
;opens with, zeros if it is not
(structure +net_conn 0
	(long handle sealed)
	(struct send_key +aead_key_size)
	(struct recv_key +aead_key_size))

;what is known of a link, as (net-links) gives it: the kernel's own record,
;lk_node of sys/link/class.inc. The node at the other end, the machine it
;is on, how many tasks it has, its process if it is on this machine, and
;the bytes of mail this node has sent on the link, which only grows, and 1
;if it is over the network
(structure +link 0
	(struct peer_node +node_id_size)
	(struct peer_system +node_id_size)
	(uint peer_tasks peer_pid)
	(long sent remote))
