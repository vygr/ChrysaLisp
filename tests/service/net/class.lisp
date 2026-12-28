(report-header "Net: the class of the host's calls, and the packets of a link")

;the host's table is by the place of each call: one put in the middle of
;the methods and not of the table is another's call
(defq nc_host (filter (# (starts-with "(void*)host_net_" %0))
		(map (# (trim %0 (const (char-class " \t\r,")))) (split (load "src/host/net.cpp") "\n")))
	nc_calls (map (# (second (split %0 "\t :")))
		(filter (# (and (starts-with "\t(dec-method" %0) (found? %0 ":virtual"))) (split (load "service/net/class.inc") "\n"))))
(assert-list-eq "each method the host's call of its place" (map (# (slice %0 (length "(void*)host_net_") -1)) nc_host) nc_calls)

;the packets as docs/ai_digest/link_protocol.md has them, its numbers
;written out, and as sys/link/class.inc has the fragment and the record of
;a link that they carry the whole or the start of
(bind '(& *cpu* *abi*) (map (const sym) (split (load-path) "/")))
(defq nc_said (within-compile-env (lambda ()
	(include "lib/asm/func.inc")
	(include "sys/link/class.inc")
	(include "service/net/class.inc")
	(list
		(list "a wire header" (list +net_wire_hdr_length +net_wire_hdr_type +net_wire_hdr_size) '(0 4 8))
		(list "its types" (list +net_wire_type_ping +net_wire_type_frag) '(1 2))
		(list "a ping" (list +net_ping_pkt_wire_length +net_ping_pkt_wire_type +net_ping_pkt_peer_node_id
			+net_ping_pkt_peer_system_id +net_ping_pkt_task_count +net_ping_pkt_pad +net_ping_pkt_size) '(0 4 8 24 40 44 48))
		(list "what follows its header, the start of a link's record" (list +net_wire_hdr_size
				(+ +net_wire_hdr_size lk_node_peer_system_id) (+ +net_wire_hdr_size lk_node_task_count) +net_ping_payload_size)
			(list +net_ping_pkt_peer_node_id +net_ping_pkt_peer_system_id +net_ping_pkt_task_count 40))
		(list "a frag" (list +net_frag_pkt_wire_length +net_frag_pkt_wire_type +net_frag_pkt_dest +net_frag_pkt_src
			+net_frag_pkt_length +net_frag_pkt_offset +net_frag_pkt_total +net_frag_pkt_pad +net_frag_pkt_size) '(0 4 8 32 56 60 64 68 72))
		(list "what follows its header, a fragment's" (map (# (+ +net_wire_hdr_size %0))
				(list lk_frag_dest lk_frag_src lk_frag_length lk_frag_offset lk_frag_total lk_frag_size))
			(list +net_frag_pkt_dest +net_frag_pkt_src +net_frag_pkt_length +net_frag_pkt_offset +net_frag_pkt_total +net_frag_pkt_size))
		(list "the most a fragment carries" lk_data_size 6104)
		(list "a link's record, as Lisp has it" (list +link_peer_node +link_peer_system +link_peer_tasks +link_peer_pid +link_sent +link_remote +link_size)
			(list lk_node_peer_node_id lk_node_peer_system_id lk_node_task_count lk_node_peer_pid lk_node_sent lk_node_remote lk_node_size))))))
(assert-true "the class loads" nc_said)
(each (lambda ((name got want)) (assert-list-eq name want got)) nc_said)
