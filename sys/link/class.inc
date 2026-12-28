(include "././list/class.inc")
(include "././mail/class.inc")
(include "class/str/class.inc")
(include "sys/mem/class.inc")

(def-class :sys_link :nil
	(dec-method :link sys/link/link)
	(dec-method :in sys/link/in)
	(dec-method :out sys/link/out))

;;;;;;;;;;;;;;;;;
; link structures
;;;;;;;;;;;;;;;;;

;msg lk_data_size area max size when allocated as a string object
;allowing for heap pointer and null byte, rounded down for faster memcpy
;and fitted into an entire memory cell, 6104 ATM
;a peer that takes nothing from the link for the timeout is taken to be
;down. An emulated node runs some 10 times slower, so is given longer.
(defq lk_page_size 4096 lk_sleep_min 100 lk_sleep_max 800
	lk_sleep_idle 8000 lk_quiet 60 lk_bufs_per_chan 5
	lk_timeout (* 3 +second)
	lk_timeout_max (* 60 +second) lk_beat +second lk_stall 100000
	lk_data_size  (some! (lambda (%0) (if (>= %0 lk_page_size)
				(- %0 +str_size +long_size +sys_mem_header_size))) (list +mem_heap_cell_sizes)))

(enums lk_chan_status 0
	(enum ready ping frag skip))

;buffer transfer unit
(structure lk_buf 0
	(uint status length)
	(align))

;peer info. The task count is the peer's load, see sys/statics/class.inc.
;The process id is that of the peer of a shared memory link, which is on
;this machine, so the host can be asked if it is still running. Sent is
;the bytes of mail this node has put on the link, it only grows, how busy
;a link is is how fast. (net-links) gives these to Lisp, +link of
;service/net/struct.inc, the same fields
(structure lk_node 0
	(nodeid peer_node_id)
	(nodeid peer_system_id)
	(uint task_count peer_pid)
	(long sent)
	;1 if the link is over the network, 0 if it is shared memory
	(long remote)
	(align))

;the task count of a link that is closed: any of its tasks says so with
;it, and all of them go when they see it. And how many tasks a link is, one
;to wait and one each way, not counted as this node's load
(defq lk_closed -1 lk_tasks 3)

;what the :in and :out of a shared memory link are started with: its
;lk_node, the memory, 1 if this end is its owner, and the count of the two
;that are live, each takes itself off it as the last thing it does
(structure lk_params 0
	(ptr lk_node mem)
	(long is_owner)
	(ptr live))

;fragment info
(structure lk_frag 0
	(netid dest src)
	;pad is 0, written so, the ring has old data under it
	(uint length offset total pad)
	(align))

(structure lk_chan 0
	(struct data (* (+ lk_buf_size lk_frag_size lk_data_size) lk_bufs_per_chan)))

(structure lk_shmem 0
	(struct chan_1 lk_chan_size)
	; Negotiation "Towel" embedded in the alignment padding of chan_1
	(nodeid host_a)
	(nodeid host_b)
	(align lk_page_size)
	(struct chan_2 lk_chan_size))
