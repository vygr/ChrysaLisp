(report-header "Link wire: what a TCP link sends is what docs/ai_digest/link_protocol.md says, byte by byte")

;this node's end of a link is double, the Net service's door and link tasks;
;the other is a task here with a bare socket, that reads what comes and
;takes it apart by the document, its offsets and sizes written out here as
;numbers, not the code's names for them: a change to the code that the
;document does not have is caught. It says a node of its own, made up, so
;it changes the network for a moment, and is in tests/solo/
(import "service/net/door.inc")
(import "././net/listen.inc")
((ffi "service/net/lisp_init"))

(bind '(lw_port lw_listener) (test-listen 31573))
(defq lw_key (sha256 "link wire") lw_reply (mail-mbox) lw_node (random-bytes 16) lw_system (random-bytes 16))
(assert-true "a listener" (> lw_listener 0))

(defun lw-uint (s at) (code s 4 at))
(defun lw-zero? (s) (every (# (= (code %0) 0)) s))

;the other end, tests/net/link_wire_peer.lisp: dials, goes through the
;door by hand as the document says, and says to this task, a line at a
;time, what it was sent
(defq lw_peer (open-child "tests/net/link_wire_peer.lisp" +kn_call_pin))
(mail-send lw_peer (join (map (const hex-encode) (list lw_reply lw_key lw_node lw_system)) " "))
(mail-send lw_peer (str lw_port))

;this end, the real one: the door, then the link's own tasks
(defq lw_handle 0)
(while (<= lw_handle 0)
	(if (bits? (net-poll lw_listener) +net_poll_in) (setq lw_handle (net-accept lw_listener)) (task-sleep 5000)))
(assert-true "the other end dials" (> lw_handle 0))
(defq lw_shook (if (> lw_handle 0) (catch (door-shake lw_handle lw_key :nil :nil 30000000) :nil)))
(assert-true "and is through the door" lw_shook)
(if lw_shook (door-carry lw_handle lw_shook))

(defun lw-heard (what)
	;what the other end said it was sent, of that kind
	(defq got (mail-read lw_reply))
	(and got (starts-with (cat what " ") got) (hex-decode (slice got (inc (length what)) -1))))

;1. the hello
(defq lw_hello (ifn (lw-heard "hello") ""))
(assert-list-eq "the hello: 60 bytes, the word, the version, a uint, a nonce and a share, neither nothing, and the listener's seal byte, 0"
	(list 60 "CLDOOR3" 1 :nil :nil 0)
	(if (= (length lw_hello) 60)
		(list 60 (slice lw_hello 0 7) (lw-uint lw_hello 7) (lw-zero? (slice lw_hello 11 27))
			(lw-zero? (slice lw_hello 27 59)) (code lw_hello 1 59))
		(list (length lw_hello))))
;4. and 5. the proof
(assert-eq "the proof is HMAC-SHA256 of the first 11 bytes, L and what was said" "proof right"
	(mail-read lw_reply))

;the ping
(defq lw_ping (ifn (lw-heard "ping") ""))
(assert-list-eq "the first ping: 48 bytes, the wire length, the wire type, the node id of the sender, its system id, a count of tasks, and the pad, 0"
	(list 48 40 1 (task-nodeid) (cat (system-id)) :t (char 0 4))
	(if (= (length lw_ping) 48)
		(list 48 (lw-uint lw_ping 0) (lw-uint lw_ping 4) (slice lw_ping 8 24) (slice lw_ping 24 40)
			(< (lw-uint lw_ping 40) 100000) (slice lw_ping 44 48))
		(list (length lw_ping))))

;a fragment: mail from here to the made up node goes over this link
(lw-heard "pinged")
(defq lw_body "a fragment, on the wire" lw_to (cat (char 0x51ab0c 8) lw_node))
;first a parcel of many fragments to another mailbox there, which the other
;end passes over: the blocks its fragments were in are let go of as they go,
;and mail made after it, this node's own too, is made in them, the src and
;offset of a fragment under it. Its ping is taken in a moment after it is read
(task-sleep 200000)
(mail-send (cat (char 0x51ab0d 8) lw_node) (str-alloc 200000))
(task-sleep 100000)
(mail-send lw_to lw_body)
(defq lw_frag (ifn (lw-heard "frag") "") lw_size (length lw_body) lw_whole (= (length lw_frag) (+ 72 lw_size)))
;a mail-send of Lisp gives no src, and the wire has what the message had
(assert-list-eq "a fragment: 72 bytes and its data, the wire length, the wire type, dest, the net id it was sent to, and src, here none"
	(list (+ 72 lw_size) (+ 64 lw_size) 2 lw_to (cat (char 0 8) (char 0 8) (char 0 8)))
	(if lw_whole
		(list (length lw_frag) (lw-uint lw_frag 0) (lw-uint lw_frag 4) (slice lw_frag 8 32) (slice lw_frag 32 56))
		(list (length lw_frag))))
(assert-list-eq "the length of its data, its offset, the whole message's length, 0 for one of one fragment, the pad, 0, and the data as it was sent"
	(list lw_size 0 0 (char 0 4) lw_body)
	(if lw_whole
		(list (lw-uint lw_frag 56) (lw-uint lw_frag 60) (lw-uint lw_frag 64) (slice lw_frag 68 72) (slice lw_frag 72 -1))
		(list (length lw_frag))))
;every message of one fragment, the kernel's too: its src and offset are 0,
;not what the block it was made in had from a fragment of the parcel
(bind '(lw_ones lw_stale) (map! (const str-to-num)
		(list (split (mail-read lw_reply) " ")) 1 3))
(assert-true "messages of one fragment were seen" (> lw_ones 0))
(assert-eq "none had a src or an offset that was not 0" 0 lw_stale)

(net-close lw_listener)
