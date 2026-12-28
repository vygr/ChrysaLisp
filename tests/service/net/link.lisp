(report-header "Net: a link's tasks, what they take of the other end and what ends them")
(import "service/net/door.inc")
(import "lib/crypto/aead.inc")
(import "lib/net/links.inc")
(import "./././net/listen.inc")

;this end of each link is real, its other a bare socket of this test, that
;says no ping, so no node is made up and the network is as it was. What it
;sends is as docs/ai_digest/link_protocol.md has it, the numbers its own.
;What a link sends, tests/solo/link_wire.lisp
(defq lt_until (+ (pii-time) (* 60 +second)) lt_to_it (sha256 "to it") lt_from_it (sha256 "from it"))
(bind '(lt_port lt_listener) (test-listen 31980))
(assert-true "a listener" (> lt_listener 0))

(defun lt-link (&optional sealed)
	; (lt-link [sealed]) -> handle
	;a link, and the socket of its other end
	(defq there (net-connect "127.0.0.1" lt_port) here 0)
	(while (<= (setq here (net-accept lt_listener)) 0) (task-sleep 1000))
	(while (not (bits? (net-poll there) +net_poll_out)) (task-sleep 1000))
	(door-carry here (list sealed (if sealed lt_from_it +door_nothing) (if sealed lt_to_it +door_nothing)))
	there)
(defun lt-uint (num) (char num +int_size))
(defun lt-packet (kind body)
	(cat (lt-uint (length body)) (lt-uint kind) body))
(defun lt-frag (dest src len offset total data)
	(lt-packet 2 (cat dest src (lt-uint len) (lt-uint offset) (lt-uint total) (lt-uint 0) data)))
(defun lt-nonce (count) (cat (char count +long_size) (lt-uint 0)))
(defun lt-record (count packet)
	(cat (char (length packet) +long_size) (aead-seal-native lt_to_it (lt-nonce count) packet)))
(defun lt-ended? (handle)
	;whatever is still to come of it, then its end
	(while (defq got (net-recv handle 1000))
		(if (eql got "") (task-sleep 1000)))
	(net-close handle)
	:t)

;mail that comes over a link is in the mailbox it is to
(defq lt_mbox (mail-mbox) lt_none (pad "" +net_id_size "\x00") lt_plain (lt-link) lt_ping (door-recv lt_plain 48 lt_until))
(assert-eq "a ping first, of this node" (cat (lt-uint 40) (lt-uint 1) (task-nodeid)) (slice lt_ping 0 24))
(door-send lt_plain (lt-frag lt_mbox lt_none 5 0 0 "hello") lt_until)
(assert-eq "mail of one fragment" "hello" (mail-read lt_mbox))
(door-send lt_plain (lt-frag lt_mbox lt_none 0 0 0 "") lt_until)
(assert-eq "mail of nothing" "" (mail-read lt_mbox))
;a parcel, its fragments in any order, gathered by who it is from
(defq lt_src (cat (char 77 +long_size) (random-bytes +node_id_size)))
(door-send lt_plain (cat (lt-frag lt_mbox lt_src 3 5 8 "zab") (lt-frag lt_mbox lt_none 7 0 0 "between")
	(lt-frag lt_mbox lt_src 5 0 8 "vwxyz")) lt_until)
(assert-list-eq "a parcel of two, the last first, and mail between them" '("between" "vwxyzzab")
	(sort (list (mail-read lt_mbox) (mail-read lt_mbox))))

;a sealed one: each record opened by the key of its way and its count
(defq lt_sealed (lt-link :t) lt_len (door-recv lt_sealed +long_size lt_until))
(assert-eq "a sealed ping says its length, 48" (char 48 +long_size) lt_len)
(assert-eq "and is a ping, opened by its key and a count of 0" (slice lt_ping 0 40)
	(slice (ifn (aead-open-native lt_from_it (lt-nonce 0) (door-recv lt_sealed (+ 48 +aead_tag_size) lt_until)) "") 0 40))
(door-send lt_sealed (lt-record 0 (lt-frag lt_mbox lt_none 6 0 0 "sealed")) lt_until)
(assert-eq "sealed mail" "sealed" (mail-read lt_mbox))
(door-send lt_sealed (lt-record 1 (lt-frag lt_mbox lt_none 5 0 0 "again")) lt_until)
(assert-eq "and the next, of the next count" "again" (mail-read lt_mbox))

;what ends a link, all at once as each is closed in its own time
(defq lt_ends (list
	(list "a packet of no known type" lt_plain (lt-packet 3 "x"))
	(list "a fragment of more than there is room for" (lt-link) (lt-frag lt_mbox lt_none 6105 0 0 ""))
	(list "a record of a count it has had" lt_sealed (lt-record 1 (lt-frag lt_mbox lt_none 5 0 0 "twice")))
	(list "a record shorter than a header" (lt-link :t) (cat (char 7 +long_size) (pad "" 23 "\x00")))
	(list "a record longer than there is room for" (lt-link :t) (char 6177 +long_size))
	(list "a fragment that says more than its record has" (lt-link :t) (lt-record 0 (lt-frag lt_mbox lt_none 100 0 0 "ten and no")))))
(each (lambda ((name handle data)) (door-send handle data lt_until)) lt_ends)
(each (lambda ((name handle data)) (assert-true (cat name " ends the link") (lt-ended? handle))) lt_ends)
(assert-eq "and none of it was mail" :nil (mail-poll (list lt_mbox)))
(net-close lt_listener)
