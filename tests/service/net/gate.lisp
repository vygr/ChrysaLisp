(report-header "Net: the gate, that listens for links and gives each connection a door")
(import "service/net/door.inc")
(import "./././net/listen.inc")

(defq ga_key (sha256 "the gate's key"))
(defun ga-until (is)
	; (ga-until is) -> val
	;what (is) gives when it is not :nil, waited for as long as it takes
	(until (defq got (is)) (task-sleep 1000))
	got)
(defun ga-gate (port)
	; (ga-gate port) -> (gate said)
	;a gate on a port, and what it says of having it
	(defq said (mail-mbox) gate (open-child "service/net/gate.lisp" +kn_call_pin))
	(mail-send gate (cat ga_key (str port) " " (hex-encode said)))
	(list gate (mail-read said)))
(defun ga-dial (port)
	(defq handle (net-connect "127.0.0.1" port))
	(ga-until (lambda () (bits? (net-poll handle) +net_poll_out)))
	handle)

;a port another has, this test
(bind '(ga_port ga_listener) (test-listen 31860))
(assert-eq "a port that is another's, it says it has not" "0" (second (ga-gate ga_port)))
(net-close ga_listener)

(bind '(ga_gate ga_said) (ga-gate ga_port))
(assert-eq "one that is free, it has" "1" ga_said)
;one that dials and says nothing keeps nobody else: the door of the next
;says its hello, and shuts on one that is of no link
(defq ga_quiet (ga-dial ga_port) ga_next (ga-dial ga_port) ga_until (+ (pii-time) (const (* 30 +second))))
(assert-eq "each connection has a door, that says its word first" +door_head
	(slice (ifn (door-recv ga_next (+ (length +door_head) +door_rest_size) ga_until) "") 0 (length +door_head)))
(assert-eq "and so has the one before it" +door_head (door-recv ga_quiet (length +door_head) ga_until))
(door-send ga_next "GET / HTTP/1.0\r\n\r\n" ga_until)
(assert-eq "one that is of no link is closed on" :nil (door-recv ga_next 1 ga_until))
(each (const net-close) (list ga_quiet ga_next))

;any mail more and it goes, its port free
(mail-send ga_gate "")
(assert-true "told to go, the port is free"
	(ga-until (lambda () (when (> (defq had (net-listen ga_port)) 0) (net-close had) :t))))
