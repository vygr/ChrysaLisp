;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; One connection at the door, service/net/door.inc. It is sent what
; to do, a D to dial and prove, an S to dial a link that is sealed
; wherever it goes, or an A to prove on a connection a
; gate has accepted, then the key, 32 bytes, then the host:port or
; the handle. Through the door it is a link, and if not it is closed.
; The key comes in the message, from the Net service, which worked
; it out the once, from a passphrase that takes a while.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "./door.inc")
(import "./app.inc")

(defun child-run (msg)
	(defq kind (slice msg +door_ask_kind +door_ask_key) key (slice msg +door_ask_key +door_ask_what)
		what (slice msg +door_ask_what -1) handle 0 host "")
	(when (= (length key) +door_key_size)
		(cond
			((eql kind "A") (setq handle (str-to-num what)))
			(:t ;dial, the port is after the last :
				(defq at (rfind ":" what))
				(setq host (if at (slice what 0 (dec at)) what))
				(defq port (if at (str-to-num (slice what at -1)) +mesh_tcp_port)
					until (+ (pii-time) +door_wait))
				(setq handle (net-connect host port))
				;wait for it to connect
				(while (and (> handle 0) (not (bits? (defq flags (net-poll handle)) +net_poll_out)))
					(cond
						((or (bits? flags +net_poll_error) (> (pii-time) until))
							(net-close handle) (setq handle 0))
						(:t (task-sleep 10000))))))
		;a link dialled outside the private addresses is sealed, the end
		;that listens is told so in the proof
		(when (> handle 0)
			(defq heard (list) shook :nil)
			(catch (setq shook (door-shake handle key (nql kind "A")
					(or (eql kind "S") (and (eql kind "D") (door-outside? host))) :nil heard)) :t)
			(if shook
				(door-carry handle shook)
				(net-close handle))
			;one of another link, of before there were versions or of another,
			;is said to the Net service, mesh says it: not other traffic
			(and (nempty? heard) (starts-with "CLDOOR" (first heard))
				(net-refused (if (eql kind "A") "dialled-in" what) (first heard))))))

(defun main ()
	(if (defq said (child-said)) (child-run said)))
