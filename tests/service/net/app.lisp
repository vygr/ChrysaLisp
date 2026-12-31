(report-header "Net: one service of a machine, its file")
;the service is found by its name, but for (na_slow), once there is one, put
;here before the calls that find it so are made
(defq na_slow :nil na_first mail-first)
(redefun mail-first (name) (ifn na_slow (na_first name)))
(import "service/net/app.inc")

;where there is one it is no other: the file leaves the service it would be
;unread. What is in the service is ./app_impl.lisp's to test
(assert-true "there is a service" (ensure-net-service))
(assert-eq "a second is not begun" "left\n" (test-output (cat
	"(defq main :nil) (import {service/net/app.lisp})"
	" (print (if (def? 'net-start-link) {taken} {left}))")))

;a service that is a while about it, longer than most are waited for, is heard
;all the same: a far machine may take seconds to be dialled
(defq na_ready (mail-mbox))
(mail-send (open-child "tests/service/net/data/slow.lisp" +kn_call_pin) na_ready)
(setq na_slow (mail-read na_ready))
(defun na-joined (conn)
	; (na-joined conn) -> :nil | num
	;how many streams there are to it, and it is let go of
	(when conn (net-close-rpc conn) (length conn)))
(assert-eq "a slow dial" 2 (na-joined (net-open-rpc "far" 80)))
(assert-eq "a port slow to be had" 7 (net-listen-rpc 80 (mail-mbox)))
(assert-eq "an offer slow to be taken" 2 (na-joined (net-accept-rpc
	(setf-> (str-alloc +net_msg_offer_size) (+net_msg_offer_conn_handle 7)))))
(setq na_slow :nil)
