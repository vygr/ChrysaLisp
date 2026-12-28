(report-header "Net: one service of a machine, its file")
(import "service/net/app.inc")

;where there is one it is no other: the file leaves the service it would be
;unread. What is in the service is ./app_impl.lisp's to test
(assert-true "there is a service" (ensure-net-service))
(assert-eq "a second is not begun" "left\n" (test-output (cat
	"(defq main :nil) (import {service/net/app.lisp})"
	" (print (if (def? 'net-start-link) {taken} {left}))")))
