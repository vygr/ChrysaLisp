(report-header "Logout: what is run on each node as a session is shut down ends it")

;this node is not ended: what would is counted, in the place of it
(defq sh_exits 0)
(redefun pii-exit (&ignore) (++ sh_exits))
(import "apps/system/logout/shutdown.lisp")
(assert-eq "the node is ended, by loading the file and no more" 1 sh_exits)
