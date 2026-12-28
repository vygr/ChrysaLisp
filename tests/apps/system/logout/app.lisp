(report-header "Logout: its window, a button for each way out and one for none")
(defq main :nil)
(import "apps/system/logout/app.lisp")

(defq lu_buttons (map (# (list (get :text %0) (get :targets %0))) (filter (const Button?) (. *window* :flatten))))
(assert-list-eq "each says its own way"
	(list (list "Cancel" (list +event_close)) (list "Logout" (list +event_logout))
		(list "Quit" (list +event_quit)) (list "Shutdown" (list +event_shutdown)))
	(sort lu_buttons (lambda (a b) (cmp (first a) (first b)))))
(assert-true "the way out of it all has a file to run on each node" (/= (age "apps/system/logout/shutdown.lisp") 0))
