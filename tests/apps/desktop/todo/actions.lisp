(report-header "Todo: an action for all its window sends")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/desktop/todo/app_impl.lisp")

;an item in each list, for the buttons it has there
(each (# (create-item %0 "x")) (list *todo_flow* *done_flow* *deleted_flow*))
(defq ta_none (list) ta_sent (list))
(each (lambda (view)
		;a widget's own send to its id, less than 0
		(each (# (when (pos? %0)
				(push ta_sent %0)
				(unless (lambda-func? (. *event_map* :find %0)) (push ta_none %0)))) (get :targets view)))
	;what a scroll scrolls is a tree of its own, not of the window's
	(filter (const Button?) (apply (const cat) (map (# (. %0 :flatten)) (list *window* *todo_flow* *done_flow* *deleted_flow*)))))
(assert-list-eq "every button of the window has an action" '() ta_none)
(assert-list-eq "and every event of its own a button" '()
	(filter (# (not (find %0 ta_sent))) (list +event_todo_done +event_todo_del +event_done_redo +event_done_del
		+event_del_redo +event_del_del +event_new_item)))
(assert-true "it is laid out again as its window is, the one thing that sends itself" (lambda-func? (. *event_map* :find +event_layout)))
