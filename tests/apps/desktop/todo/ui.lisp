(report-header "Todo: what its buttons do to its lists, with no window opened")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/desktop/todo/app_impl.lisp")

(defq *min_width* 512 *min_height* 512 *max_width* 1024 *max_height* 512 *running* :t *msg* :nil
	*config* (scatter (config-default) :todo (list "a" "b") :done (list "c") :deleted (list "d")))
(populate-items)

(defun tu-lists ()
	; (tu-lists) -> ((text ...) (text ...) (text ...))
	;what the window shows, each list
	(map (lambda (flow) (map (# (. (last (. %0 :children)) :get_text)) (. flow :children)))
		(list *todo_flow* *done_flow* *deleted_flow*)))
(defun tu-press (flow item event)
	; (tu-press flow item event) -> lists
	;the button of an item that sends the event, as the window passes it on
	(defq button (some (# (and (Button? %0) (= (first (get :targets %0)) event) %0))
			(. (elem-get (. flow :children) item) :flatten))
		*msg* (action-msg event (. button :get_id)))
	((. *event_map* :find event))
	(tu-lists))

(assert-list-eq "the lists as they were kept, one done goes last of the done, one deleted, last of the deleted" '((("a" "b") ("c") ("d")) (("b") ("c" "a") ("d")) (() ("c" "a") ("d" "b")))
	(list (tu-lists) (tu-press *todo_flow* 0 +event_todo_done) (tu-press *todo_flow* 0 +event_todo_del)))
(assert-list-eq "one done is to do again, or deleted, one deleted is to do again, from the middle, or gone for good, and no other"
	'((("c") ("a") ("d" "b")) (("c") () ("d" "b" "a")) (("c" "b") () ("d" "a")) (("c" "b") () ("d")))
	(list (tu-press *done_flow* 0 +event_done_redo) (tu-press *done_flow* 0 +event_done_del) (tu-press *deleted_flow* 1 +event_del_redo) (tu-press *deleted_flow* 1 +event_del_del)))
(assert-list-eq "and what is kept is what is shown" (tu-lists) (gather *config* :todo :done :deleted))
((. *event_map* :find +event_new_item))
(assert-list-eq "a new one is last to do, with nothing typed" '(("c" "b" "") () ("d")) (tu-lists))
(assert-list-eq "an item that has moved has the buttons of the list it is in" (list +event_del_redo +event_del_del)
	(map (# (first (get :targets %0))) (filter (# (and (Button? %0) (pos? (first (get :targets %0))))) (. *deleted_flow* :flatten))))
((. *event_map* :find +event_close))
(assert-eq "closed, it runs no more" :nil *running*)
