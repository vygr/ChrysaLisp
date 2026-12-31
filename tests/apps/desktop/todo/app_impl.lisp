(report-header "Todo: the lists made of what was kept, and their sizes")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/desktop/todo/app_impl.lisp")

(defq *config* (config-default))
(defun tl-texts (flow) (map (# (. (last (. %0 :children)) :get_text)) (. flow :children)))

;nothing to do: the lists are empty, and as tall a line as was kept
(scatter *config* :spacing 31)
(populate-items)
(layout-items 512 256)
(assert-list-eq "kept with nothing, nothing is shown, its lines as far apart as they were" '(() () () 31) (push (map (const tl-texts) (list *todo_flow* *done_flow* *deleted_flow*)) (get :spacing *stack_flow*)))

;an item in the last of them alone
(scatter *config* :deleted (list "one" "two"))
(populate-items)
(populate-items)
(assert-list-eq "shown the once, however often it is asked" '("one" "two") (tl-texts *deleted_flow*))
(layout-items 640 256)
(defq tl_tall (second (. (first (. *deleted_flow* :children)) :pref_size)))
(assert-list-eq "the lines are as far apart as an item is tall, and that is kept" (list tl_tall tl_tall) (list (get :spacing *stack_flow*) (. *config* :find :spacing)))
(assert-list-eq "each list wants to be as big as it was told" '((640 256) (640 256) (640 256))
	(map (# (list (get :want_width %0) (get :want_height %0))) (list *todo_scroll* *done_scroll* *deleted_scroll*)))
(create-item *todo_flow*)
(assert-list-eq "a new item is empty" '("") (tl-texts *todo_flow*))
