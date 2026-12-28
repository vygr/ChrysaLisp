(report-header "Todo: the tabs of its window and the button that makes an item")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/desktop/todo/widgets.inc")

(assert-list-eq "a new item is the one button of its bar" (list +event_new_item)
	(apply (const cat) (map (# (get :targets %0)) (filter (const Button?) (. *main_toolbar* :flatten)))))
;the tab of a column is its place in the stack, which (create-item) goes by
(assert-eq "a tab for each column, and a tip on it" +todo_column_size
	(length (filter (# (def? :tip_text %0)) (. (. *stack_flow* :get_radio_bar) :children))))
(assert-true "each tab brings its own list to the front"
	(every (lambda (column flow scroll)
			(. *stack_flow* :show_tab column)
			(and (eql scroll (first (. (. *stack_flow* :get_stack_flow) :children)))
				(find flow (. (get :child scroll) :children))))
		(list +todo_column_todo +todo_column_done +todo_column_deleted)
		(list *todo_flow* *done_flow* *deleted_flow*) (list *todo_scroll* *done_scroll* *deleted_scroll*)))
