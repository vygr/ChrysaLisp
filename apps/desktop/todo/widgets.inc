(enums +event +event_size
	(enum todo_done todo_del)
	(enum done_redo done_del)
	(enum del_redo del_del)
	(enum new_item))

;the columns there are, by their tabs
(enums +todo_column 0
	(enum todo done deleted))

(ui-window *window* ()
	(ui-title-bar *title* "Todo" (+sym_close +sym_max +sym_min) +event_close)
	(ui-tool-bar *main_toolbar* ()
		(ui-buttons (+sym_new) +event_new_item))
	(ui-stack *stack_flow* '("todo" "done" "deleted") :nil
		(ui-scroll *todo_scroll* +scroll_flag_vertical (:min_width 128 :min_height 128 :child_fill +scroll_flag_both)
			(ui-flow *todo_scroll_child* (:flow_flags +flow_stack_fill)
				(ui-flow *todo_flow* (:flow_flags +flow_down))
				(ui-backdrop _ (:paper +argb_grey2 :ink +argb_grey8
						:style :lines :spacing :erase))))
		(ui-scroll *done_scroll* +scroll_flag_vertical (:min_width 128 :min_height 128 :child_fill +scroll_flag_both)
			(ui-flow *done_scroll_child* (:flow_flags +flow_stack_fill)
				(ui-flow *done_flow* (:flow_flags +flow_down))
				(ui-backdrop _ (:paper +argb_grey2 :ink +argb_grey8
						:style :lines :spacing :erase))))
		(ui-scroll *deleted_scroll* +scroll_flag_vertical (:min_width 128 :min_height 128 :child_fill +scroll_flag_both)
			(ui-flow *deleted_scroll_child* (:flow_flags +flow_stack_fill)
				(ui-flow *deleted_flow* (:flow_flags +flow_down))
				(ui-backdrop _ (:paper +argb_grey2 :ink +argb_grey8
						:style :lines :spacing :erase))))))

(ui-tool-tips *stack_flow*
	'("to do" "done" "deleted"))

(ui-tool-tips *main_toolbar*
	'("new todo"))
