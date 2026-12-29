(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/task/global.inc")
(import "service/source/app.inc")
(import "./app.inc")

(enums +select 0
	(enum main task reply poll))

(defq +task_scale_size 10 +mem_scale_size 4 +task_align 10 +stack_scale_size 4
	+mem_align (* 1024 16) +stack_align 1024 +poll_rate (/ +second 4)
	+bars ''(:task_bar :used_bar :alloc_bar :stack_bar)
	+retry_timeout (* 5 +second))

(ui-window *window* ()
	(ui-title-bar _ "Network Monitor" (+sym_close) +event_close)
	;the status line is at the bottom, and it is the charts that stretch
	(ui-flow _ (:flow_flags +flow_up_fill)
		(ui-label *status* (:text "..." :font :font_body))
		(ui-grid *charts* (:grid_height 1)
			(ui-hchart _ "Tasks" +task_scale_size (:paper +argb_green))
			;what is in use, and what the node has had of the host for it
			(ui-hchart _ "Used (kb)" +mem_scale_size (:units 1024 :paper +argb_yellow))
			(ui-hchart _ "Alloc (kb)" +mem_scale_size (:units 1024 :paper +argb_red))
			(ui-hchart _ "Stack (b)" +stack_scale_size (:paper +argb_cyan)))))

(defun create (key node)
	;a node is seen, it gets a bar in each chart
	(each (# (def node %0 (. %1 :add_bar))) +bars charts))

(defun destroy (key node)
	;a node has gone
	(each (# (. (get %0 node) :sub)) +bars))

(defun update-result (node &rest vals)
	(each (# (. %0 :show_bar (get %1 node) %2 %3))
		charts +bars vals (list +task_align +mem_align +mem_align +stack_align)))

(defun main ()
	(defq id :t select (task-mboxes +select_size)
		charts (. *charts* :children)
		;each node's child is read from this system, by its @Source, and
		;needs no file of NetMon's where it runs
		global_tasks (Global (source-task (cat *app_root* "child.lisp"))
			(elem-get select +select_task) (elem-get select +select_reply) create destroy))
	(bind '(x y w h) (apply view-locate (. *window* :pref_size)))
	(. *window* :set_flags +view_flag_at_front +view_flag_at_front)
	(.-> *window* (:change_dirty x y w h) (:open :here))
	(mail-timeout (elem-get select +select_poll) 1 0)
	(while id
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(case idx
			(+select_main
				;main mailbox
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						;close button
						(setq id :nil))
					((. *window* :event msg))))
			(+select_task (. global_tasks :launched msg))
			(+select_reply
				;child poll response
				(when (defq node (. global_tasks :answered msg))
					(update-result node
						(getf msg +reply_task_count)
						(getf msg +reply_mem_used)
						(getf msg +reply_mem_total)
						(getf msg +reply_max_stack))))
			(:t ;polling timer event
				(mail-timeout (elem-get select +select_poll) +poll_rate 0)
				(when (. global_tasks :refresh +retry_timeout)
					;nodes have mutated
					(. *status* :set_text (. global_tasks :text))
					(. *window* :fit)
					(each (# (. %0 :layout_bars)) charts))
				;set scales
				(each (# (. %0 :update_scale)) charts)
				(. global_tasks :ask))))
	;close window and children
	(. global_tasks :close)
	(. *window* :close))
