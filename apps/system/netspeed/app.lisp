(defq *app_root* (path-to-file))
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/task/global.inc")
(import "lib/math/mean.inc")
(import "service/source/app.inc")
(import "./app.inc")

(enums +select 0
	(enum main task reply poll))

(defq +scale_size 5 +bops 1000000000
	+max_bops_align (* +scale_size +bops)
	+smooth_steps 100 +poll_rate (/ +second 4)
	+bars ''(:regs_bar :memory_bar :doubles_bar)
	+means ''(:regs_mean :memory_mean :doubles_mean)
	+retry_timeout (* 5 +second))

(ui-window *window* ()
	(ui-title-bar _ "Network Speed" (+sym_close) +event_close)
	;the status line is at the bottom, and it is the charts of the nodes
	;that stretch
	(ui-flow _ (:flow_flags +flow_up_fill)
		(ui-label *status* (:text "..." :font :font_body))
		(ui-flow _ (:flow_flags +flow_down_fill)
			(ui-grid *net_charts* (:grid_height 1)
				(ui-hchart _ "Net Regs (bops/s)" +scale_size (:units +bops :paper +argb_green))
				(ui-hchart _ "Net Memory (bops/s)" +scale_size (:units +bops :paper +argb_yellow))
				(ui-hchart _ "Net Doubles (bops/s)" +scale_size (:units +bops :paper +argb_red)))
			(ui-grid *charts* (:grid_height 1)
				(ui-hchart _ "Regs (bops/s)" +scale_size (:units +bops :paper +argb_green))
				(ui-hchart _ "Memory (bops/s)" +scale_size (:units +bops :paper +argb_yellow))
				(ui-hchart _ "Doubles (bops/s)" +scale_size (:units +bops :paper +argb_red))))))

(defun create (key node)
	;a node is seen, it gets a bar in each chart
	(each (# (def node %0 (. %2 :add_bar) %1 (Mean +smooth_steps))) +bars +means charts))

(defun destroy (key node)
	;a node has gone
	(each (# (. (get %0 node) :sub)) +bars))

(defun update-result (node &rest vals)
	(each (# (. %0 :show_bar (get %1 node) (. (get %2 node) :next %3) +max_bops_align))
		charts +bars +means vals))

(defun update-net-result ()
	;the whole network's, what the bars of its nodes show together
	(each (# (. %0 :show_bar %1 (. %2 :next
			(reduce (# (+ %0 (get :value %1))) (.-> %3 :get_bar_grid :children) 0)) +max_bops_align))
		net_charts net_bars net_means charts))

(defun main ()
	(defq id :t select (task-mboxes +select_size)
		charts (. *charts* :children) net_charts (. *net_charts* :children)
		net_bars (map (# (. %0 :add_bar)) net_charts)
		net_means (map (lambda (&ignore) (Mean +smooth_steps)) net_charts)
		;each node's child is read from this system, by its @Source, its
		;native vops too, translated where it runs if that node has not
		;built it
		global_tasks (Global (source-task (cat *app_root* "child.lisp"))
			(elem-get select +select_task) (elem-get select +select_reply) create destroy))
	(bind '(x y w h) (apply view-locate (. *window* :pref_size)))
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
						(getf msg +reply_vops_regs)
						(getf msg +reply_vops_memory)
						(getf msg +reply_vops_doubles))))
			(:t ;polling timer event
				(mail-timeout (elem-get select +select_poll) +poll_rate 0)
				(when (. global_tasks :refresh +retry_timeout)
					;nodes have mutated
					(. *status* :set_text (. global_tasks :text))
					(. *window* :fit)
					(each (# (. %0 :layout_bars)) charts))
				;set scales
				(update-net-result)
				(each (# (. %0 :update_scale)) (cat charts net_charts))
				(. global_tasks :ask))))
	;close window and children
	(. global_tasks :close)
	(. *window* :close))
