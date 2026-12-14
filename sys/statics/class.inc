(include "././task/class.inc")
(include "././mem/class.inc")
(include "service/gui/class.inc")
(include "class/sym/class.inc")

;;;;;;;;;;;;;;;;;;;;;;
; system statics class
;;;;;;;;;;;;;;;;;;;;;;

(structure statics 0
	;sys_task statics
	(struct sys_task_kernel_node_id +node_id_size)
	(struct sys_task_kernel_system_id +node_id_size)
	(ptr sys_task_current_tcb sys_task_kernel_tcb)
	(long sys_task_then)
	;if the host has the clock that is cheap to ask, :host_os :pii_tick,
	;which (task-slice) asks every time it is called
	(long sys_task_tick)
	;how long the node has been idle, in all, the kernel asleep with no
	;task ready to run. What it has not been idle of a stretch of time, it
	;was at work
	(long sys_task_idle)
	;the load of a node is what it tells its neighbours, for them to choose
	;where to start a task. It is the task count, plus the lag, how late a
	;task that is ready to run has lately been in getting to, in units of
	;lag_per_task.
	(uint sys_task_task_count sys_task_lag)
	(align)
	;keep these together
	(struct sys_task_suspend_list +lh_list_size)
	(struct sys_task_timer_list +lh_list_size)
	(struct sys_task_task_lists (* tk_num_task_lists +lh_list_size))
	(align)

	;sys_mail statics
	(uint sys_mail_session sys_mail_next_mbox_id)
	(ptr sys_mail_links_array sys_mail_node_map sys_mail_out_mbox_addr)
	;when a full ping was last sent, when the next ping is due, the period
	;it has backed off to, if it is to be full, or a kick, and the sum of
	;the link peers, which changes as a link comes up or goes down
	(long sys_mail_full_time sys_mail_ping_next sys_mail_ping_interval)
	(long sys_mail_ping_full sys_mail_ping_kick sys_mail_links_sig sys_mail_ping_sys_tail)
	(struct sys_mail_msg_heap +hp_heap_size)
	(struct sys_mail_mbox_heap +hp_heap_size)
	;keep these together
	(struct sys_mail_timeout_list +lh_list_size)
	(struct sys_mail_outbound_list +lh_list_size)
	(struct sys_mail_parcel_list +lh_list_size)
	(struct sys_mail_mbox_buckets (* num_mbox_buckets +lh_list_size))
	(align)

	;sys_mem statics
	(struct sys_mem_obj_list +lh_list_size)
	(long sys_mem_total sys_mem_host)
	(struct sys_mem_heaps (* (length (last +mem_heap_cell_sizes)) +hp_heap_size))
	(align)

	;sys_load statics
	(ptr sys_load_host_os_funcs sys_load_host_gui_funcs
		sys_load_host_audio_funcs sys_load_host_net_funcs sys_load_host_gpu_funcs
		sys_load_function_flist sys_load_block_flist
		sys_load_block_start sys_load_block_end
		sys_load_reloc_stack sys_load_reloc_buffer
		sys_load_stat_buffer sys_load_name_buffer
		;the function servers of other systems this node has, and the one a
		;bind is for, 0 for the node's own
		sys_load_server_flist sys_load_server)
	;the name buffer starts with the folder the boot image is in, the
	;length of it, obj/<cpu>/<abi>/, (load-path)
	(long sys_load_name_prefix)
	(align)

	;sys_math seed
	(long sys_math_seed)
	(align)

	;num statics
	(ptr num_intern)
	(align)

	;font statics
	(ptr font_intern)
	(long font_count)
	(align)

	;gui statics
	(struct gui_rect_heap +hp_heap_size)
	(ptr gui_init gui_screen gui_temps gui_draws)
	(long gui_next_id)
	(uint gui_dirty_flag gui_old_region_index gui_flags)
	(int gui_mouse_x gui_mouse_y)
	(align)

	;lisp statics
	(ptr lisp_root_env)
	(align)

	;sym statics
	(ptr sym_intern)
	(struct static_syms (* (length *static_syms*) +ptr_size))
	(align)

	;are the functions kept in the folder of the image of the translator of
	;this image, 0 not yet looked at, 1 they are, -1 they are not,
	;sys/load/class.vp (:load). Last, so no field before it moves: code kept
	;from before it knows them where they were
	(long sys_load_trust)

	;the share of the node between the apps and the background: when the
	;turn the kernel last gave began, which band it was, 0 for one of the
	;bands always first or for none, the band of the turn being begun, and
	;each band's pass, the time it has had over its weight. :sys_task
	;:defer, sys/kernel/class.vp. Last, as the field before
	(long sys_task_turn sys_task_turn_band sys_task_turn_next sys_task_app_pass sys_task_background_pass)
	(align))
