(import "usr/env.inc")
(import "gui/lisp.inc")

(enums +select 0
	(enum main timer))

(ui-window *window* ()
	(ui-title-bar _ "Services" (+sym_close +sym_max +sym_min) +event_close)
	(ui-scroll info_scroll +scroll_flag_vertical (:font :font_terminal :min_height 128 :fit_width 100)
		(ui-flow right_flow (:flow_flags +flow_right_fill)
			(ui-flow service_flow (:flow_flags +flow_down_fill)
				(ui-label _ (:text "Service" :paper +argb_white
						:flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hcenter))))
			(ui-flow mbox_flow (:flow_flags +flow_down_fill)
				(ui-label _ (:text "NetID" :paper +argb_white
						:flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hcenter))))
			(ui-flow system_flow (:flow_flags +flow_down_fill)
				(ui-label _ (:text "SysID" :paper +argb_white
						:flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hcenter))))
			(ui-flow info_flow (:flow_flags +flow_down_fill)
				(ui-label _ (:text "Info" :paper +argb_white
						:flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hcenter)))))))

(defun resize (mh)
	(def info_scroll :want_height (min (second (. right_flow :get_size)) mh))
	(. *window* :fit))

(defun widen ()
	;as wide as the columns are now, if they are wider than the window: its
	;height and where it is as they were set, by a drag or the buttons
	(bind '(x y w h) (. *window* :get_bounds))
	(bind '(pw &ignore) (. *window* :pref_size))
	(if (> pw w) (. *window* :change_dirty x y pw h)))

(defun populate ()
	; (populate) -> :nil | :t
	;:t if the services are not as they were
	(sort (defq new_services (mail-enquire "")))
	(when (or (/= (length new_services) (length *services*))
			(notevery (const eql) new_services *services*))
		;service directory has changed
		(each (# (. %0 :sub)) *service_labels*)
		(each (# (. %0 :sub)) *mbox_labels*)
		(each (# (. %0 :sub)) *system_labels*)
		(each (# (. %0 :sub)) *info_labels*)
		(clear *service_labels* *mbox_labels* *system_labels* *info_labels*)
		(setq *services* new_services)
		(each (#
				(bind '(i0 i1 i2 i3 &ignore) (split %0 ","))
				(def (defq _ (Label)) :border -1 :text i0)
				(. service_flow :add_child _) (push *service_labels* _)
				(def (defq _ (Label)) :border -1 :text i1)
				(. mbox_flow :add_child _) (push *mbox_labels* _)
				(def (defq _ (Label)) :border -1 :text i2)
				(. system_flow :add_child _) (push *system_labels* _)
				(def (defq _ (Label)) :border -1 :text i3)
				(. info_flow :add_child _) (push *info_labels* _)) new_services)
		(.-> info_scroll :layout :dirty_all)
		:t))

(defun main ()
	(defq id :t select (task-mboxes +select_size)
		*services* (list) *service_labels* (list)
		*mbox_labels* (list) *system_labels* (list) *info_labels* (list))
	(populate)
	;add window
	(def info_scroll :want_height (second (. right_flow :get_size)))
	(. *window* :open)
	;app event loop
	(mail-timeout (elem-get select +select_timer) (/ 1000000 1) 0)
	(while id
		(defq msg (mail-read (elem-get select (defq idx (mail-select select)))))
		(case idx
			(+select_main
				(cond
					((= (setq id (getf msg +ev_msg_target_id)) +event_close)
						;close button
						(setq id :nil))
					((= id +event_min)
						;min button
						(resize 128))
					((= id +event_max)
						;max button
						(resize 640))
					((. *window* :event msg))))
			(+select_timer
				(if (populate) (widen))
				(mail-timeout (elem-get select +select_timer) (/ 1000000 1) 0))))
	;close window
	(. *window* :close))
