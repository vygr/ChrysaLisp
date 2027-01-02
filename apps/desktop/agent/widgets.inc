(enums +event +event_size
	(enum new copy paste drop stop)
	(enum yes no)
	(enum setup)
	(enum say scroll session))

(ui-window *window* ()
	(ui-title-bar *title* "Agent" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_new +sym_copy +sym_paste +sym_delete +sym_media_stop) +event_new)
			(ui-buttons (+sym_done +sym_close) +event_yes)
			(ui-buttons (+sym_menu) +event_setup))
		(ui-backdrop _ (:paper :paper_toolbar)))
	(ui-flow _ (:flow_flags +flow_right_fill)
		;the sessions, the last spoken in first
		(ui-scroll *sessions_scroll* +scroll_flag_vertical (:min_width 200 :child_fill +scroll_flag_both)
			(ui-items *sessions* (:paper +argb_black)))
		(ui-flow _ (:flow_flags +flow_up_fill)
			(ui-status *status* (:text "" :font :font_small))
			(. (ui-textfield *words* (:hint_text "ask" :clear_text "" :font :font_terminal)) :connect +event_say)
			(ui-flow _ (:flow_flags +flow_left_fill)
				(. (ui-slider *slider*) :connect +event_scroll)
				;what was said, *page*, is put in this: colours of its own on black, which is behind it, as it draws its
				;letters only
				(ui-flow *page_flow* (:flow_flags +flow_stack_fill :filled +argb_black :paper +argb_black))))))

(ui-tool-tips *main_toolbar* '("new" "copy" "paste" "delete" "stop, Esc" "change it" "leave it" "settings"))
