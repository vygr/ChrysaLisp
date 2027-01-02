(enums +event +event_size
	(enum new copy drop stop)
	(enum say scroll session))

(ui-window *window* ()
	(ui-title-bar *title* "Agent" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_new +sym_copy +sym_delete +sym_media_stop) +event_new))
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
				;what was said, in cells, colours of its own on black, which is behind it: a Vdu draws its letters only
				(ui-flow _ (:flow_flags +flow_stack_fill :filled +argb_black :paper +argb_black)
					(ui-vdu *page* (:min_width 60 :min_height 16 :want_width 90 :want_height 36 :vdu_width 60 :vdu_height 16
							:ink +argb_grey14)))))))

(ui-tool-tips *main_toolbar* '("new" "copy answer" "delete" "stop, Esc"))
