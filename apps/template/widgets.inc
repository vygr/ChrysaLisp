(enums +event +event_size
	(enum undo redo rewind cut copy paste)
	(enum button_1 button_2 button_3 button_4))

(ui-window *window* ()
	(ui-title-bar *title* "Template" (+sym_close +sym_max +sym_min) +event_close)
	(ui-tool-bar *main_toolbar* ()
		(ui-buttons (+sym_undo +sym_redo +sym_rewind) +event_undo)
		(ui-buttons (+sym_cut +sym_copy +sym_paste) +event_cut))
	(ui-stack *stack_flow* '("main" "settings" "status" "info") :nil
		(ui-grid *main_widget* (:grid_width 2 :grid_height 2 :filled :paper_window :paper :paper_button)
			(. (ui-button *b1* (:text "1")) :connect +event_button_1)
			(. (ui-button *b2* (:text "2")) :connect +event_button_2)
			(. (ui-button *b3* (:text "3")) :connect +event_button_3)
			(. (ui-button *b4* (:text "4")) :connect +event_button_4))
		(ui-backdrop *settings_widget* (:min_width 512 :min_height 256
				:paper +argb_black :ink +argb_red :spacing 16 :style :lines))
		(ui-backdrop *status_widget* (:ink +argb_green
				:paper +argb_black :spacing 16 :style :axis))
		(ui-backdrop *info_widget* (:ink +argb_blue
				:paper +argb_black :spacing 16 :style :grid))))

(ui-tool-tips *main_toolbar*
	'("undo" "redo" "rewind" "cut" "copy" "paste"))

(ui-tool-tips *stack_flow*
	'("main_view" "settings_view" "status_view" "info_view"))
