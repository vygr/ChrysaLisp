(enums +event +event_size
	(enum xscroll yscroll)
	(enum file_folder_action file_leaf_action)
	(enum copy paragraph block bracket_left bracket_right)
	(enum region whole_words regexp ignore_case find_down find_up))

(defq +vdu_min_width 40 +vdu_min_height 20 +vdu_max_width 100
	+vdu_max_height 46 +vdu_line_width 5 +status_min_size 48)

(ui-window *window* ()
	(ui-title-bar *title* "Viewer" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_copy) +event_copy)
			(ui-buttons (+sym_select_paragraph +sym_select_form +sym_start_form +sym_end_form) +event_paragraph))
		(ui-tool-bar *find_toolbar* (:paper :paper_toolbar2)
			(ui-buttons (+sym_select_region) +event_region)
			(ui-buttons (+sym_whole_words +sym_regexp +sym_ignore_case) +event_whole_words)
			(ui-buttons (+sym_find_down +sym_find_up) +event_find_down))
		(. (ui-textfield *find_text* (:paper +argb_white
					:hint_text "find" :clear_text "")) :connect +event_find_down))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-files *file_selector* "Project" +event_file_folder_action :nil)
		(ui-flow _ (:flow_flags +flow_up_fill)
			(ui-flow _ (:flow_flags +flow_stack_fill :paper :paper_page :ink :ink_page
					:font :font_medium_terminal)
				(ui-flow _ (:flow_flags +flow_right)
					(ui-text _ (:text "cx: ")) (ui-text *cx* (:min_width +status_min_size))
					(ui-text _ (:text "cy: ")) (ui-text *cy* (:min_width +status_min_size))
					(ui-text _ (:text "sw: ")) (ui-text *sw* (:min_width +status_min_size))
					(ui-text _ (:text "sh: ")) (ui-text *sh* (:min_width +status_min_size))
					(ui-text _ (:text "fc: ")) (ui-text *fc* (:min_width +status_min_size)))
				(ui-backdrop _))
			(ui-flow *scale_flow* (:flow_flags +flow_right_fill :filled +argb_grey1 :paper +argb_grey1)
				(ui-vdu *vdu_lines* (:min_width +vdu_line_width :min_height +vdu_min_height
						:vdu_width +vdu_line_width :vdu_height +vdu_min_height
						:ink +argb_grey12 :font (get :font_editor *env*)))
				(ui-backdrop _ (:paper (get :ink *vdu_lines*) :min_width 1))
				(ui-flow _ (:flow_flags +flow_left_fill)
					(. (ui-slider *yslider*) :connect +event_yscroll)
					(ui-flow *edit_flow* (:flow_flags +flow_up_fill)
						(. (ui-slider *xslider*) :connect +event_xscroll)
						(ui-backdrop _ (:style :lines :ink +argb_white))))))))

(ui-tool-tips *main_toolbar*
	'("copy" "select paragraph" "select form" "start form" "end form"))

(ui-tool-tips *find_toolbar*
	'("select region" "whole words" "regexp" "ignore case" "find down" "find up"))
