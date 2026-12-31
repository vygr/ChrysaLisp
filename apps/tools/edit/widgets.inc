(enums +event +event_size
	(enum xscroll yscroll)
	(enum file_folder_action file_leaf_action)
	(enum open_folder_action open_leaf_action)
	(enum undo redo rewind
		cut copy paste
		split reflow tab_left tab_right comment
		paragraph block bracket_left bracket_right
		toupper tolower sort unique
		invert)
	(enum prev next scratch close_buffer close_all
		save save_all load_selected load_all_depends new)
	(enum global region whole_words regexp ignore_case find_down find_up)
	(enum collect collect_global replace replace_all replace_global)
	(enum macro_playback macro_to_eof macro_global macro_record))

(defq +vdu_min_width 40 +vdu_min_height 20 +vdu_max_width 120 +vdu_max_height 80
	+vdu_line_width 5 +status_min_size 48)

(ui-window *window* ()
	(ui-title-bar *title* "Edit" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_undo +sym_redo +sym_rewind) +event_undo)
			(ui-buttons (+sym_cut +sym_copy +sym_paste) +event_cut)
			(ui-buttons (+sym_split +sym_reflow +sym_outdent +sym_indent +sym_comment) +event_split)
			(ui-buttons (+sym_select_paragraph +sym_select_form +sym_start_form +sym_end_form) +event_paragraph)
			(ui-buttons (+sym_upper_case +sym_lower_case) +event_toupper)
			(ui-buttons (+sym_sort +sym_unique +sym_reverse) +event_sort))
		(ui-tool-bar *macro_toolbar* (:paper :paper_toolbar2)
			(ui-buttons (+sym_play +sym_play_end +sym_play_global +sym_record) +event_macro_playback))
		(ui-backdrop _ (:paper :paper_toolbar)))
	(ui-flow _ (:flow_flags +flow_left_fill)
		(ui-flow _ (:flow_flags +flow_right_fill)
			(ui-tool-bar *buffer_toolbar* (:paper :paper_toolbar2)
				(ui-buttons (+sym_prev +sym_next +sym_scratchpad) +event_prev)
				(ui-buttons (+sym_close_file +sym_close_all) +event_close_buffer)
				(ui-buttons (+sym_save +sym_save_all) +event_save)
				(ui-buttons (+sym_load +sym_load_all +sym_new) +event_load_selected))
			(. (ui-textfield *name_text* (:paper :paper_page
						:hint_text "new file" :clear_text "")) :connect +event_new)))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-grid _ (:grid_height 1)
			(ui-flow _ (:flow_flags +flow_right_fill)
				(ui-tool-bar *find_toolbar* (:paper :paper_toolbar2)
					(ui-buttons (+sym_find_global +sym_select_region) +event_global)
					(ui-buttons (+sym_whole_words +sym_regexp +sym_ignore_case) +event_whole_words)
					(ui-buttons (+sym_find_down +sym_find_up) +event_find_down))
				(. (ui-textfield *find_text* (:paper :paper_page
							:hint_text "find" :clear_text "")) :connect +event_find_down))
			(ui-flow _ (:flow_flags +flow_right_fill)
				(ui-tool-bar *replace_toolbar* (:paper :paper_toolbar2)
					(ui-buttons (+sym_collect +sym_collect_global) +event_collect)
					(ui-buttons (+sym_replace +sym_replace_all +sym_replace_global) +event_replace))
				(. (ui-textfield *replace_text* (:paper :paper_page
							:hint_text "replace" :clear_text "")) :connect +event_replace))))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-grid _ (:paper :paper_title :grid_width 1)
			(ui-files *open_files_selector* "Open" +event_open_folder_action :nil)
			(ui-files *file_selector* "Project" +event_file_folder_action :nil))
		(ui-flow _ (:flow_flags +flow_up_fill)
			(ui-flow _ (:flow_flags +flow_stack_fill :paper :paper_page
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
	'("undo" "redo" "rewind"
		"cut" "copy" "paste" "split" "reflow" "outdent" "indent" "comment"
		"select paragraph" "select form" "start form"
		"end form" "upper case" "lower case" "sort" "unique"
		"reverse"))

(ui-tool-tips *buffer_toolbar*
	'("previous" "next" "scratchpad" "close" "close all"
		"save" "save all" "load selected" "load depends" "new"))

(ui-tool-tips *find_toolbar*
	'("global search" "select region" "whole words"
		"regexp" "ignore case" "find down" "find up"))

(ui-tool-tips *macro_toolbar*
	'("playback" "playback eof" "playback global" "record"))

(ui-tool-tips *replace_toolbar*
	'("collect" "collect global" "replace" "replace all"
		"replace global"))
