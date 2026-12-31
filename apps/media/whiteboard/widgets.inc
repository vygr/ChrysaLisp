(import "./view.inc")
(import "lib/cwb/tools.inc")

(enums +event +event_size
	(enum undo redo new load insert save clear crop share copies teachers voice mute)
	(enum style)
	(enum snap snap_angle keep_shape)
	(enum radius ink)
	(enum mode)
	(enum ruler protractor full_protractor set_square set_square45 menu swatches)
	(enum group ungroup delete duplicate to_front to_back
		align_left align_hcenter align_right align_top align_vcenter align_bottom)
	(enum paper_size text))

(defun trans (%0)
	;transparent colour, a marker's
	(+ (logand 0xffffff %0) 0x60000000))

(defq +min_width 480 +min_height 320 +paper_col 0xffF8F8FF +paper_ink 0xffADD8E6
	;what a pen draws for each button of the mode bar, and how wide for each of the widths
	*modes* (list :select :pen :line :arrow :arrow2 :rect :ellipse :frect :fellipse :text :eraser)
	*widths* (list 3.0 6.0 12.0)
	*styles* (list :plain :grid :lines :axis)
	;the pens, eight solid and eight markers, each an ink, an argb. Chris:
	;"We start with basic 8 pens and 8 markers (markers are just
	;transparent pens (and the most likely magic marker colours)". Any is
	;filled with another ink from the swatches, (swatches-open), and the
	;document keeps them
	*palette* (cat (list +argb_black +argb_white +argb_red +argb_green +argb_blue +argb_cyan +argb_yellow +argb_magenta)
		(map (const trans) '(0xffffff00 0xff00ff00 0xffff40c0 0xffff9900 0xff00ffff 0xff3070ff 0xffff3030 0xffa050ff)))
	;the inks a new document's pens have, Chris: "a new document resets to
	;the standard default pens and markers inks"
	*pens_default* (cat *palette*)
	*board* (Board))

(ui-window *window* ()
	(ui-title-bar *title* "Whiteboard" (+sym_close +sym_max +sym_min) +event_close)
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *main_toolbar* ()
			(ui-buttons (+sym_undo +sym_redo) +event_undo)
			(ui-buttons (+sym_new +sym_open +sym_insert +sym_save) +event_new)
			(ui-buttons (+sym_clear +sym_cut) +event_clear)
			(ui-buttons (+sym_media_join +sym_copy +sym_eraser) +event_share)
			(ui-buttons (+sym_mic +sym_mute) +event_voice))
		(. (ui-radio-bar *style_toolbar* (+sym_plain +sym_grid +sym_lines +sym_axis)
				(:paper :paper_toolbar2)) :connect +event_style)
		(ui-tool-bar *snap_toolbar* ()
			(ui-buttons (+sym_snap +sym_snap_angle +sym_lock) +event_snap))
		(ui-tool-bar *zoom_toolbar* (:paper :paper_toolbar2)
			(ui-buttons (+sym_zoom_in +sym_zoom_out) +event_zoom_in))
		;each text field the last of its row, as wide as is left, Chris: "the
		;text fields be the last item, stretch to fit the gap left"
		(. (ui-textfield *size_field* (:paper +argb_white :hint_text "width x height" :clear_text "1024x768"
					:min_width 120)) :connect +event_paper_size))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(. (ui-radio-bar *mode_toolbar* (+sym_select +sym_pen +sym_line +sym_arrow +sym_double_arrow
					+sym_rect +sym_circle +sym_filled_rect +sym_filled_circle +sym_text +sym_eraser)
				(:paper :paper_toolbar2)) :connect +event_mode)
		(. (ui-radio-bar *radius_toolbar* (+sym_small +sym_medium +sym_large)) :connect +event_radius)
		(ui-tool-bar *tool_toolbar* (:paper :paper_toolbar2)
			(ui-buttons (+sym_ruler +sym_protractor +sym_full_protractor +sym_set_square +sym_set_square45) +event_ruler)
			(ui-buttons (+sym_menu +sym_palette) +event_menu))
		(. (ui-textfield *text_field* (:paper +argb_white :hint_text "words to put down" :clear_text ""
					:min_width 160)) :connect +event_text))
	(ui-flow _ (:flow_flags +flow_right_fill)
		(ui-tool-bar *selection_toolbar* ()
			(ui-buttons (+sym_group +sym_ungroup) +event_group)
			(ui-buttons (+sym_delete +sym_duplicate) +event_delete)
			(ui-buttons (+sym_to_front +sym_to_back) +event_to_front)
			(ui-buttons (+sym_align_left +sym_align_hcenter +sym_align_right) +event_align_left)
			(ui-buttons (+sym_align_top +sym_align_vcenter +sym_align_bottom) +event_align_top))
		;the inks on the same row, Chris: "the toolbar getting a bit big"
		(. (ui-radio-bar *ink_toolbar* (+sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen
					+sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen +sym_pen)
				(:font :font_medium_symbol :paper :paper_toolbar2)) :connect +event_ink)
		(ui-backdrop _ (:paper :paper_toolbar)))
	(ui-element *image_scroll* (Board-frame)
		(:min_width +min_width :min_height +min_height :paper :paper_slider)
		(ui-flow *board_stack* (:flow_flags +flow_stack_fill)
			(ui-element *board_view* (Board-view *board*))
			;what is round the document, the desk it lies on
			(ui-backdrop *backdrop* (:paper 0xffa8acb0)))))

;a radio bar is of one pick, and is still drawn as groups: these begin one.
;Select, what draws a line, what draws a shape, text, the eraser; the pens and
;the markers
(each (lambda ((bar starts))
		(each (# (def (elem-get (. bar :children) %0) :group_start :t)) starts))
	(list (list *mode_toolbar* '(1 5 9 10)) (list *ink_toolbar* '(8))))

(ui-tool-tips *main_toolbar*
	'("undo" "redo" "new" "open" "insert" "save" "clear" "crop" "share" "copies" "teachers" "voice" "mute"))

(ui-tool-tips *style_toolbar*
	'("plain" "grid" "lines" "axis"))

(ui-tool-tips *snap_toolbar*
	'("snap grid" "snap angle" "lock shape"))

(ui-tool-tips *zoom_toolbar*
	'("zoom in" "zoom out"))

(ui-tool-tips *mode_toolbar*
	'("select" "pen" "line" "arrow" "double arrow" "rect" "ellipse"
		"filled rect" "filled ellipse" "text" "eraser"))

(ui-tool-tips *radius_toolbar*
	'("thin" "medium" "thick"))

(ui-tool-tips *tool_toolbar*
	'("ruler" "protractor" "full protractor" "square 30" "square 45" "menu" "palette"))

(ui-tool-tips *selection_toolbar*
	'("group" "ungroup" "delete" "duplicate" "to front" "to back"
		"align left" "align centre" "align right" "align top" "align middle" "align bottom"))

(defun pen-show (button color)
	;a pen shows its ink, and a pen of none, wholly see through, a cross
	(def button :ink (if (board-none? color) +argb_black color)
		:text (num-to-utf8 (if (board-none? color) +sym_close +sym_pen)))
	(.-> button :layout :dirty_all))
(each (const pen-show) (. *ink_toolbar* :children) *palette*)
;the ink, tool and width bars are binders and show no pick, the paper is
;everybody's and shows its own
(. *style_toolbar* :set_selected 1)
