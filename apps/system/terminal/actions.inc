;module
(env-push)

;;;;;;;;;
; actions
;;;;;;;;;

(import "lib/files/urls.inc")
(import "./utils.inc")
(import "./state.inc")
(import "./cursor.inc")
(import "./edit.inc")
(import "apps/tools/edit/select.inc")
(import "./clipboard.inc")
(import "./ui.inc")

(defq
	*event_map* (scatter (Fmap)
		+event_close action-close
		+event_min action-minimise
		+event_max action-maximise
		+event_copy action-copy
		+event_paste action-paste
		+event_paragraph action-select-paragraph
		+event_layout action-layout
		+event_xscroll action-xscroll
		+event_yscroll action-yscroll)

	*key_map* (scatter (Fmap)
		+key_left action-left
		+key_right action-right
		+key_up action-up
		+key_down action-down
		+key_home action-home
		+key_end action-end
		+char_lf action-break
		+char_cr action-break
		+char_backspace action-backspace
		+char_delete action-delete
		+char_tab action-tab
		+char_esc action-escape)

	*key_map_shift* (scatter (Fmap)
		+key_left action-left-select
		+key_right action-right-select
		+key_home action-home-select
		+key_end action-end-select)

	*key_map_control* (scatter (Fmap)
		(ascii-code "d") action-escape
		(ascii-code "D") action-abort
		(ascii-code "r") action-history-find
		(ascii-code "w") action-select-word
		(ascii-code "W") action-copy-word
		(ascii-code "l") action-select-line
		(ascii-code "L") action-copy-line
		(ascii-code "p") action-select-paragraph
		(ascii-code "P") action-copy-paragraph
		(ascii-code "c") action-copy
		(ascii-code "v") action-paste
		(ascii-code "{") action-scale-down
		(ascii-code "}") action-scale-up
		(ascii-code "=") action-maximise
		(ascii-code "-") action-minimise))

;module
(export-symbols
	'(*event_map* *key_map* *key_map_shift* *key_map_control*
		action-insert config-load config-save config-note
		;what the history search keeps from one press to the next, and if
		;the history kept would not read. This is a module, what is not sent
		;out of it is gone when it has loaded
		*history_find* *history_found* *state_unread*))
(export-classes
	'(Viewer-edit Terminal-edit))
(env-pop)
