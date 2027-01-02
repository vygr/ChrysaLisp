;module
(env-push)

(import "./ui.inc")

(defq *event_map* (scatter (Fmap)
		+event_close action-close
		+event_min action-minimise
		+event_max action-maximise
		+event_layout action-layout
		+event_new action-new
		+event_copy action-copy
		+event_paste action-paste
		+event_drop action-drop
		+event_stop action-stop
		+event_yes action-yes
		+event_no action-no
		+event_setup action-setup
		+event_say action-say
		+event_scroll action-scroll
		+event_session action-session)

	*key_map* (scatter (Fmap)
		+char_lf action-say
		+char_cr action-say
		+char_backspace action-backspace)

	*key_map_control* (scatter (Fmap)
		(ascii-code "c") action-copy
		(ascii-code "v") action-paste
		(ascii-code "n") action-new))

;module
(export-classes '(Page Talk))
(export-symbols '(*event_map* *key_map* *key_map_control* config-load config-save sessions-show session-show session-item
	session-button page-size page-show page-scroll history-move tab-words doing-show state-ask status part-add ask-shown ask-ended action-insert action-paste action-stop settings-took))
(env-pop)
