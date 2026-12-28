;;;;;;;;;;;;;;;;;
; state load/save
;;;;;;;;;;;;;;;;;

(import "lib/files/config.inc")

(defq +config_version 100 +config_file (cat (get :home *env*) +state_filename))

(defun config-state ()
	; (config-state) -> emap
	;the zoom, and what is looked for and how, as they are now
	(scatter (Emap) :version +config_version :zoom (get :zoom *window*) :find (. *find_text* :get_text)
		:whole_words *whole_words* :regexp *regexp* :ignore_case *ignore_case*))

(defun config-save ()
	(config-keep +config_file (config-state)))

(defun config-load ()
	;as they were, or as the app starts with them
	(bind '(zoom find_txt wwords regx icase)
		(gather (config-kept +config_file +config_version (config-state))
			:zoom :find :whole_words :regexp :ignore_case))
	(def *window* :zoom zoom)
	(. *find_text* :set_text find_txt)
	(setq *whole_words* wwords *regexp* regx *ignore_case* icase)
	(update-find-toolbar))
