;;;;;;;;;;;;;;;
; configuration
;;;;;;;;;;;;;;;

;what the app was showing when it was last closed, kept in the user's home,
;see docs/ai_digest/app_configuration.md: the tab shown and the run watched,
;by its name, watched again if it is there. Only the state of the app, not
;where its window was

(import "service/lock/app.inc")

(defq *config* :nil +config_version 100 +config_file (cat (get :home *env*) "telemetry.tre"))

(defun config-default ()
	;the first time: no tab chosen, each shown as a run comes to it, and no
	;run, the first there is watched
	(scatter (Emap) :version +config_version :tab :nil :run :nil))

(defun config-load ()
	;the defaults with what was kept laid over them, so a key added since it
	;was kept has its default, and one no longer used is passed over. A file
	;of a later version than this, or none, gives the defaults
	(setq *config* (config-default))
	(and (defq old (with-read-lock +config_file
				(tree-load (file-stream +config_file))))
		(<= +config_since (ifn (. old :find :version) 0) +config_version)
		(. old :each (lambda (key val)
			(unless (eql key :version) (. *config* :insert key val))))))

(defun config-update ()
	;the config as the app is, the tab shown and the run watched
	(scatter *config*
		:tab (. (. *stack* :get_radio_bar) :get_selected)
		:run (if watching (first watching))))

(defun config-save ()
	(config-update)
	(with-write-lock +config_file
		(tree-save (file-stream +config_file +file_open_write) *config*)))
