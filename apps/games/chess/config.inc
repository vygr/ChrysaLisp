;;;;;;;;;;;;;;;
; configuration
;;;;;;;;;;;;;;;

(import "lib/files/config.inc")

(defq *config* :nil +config_version 100 +config_file (cat (get :home *env*) "chess.tre"))

(defun config-default ()
	(scatter (Emap)
		:history (list "RNBQKBNRPPPPPPPP                                pppppppprnbqkbnr    ")
		:redo_stack (list) :human_color +white :color +white :version +config_version))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default)))
	(setq history (. *config* :find :history)
		redo_stack (. *config* :find :redo_stack)
		color (. *config* :find :color)
		human_color (. *config* :find :human_color)
		brd (last history)))

(defun config-save ()
	(scatter *config* :history history :redo_stack redo_stack :color color :human_color human_color)
	(config-keep +config_file *config*))
