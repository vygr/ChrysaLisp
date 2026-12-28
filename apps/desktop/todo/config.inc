;;;;;;;;;;;;;;;
; configuration
;;;;;;;;;;;;;;;

(import "lib/files/config.inc")

(defq *config* :nil +config_version 100 +config_file (cat (get :home *env*) "todo.tre"))

(defun config-default ()
	(scatter (Emap) :version +config_version :spacing 26 :todo (list) :done (list) :deleted (list)))

(defun config-load ()
	(setq *config* (config-kept +config_file +config_version (config-default))))

(defun config-update ()
	(bind '(todo_items done_items deleted_items)
		(map (# (map (# (. (last (. %0 :children)) :get_text)) %0))
			(map (# (. %0 :children)) (list *todo_flow* *done_flow* *deleted_flow*))))
	(scatter *config* :todo todo_items :done done_items :deleted deleted_items))

(defun config-save ()
	(config-update)
	(config-keep +config_file *config*))
