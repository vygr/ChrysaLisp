;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; onslaught persistent configuration & demo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(import "service/lock/app.inc")

(defq +config_version 100
	+config_file (cat (get :home *env*) "onslaught.tre")
	*config* :nil *best_demo_score* 0 *best_demo_data* :nil
	*session_best_score* 0 *session_best_demo* :nil
	*hiscore_names* :nil *hiscore_values* :nil *campaign_state* :nil
	+default_hiscore_names
		''("NEGROG (CAH)" "RUDMAN (CAH)" "GORVAR (CAH)" "TREGAR (CAH)"
			"TATGO  (CAH)" "GONIG  (CAH)" "INDIGO (CAH)" "MOLAT  (CAH)"
			"DENGAR (CAH)" "LOGRAA (CAH)")
	+default_hiscore_values
		''(10000 9000 8000 7000 6000 5000 4000 3000 2000 1000))

(defun config-default ()
	(scatter (Emap)
		:version +config_version
		:difficulty 0
		:mode +mode_auto
		:zoom *zoom*
		:hiscore_names +default_hiscore_names
		:hiscore_values +default_hiscore_values
		:demo_score 0
		:demo ""))

(defun config-load ()
	(setq *config* (with-read-lock +config_file
			(tree-load (file-stream +config_file))))
	(if (or (nil? *config*) (nql (. *config* :find :version) +config_version))
		(setq *config* (config-default)))
	(setq *menu_difficulty* (. *config* :find :difficulty)
		*menu_mode* (. *config* :find :mode)
		*game_mode* *menu_mode*
		*hiscore_names* (. *config* :find :hiscore_names)
		*hiscore_values* (. *config* :find :hiscore_values)
		*campaign_state* (. *config* :find :campaign)
		*best_demo_score* (. *config* :find :demo_score)
		*best_demo_data* (. *config* :find :demo)
		*session_best_score* *best_demo_score*
		*session_best_demo* *best_demo_data*
		;the zoom it was left at, one of a file kept before it was kept the
		;one it starts at
		*zoom* (max +zoom_min (min +zoom_max (ifn (. *config* :find :zoom) *zoom*))))
	(def *window* :zoom *zoom*))

(defun config-save ()
	(when *session_best_demo*
		(setq *best_demo_score* *session_best_score*
			*best_demo_data* *session_best_demo*))
	(scatter *config*
		:difficulty *menu_difficulty*
		:mode *menu_mode*
		:zoom *zoom*
		:hiscore_names *hiscore_names*
		:hiscore_values *hiscore_values*
		:campaign *campaign_state*
		:demo_score *best_demo_score*
		:demo (or *best_demo_data* ""))
	(with-write-lock +config_file
		(tree-save (file-stream +config_file +file_open_write) *config*)))
