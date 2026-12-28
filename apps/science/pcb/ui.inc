;;;;;;;;;;;;;;;;;;;;;;;;
; user interface actions
;;;;;;;;;;;;;;;;;;;;;;;;

(defun action-close ()
	(setq *running* :nil))

(defun action-reset ()
	(route))

(defun action-open ()
	;the picker, at the board shown, its places those boards were taken from
	(. *picker* :ask :open "Open board..." *file* ".pcb" :nil "pcb" :t (list (cat *app_root* "data"))))

(defun action-scale-up ()
	(defq old_zoom (get :zoom *window*)
		new_zoom (max (min (+ old_zoom 1.0) +max_zoom) +min_zoom))
	(when (/= old_zoom new_zoom)
		(def *window* :zoom new_zoom)
		(win-zoom)))

(defun action-scale-down ()
	(defq old_zoom (get :zoom *window*)
		new_zoom (max (min (- old_zoom 1.0) +max_zoom) +min_zoom))
	(when (/= old_zoom new_zoom)
		(def *window* :zoom new_zoom)
		(win-zoom)))

(defun show-layer (show)
	;a layer shown, or +pcb_show_all, and its button lit
	(setq *show* show)
	(. *layer_toolbar* :set_selected (- show +pcb_show_all))
	(win-show))

(defun action-show-all () (show-layer +pcb_show_all))
(defun action-show-1 () (show-layer 0))
(defun action-show-2 () (show-layer 1))
(defun action-show-3 () (show-layer 2))
(defun action-show-4 () (show-layer 3))

(defun show-mode (mode)
	;the board shown another way, and its button lit
	(setq *mode* mode)
	(. *mode_toolbar* :set_selected mode)
	(win-show))

(defun action-mode-normal () (show-mode +pcb_mode_normal))
(defun action-mode-gerber () (show-mode +pcb_mode_gerber))

(defun action-layer ()
	(setq *show* (+ (. *layer_toolbar* :get_selected) +pcb_show_all))
	(win-show))

(defun action-mode ()
	(setq *mode* (. *mode_toolbar* :get_selected))
	(win-show))
