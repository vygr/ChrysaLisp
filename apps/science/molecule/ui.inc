;;;;;;;;;;;;;;;;;;;;;;;;
; user interface actions
;;;;;;;;;;;;;;;;;;;;;;;;

(defun action-prev ()
	(setq *mol_index* (% (+ *mol_index* -1 (length sdf_files)) (length sdf_files))
		*dirty* :t)
	(sdf-file *mol_index*))

(defun action-next ()
	(setq *mol_index* (% (+ *mol_index* 1 (length sdf_files)) (length sdf_files))
		*dirty* :t)
	(sdf-file *mol_index*))

(defun set-size (size)
	(setq canvas_size size *dirty* :t)
	(def *main_widget* :want_width size :want_height size)
	(. *window* :fit))

(defun action-minimise ()
	(set-size +min_size))

(defun action-maximise ()
	(set-size +max_size))

(defun action-layout ()
	(bind '(w h) (. *main_widget* :get_size))
	(setq canvas_size (min w h) *dirty* :t))

(defun action-close ()
	(setq *running* :nil))

(defun action-auto ()
	(setq *auto_mode* (not *auto_mode*))
	(def (. (third (. *main_toolbar* :children)) :dirty) :highlighted *auto_mode*))

(defun action-turn ()
	;a slider is moved, and it no longer turns by itself
	(if *auto_mode* (action-auto))
	(setq *dirty* :t))

(defun action-style ()
	(def (. *main_widget* :dirty) :style
			(elem-get '(:plain :grid :axis) (. *style_toolbar* :get_selected))))
