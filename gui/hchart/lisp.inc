;;;;;;;;;;;;;;;
; hchart widget
;;;;;;;;;;;;;;;

(import "././label/lisp.inc")
(import "././flow/lisp.inc")
(import "././grid/lisp.inc")
(import "././progress/lisp.inc")

(defclass Hchart-bar () (Progress)
	; (Hchart-bar) -> progress
	;one bar of a chart, all of them in the one trough

	(defmethod :groups () :t))

(defclass Hchart (name num_marks) (Flow)
	; (Hchart title num_marks) -> hchart
	(def (defq title (Label)) :text name)
	(view-variant title :paper :paper_page)
	(def (defq scale_grid (Grid)) :grid_width num_marks)
	(view-variant scale_grid :paper :paper_page)
	(view-variant scale_grid :font :font_medium_terminal)
	(def (defq bar_grid (Grid)) :grid_width 1)
	(times num_marks
		(def (defq _ (Label)) :text "|" :flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hright))
		(. scale_grid :add_child _))
	(.-> this (:add_child title) (:add_child scale_grid) (:add_child bar_grid))
	(def this :units 1 :scale_grid scale_grid :bar_grid bar_grid
		:flow_flags +flow_down_fill :maximum 1 :value 0 :border 0)

	(defgetmethod :bar_grid)

	(defmethod :add_bar ()
		; (. hchart :add_bar) -> progress
		(. (get :bar_grid this) :add_child (defq bar (Hchart-bar)))
		bar)

	(defmethod :show_bar (bar val unit)
		; (. hchart :show_bar bar val unit) -> hchart
		;a bar of the chart at val, whose maximum is the most any has been, in
		;whole units
		(def this :maximum (align (max val (get :maximum this)) unit))
		(def (. bar :dirty) :value val)
		this)

	(defmethod :layout_bars ()
		; (. hchart :layout_bars) -> hchart
		(. (get :bar_grid this) :layout)
		this)

	(defmethod :update_scale ()
		; (. hchart :update_scale) -> hchart
		(raise :maximum :units)
		(defq scale (.-> (get :scale_grid this) :dirty_all :children))
		(each (lambda (mark)
				(defq val (/ (* maximum (inc (!))) (length scale)))
				(def mark :text (str (/ val units) "|"))
				(. mark :constrain :t)) scale)
		this))
