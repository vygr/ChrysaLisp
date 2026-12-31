;;;;;;;;;;;;;;;
; hchart widget
;;;;;;;;;;;;;;;

(import "././label/lisp.inc")
(import "././flow/lisp.inc")
(import "././grid/lisp.inc")
(import "././progress/lisp.inc")

;how much of the way down to what its bars now want a chart's maximum goes at
;each (:update_scale), one part in so many
(defq +hchart_fall 16)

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
		:flow_flags +flow_down_fill :maximum 1 :value 0 :whole :nil :border 0)

	(defgetmethod :bar_grid)

	(defmethod :add_bar ()
		; (. hchart :add_bar) -> progress
		(. (get :bar_grid this) :add_child (defq bar (Hchart-bar)))
		bar)

	(defmethod :show_bar (bar val unit)
		; (. hchart :show_bar bar val unit) -> hchart
		;a bar of the chart at val, whose maximum is no less than that, in whole
		;units, and comes back down by (:update_scale)
		(def this :whole unit :maximum (max (get :maximum this) (align (max val 1) unit)))
		(def (. bar :dirty) :value val)
		this)

	(defmethod :layout_bars ()
		; (. hchart :layout_bars) -> hchart
		(. (get :bar_grid this) :layout)
		this)

	(defmethod :update_scale ()
		; (. hchart :update_scale) -> hchart
		;the marks as its maximum is, that first a part of the way down to
		;the most any bar now is, if that is less. One whose maximum is the
		;app's own, not of (:show_bar), stays
		(raise :maximum :units :whole)
		(defq scale (.-> (get :scale_grid this) :dirty_all :children) bars (get :bar_grid this))
		(when (and whole (> maximum (defq want (align (reduce (# (max %0 (get :value %1))) (. bars :children) 1) whole))))
			(def this :maximum (setq maximum (- maximum (max 1 (/ (- maximum want) +hchart_fall)))))
			(. bars :dirty_all))
		(each (lambda (mark)
				(defq val (/ (* maximum (inc (!))) (length scale)))
				(def mark :text (str (/ val units) "|"))
				(. mark :constrain :t)) scale)
		this))
