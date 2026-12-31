;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; A turn in three sliders, about x, y and z, for an app that shows a thing
; in three dimensions. It holds the three angles, whole, the sliders show
; them to a thousandth of a turn. A slider moved is its one event.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;module
(env-push)

(import "gui/lisp.inc")
(import "././consts/numbers.inc")

;the steps of a slider, all the way round, and how wide its thumb is in
;them, enough to take hold of
(defq +turn_steps 1000 +turn_thumb 50)

(defun turn-step (angle)
	; (turn-step angle) -> num
	;where a slider is for an angle, the nearest
	(n2i (+ (/ (* angle (const (n2d +turn_steps))) +double_2pi) +double_1/2)))

(defclass Turn () (Flow)
	; (Turn) -> turn
	(def (defq names (Grid)) :grid_width 1)
	(view-variant names :font :font_body)
	(def (defq bars (Grid)) :grid_width 1)
	(defq sliders (map (lambda (name)
				(def (defq label (Label)) :text name
					:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
				(view-variant label :border :border_label)
				(def (defq slider (Slider)) :value 0 :maximum +turn_steps :portion +turn_thumb)
				(view-variant slider :paper :paper_slider)
				;as high as a slider is, in the middle of the row its name is as high as
				(def (defq row (Flow)) :flow_flags (bit-mask +flow_flag_right +flow_flag_lastw +flow_flag_align_vcenter))
				(. names :add_child label)
				(. bars :add_child (. row :add_child slider))
				(. slider :connect (. this :get_id))
				slider)
			'("X rot:" "Y rot:" "Z rot:")))
	(.-> this (:add_child names) (:add_child bars))
	(def this :flow_flags +flow_right_fill :sliders sliders
		:angles (list +double_0 +double_0 +double_0))

	(defmethod :get_turn ()
		; (. turn :get_turn) -> (x y z)
		(get :angles this))

	(defmethod :set_turn (x y z)
		; (. turn :set_turn x y z) -> turn
		;the angles, and the sliders to them
		(def this :angles (list x y z))
		(each (# (set (. %0 :dirty) :value (turn-step %1))) (get :sliders this) (get :angles this))
		this)

	(defmethod :spin (x y z)
		; (. turn :spin x y z) -> turn
		;turned on by so much about each
		(apply (const .) (cat (list this :set_turn)
				(map (# (% (+ %0 %1) +double_2pi)) (get :angles this) (list x y z)))))

	(defmethod :action (event)
		; (. turn :action event) -> turn
		;a slider moved is the angle it is of, the other two are left whole
		(defq id (getf event +ev_msg_action_source_id))
		(def this :angles (map (# (if (= (. %0 :get_id) id)
						(/ (* (n2d (get :value %0)) +double_2pi) (const (n2d +turn_steps))) %1))
				(get :sliders this) (get :angles this)))
		(. this :emit)))

;module
(export-classes '(Turn))
(env-pop)
