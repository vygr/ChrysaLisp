;;;;;;;;;;;;;;;;
; spinner widget
;;;;;;;;;;;;;;;;

(import "././button/lisp.inc")
(import "././flow/lisp.inc")
(import "././grid/lisp.inc")

(defclass Spinner () (Flow)
	; (Spinner) -> spinner
	;the two are as low as their symbols, one over the other, so that a
	;spinner is no taller than a button beside it
	(def (defq button_grid (Grid))
		:grid_width 1 :border 1 :border_gap 0)
	(view-variant button_grid :font :font_tiny_symbol)
	(def (defq label (Label))
		:text (str (get :value this)) :min_width 32
		:flow_flags (bit-mask +flow_flag_right +flow_flag_align_vcenter))
	(view-variant label :border :border_textfield)
	(view-variant label :paper :paper_field)
	(view-variant label :ink :ink_no_hint)
	(def (defq up_button (Button)) :text (num-to-utf8 +sym_up))
	(def (defq down_button (Button)) :text (num-to-utf8 +sym_down))
	(each (# (def %0 :border_pad 0 :min_width 18
			:flow_flags (bit-mask +flow_flag_align_hcenter +flow_flag_align_vcenter))) (list up_button down_button))
	(.-> this (:add_child label) (:add_child button_grid))
	(.-> button_grid (:add_child up_button) (:add_child down_button))
	(. up_button :connect (. this :get_id))
	(. down_button :connect (. this :get_id))
	(def this :flow_flags +flow_right
		:value 0 :maximum 0 :minimum 0 :value_label label
		:up_id (. up_button :get_id) :down_id (. down_button :get_id))

	(defmethod :layout ()
		; (. spinner :layout) -> spinner
		;the value may have been set from outside, and be longer
		(. (get :value_label this) :set_text (str (get :value this)))
		(.super this :layout))

	(defmethod :action (event)
		; (. spinner :action event) -> spinner
		(raise :value :value_label
			(src_id (getf event +ev_msg_action_source_id)))
		(cond
			((= src_id (get :up_id this)) (++ value))
			((= src_id (get :down_id this)) (-- value)))
		(setq value (max (min (get :maximum this) value) (get :minimum this)))
		(lower :value)
		(.-> value_label (:set_text (str value)) (:constrain :t) :dirty)
		(. this :emit)))
