;;;;;;;;;;;;;;
; stack widget
;;;;;;;;;;;;;;

(import "././flow/lisp.inc")
(import "././button/lisp.inc")

(defclass Stack (tabs) (Flow)
	; (Stack tabs) -> stack
	(def (defq stack_flow (Flow)) :flow_flags +flow_stack_fill)
	(defq radio_bar (Radiobar tabs))
	(def this
		:flow_flags +flow_down_fill
		:stack_flow stack_flow
		:radio_bar radio_bar
		:stack_children (list))
	(view-variant radio_bar :paper :paper_toolbar)
	(.super this :add_child radio_bar)
	(.super this :add_child stack_flow)
	(. radio_bar :connect (. this :get_id))

	(defgetmethod :stack_flow)
	(defgetmethod :stack_children)
	(defgetmethod :radio_bar)

	(defmethod :add_child (child)
		; (. stack :add_child child) -> stack
		(raise :stack_flow :stack_children :radio_bar)
		(. stack_flow :add_back child)
		(push stack_children child)
		;the first is in front, its tab shown as it is till another is
		(if (= (length stack_children) 1) (. radio_bar :set_selected 0))
		this)

	(defmethod :add_tab (tab child)
		; (. stack :add_tab tab child) -> stack
		;a tab more at the end, named tab, its page child; the buttons laid
		;out again, the bar the size it was, and the page put in its place,
		;as a layout of the stack does neither
		(raise :radio_bar :stack_flow)
		(. radio_bar :add_button tab)
		(. this :add_child child)
		(. stack_flow :layout)
		(.-> radio_bar (:constrain :t) :dirty_all)
		this)

	(defmethod :remove_tab (tab_index)
		; (. stack :remove_tab tab_index) -> stack
		;the tab at tab_index and its page taken out, those after it one
		;place on; the first shown if it was the one shown
		(raise :stack_children :radio_bar)
		(when (< tab_index (length stack_children))
			(defq shown (. radio_bar :get_selected))
			(. (elem-get stack_children tab_index) :sub)
			(. radio_bar :remove_button tab_index)
			(def this :stack_children (erase stack_children tab_index (inc tab_index)))
			(cond
				((eql shown tab_index) (if (> (length (get :stack_children this)) 0) (. this :show_tab 0)))
				((and shown (> shown tab_index)) (. radio_bar :set_selected (dec shown))))
			;the buttons left laid out again, as :add_tab
			(.-> radio_bar (:constrain :t) :dirty_all))
		this)

	(defmethod :show_tab (tab_index)
		; (. stack :show_tab tab_index) -> stack
		(raise :stack_children :radio_bar)
		(when (< tab_index (length stack_children))
			(. (elem-get stack_children tab_index) :to_front)
			(. radio_bar :set_selected tab_index))
		(. this :emit))

	(defmethod :action (event)
		; (. stack :action event) -> stack
		(raise :radio_bar)
		(. this :show_tab (. radio_bar :get_selected))))
