(report-header "Flow: where each of what is in one goes, by its flags")
;nothing before it, so what it needs and does not import is an error here
(import "gui/flow/lisp.inc")
(import "usr/env.inc")
(import "gui/lisp.inc")

(defun fw-flow (flags kids)
	; (fw-flow flags kids) -> flow
	;a flow of views, the least each may be (w h)
	(def (defq flow (Flow)) :flow_flags flags :paper 0)
	(each (lambda ((w h))
			(def (defq view (View)) :min_width w :min_height h)
			(. flow :add_child view))
		kids)
	flow)

(defun fw-hide (flow index)
	; (fw-hide flow index) -> flow
	(. (elem-get (. flow :children) index) :set_flags +view_flag_hidden +view_flag_hidden)
	flow)

(defun fw-laid (flow)
	; (fw-laid flow) -> ((x y w h) ...)
	;where each goes in a flow of 100 by 60
	(. flow :change 0 0 100 60 :t)
	(map (# (. %0 :get_bounds)) (. flow :children)))

(defq fw_kids '((10 20) (30 5)))
(defun fw-goes (flags)
	(fw-laid (fw-flow flags fw_kids)))

;one after another from the side they start at, and each all the way across
(assert-list-eq "right, each its width and the flow's height, left, the first at the right, down, each its height and the flow's width, and up, the first at the bottom"
	'(((0 0 10 60) (10 0 30 60)) ((90 0 10 60) (60 0 30 60)) ((0 0 100 20) (0 20 100 5)) ((0 40 100 20) (0 35 100 5)))
	(map (const fw-goes) (list +flow_right +flow_left +flow_down +flow_up)))

;the last has what is left
(assert-list-eq "right, the last to the far side, left, to the near one, down, to the bottom, up, to the top, and a stack, all of it to each"
	'(((0 0 10 60) (10 0 90 60)) ((90 0 10 60) (0 0 90 60)) ((0 0 100 20) (0 20 100 40)) ((0 40 100 20) (0 0 100 40)) ((0 0 100 60) (0 0 100 60)))
	(map (const fw-goes) (list +flow_right_fill +flow_left_fill +flow_down_fill +flow_up_fill +flow_stack_fill)))

;across the way they go, not filled but put to a side or the middle
(assert-list-eq "right, each in the middle of the height, at the bottom, and at the top" '(((0 20 10 20) (10 27 30 5)) ((0 40 10 20) (10 55 30 5)) ((0 0 10 20) (10 0 30 5)))
	(map (# (fw-goes (logior +flow_flag_right %0))) (list +flow_flag_align_vcenter +flow_flag_align_vbottom +flow_flag_align_vtop)))
(assert-list-eq "down, each in the middle of the width, at the right, and at the left" '(((45 0 10 20) (35 20 30 5)) ((90 0 10 20) (70 20 30 5)) ((0 0 10 20) (0 20 30 5)))
	(map (# (fw-goes (logior +flow_flag_down %0))) (list +flow_flag_align_hcenter +flow_flag_align_hright +flow_flag_align_hleft)))

;the least it may be
(defun fw-least (flags)
	(. (fw-flow flags fw_kids) :pref_size))
(assert-list-eq "right or left, all their widths and the most of their heights, down or up, the other way about, a stack, the most each way" '((40 20) (40 20) (30 25) (30 25) (30 20))
	(map (const fw-least) (list +flow_right +flow_left +flow_down +flow_up +flow_stack_fill)))
(assert-list-eq "one of none" '(0 0) (. (fw-flow +flow_down '()) :pref_size))
(defq fw_floor (fw-flow +flow_right fw_kids))
(def fw_floor :min_width 35 :min_height 50)
(assert-list-eq "no less than it is told, on the way that is more" '(40 50) (. fw_floor :pref_size))

;one that is hidden takes no room, and those after it close up
(defq fw_hidden (fw-hide (fw-flow +flow_down '((10 20) (99 30) (30 5))) 1))
(assert-list-eq "one hidden is not counted, and has no size, the next in its place" '((30 25) ((0 0 100 20) (0 0 0 0) (0 20 100 5)))
	(list (. fw_hidden :pref_size) (fw-laid fw_hidden)))
