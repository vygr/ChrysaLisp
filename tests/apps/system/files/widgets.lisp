(report-header "The file picker: its window, and the ids of what it sends")
(defq main :nil)
(import "apps/system/files/child.lisp")

;a place and a row are each an id and how many from it: the places end
;where the rows start, and none is an action's
(assert-eq "the rows are past the last of the places" (+ +event_place +places_max) +event_item)
(assert-true "the places past every action" (every (# (< %0 +event_place))
	(list +event_close +event_up +event_path +event_ok +event_kinds +event_filter)))
(defun fw-sent (view)
	;what a view of the window sends when it is used
	(get :targets view))
(assert-list-eq "each field sends its own, a name is an OK"
	(list (list +event_path) (list +event_filter) (list +event_kinds) (list +event_ok))
	(map (const fw-sent) (list *path* *filter* *kinds* *name*)))
(defq fw_buttons (list))
(each (# (each (# (push fw_buttons %0)) (fw-sent %0))) (filter (const Button?) (. *window* :flatten)))
(assert-list-eq "the buttons: close, up and OK" (sort (list +event_close +event_up +event_ok) (const -)) (sort fw_buttons (const -)))
(assert-true "the sheet knows the rows it is made to fit" (eql (get :rows *scroll*) *list*))
