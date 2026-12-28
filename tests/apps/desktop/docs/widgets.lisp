(report-header "Docs: the buttons of its window, what each sends and says")
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/desktop/docs/widgets.inc")

(defun dw-sends (view)
	; (dw-sends view) -> (event ...)
	;what the buttons of a view send, in order, but those a widget has of its
	;own, which send to its id, less than 0
	(filter (const pos?) (map (# (first (get :targets %0))) (filter (const Button?) (. view :flatten)))))
;a bar's buttons send a run of events from the first it is given, so its
;symbols are in the order of the (enums)
(assert-list-eq "back and forward" (list +event_back +event_forward) (dw-sends *history_toolbar*))
(assert-list-eq "the document before and the next" (list +event_prev +event_next) (dw-sends *buffer_toolbar*))
(assert-list-eq "the five of the find bar"
	(list +event_whole_words +event_regexp +event_ignore_case +event_find_down +event_find_up) (dw-sends *find_toolbar*))
(assert-list-eq "text entered to find goes down the page" (list +event_find_down) (get :targets *find_text*))
(assert-true "no two events of the window are the one" (apply (const /=) (dw-sends *window*)))
(each (lambda (bar)
		(assert-true "each button of a bar has a tip of its own, one or two words"
			(every (# (and (def? :tip_text %0) (<= 1 (length (split (get :tip_text %0) " ")) 2))) (. bar :children))))
	(list *history_toolbar* *buffer_toolbar* *find_toolbar*))
