(report-header "Docs: an action for all its window sends, and for its keys")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/desktop/docs/app.lisp")

(defq da_none (list))
(each (lambda (view)
		;a widget's own send to its id, less than 0
		(each (# (or (neg? %0) (lambda-func? (. *event_map* :find %0)) (push da_none %0))) (get :targets view)))
	(filter (const Button?) (. *window* :flatten)))
(assert-list-eq "every button of the window has an action" '() da_none)
(assert-true "a document of the tree and a link of the page too"
	(every (# (lambda-func? (. *event_map* :find %0))) (list +event_file_leaf_action +event_link)))
(defq da_acts (list))
(. *event_map* :each (lambda (event action) (push da_acts action)))
(assert-true "each to its own, no two of them the one" (every (# (= (find %0 da_acts) (!))) da_acts))
(assert-true "a key with control does what its button does"
	(every (lambda ((key event)) (eql (. *key_map_control* :find (code key)) (. *event_map* :find event)))
		(list (list "n" +event_next) (list "N" +event_prev) (list "=" +event_max) (list "-" +event_min)
			(list "}" +event_zoom_in) (list "{" +event_zoom_out))))

;the environment its lisp blocks run in and the app's hold each other: it is
;let go of, or this task never ends
(defq da_env (env))
(while da_env (undef da_env '*handler_env*) (setq da_env (penv da_env)))
