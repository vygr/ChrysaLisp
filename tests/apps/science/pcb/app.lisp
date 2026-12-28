;assures apps/science/pcb/app apps/science/pcb/viewer apps/science/pcb/ui apps/science/pcb/actions
(report-header "Pcb: a board shown, its buttons, and what is sent to the router, with no window opened")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
;the router started is this mailbox, which keeps the job it is sent
(defq pa_child (mail-mbox))
(redefun open-child (file mode) pa_child)
(import "apps/science/pcb/app.lisp")

(defq pa_none (list))
(each (lambda (view)
		;a widget's own send to its id, less than 0
		(each (# (or (neg? %0) (lambda-func? (. *event_map* :find %0)) (push pa_none %0))) (get :targets view)))
	(filter (const Button?) (. *window* :flatten)))
(assert-list-eq "every button of the window has an action" '() pa_none)
(assert-true "the zoom it has at first is one its buttons give"
	(<= +min_zoom (. (config-default) :find :zoom) +max_zoom))

;a board shown, as many pixels to a unit of it as the zoom
(defun pa-border ()
	; (pa-border) -> (along up)
	;what is drawn past the board's own size, in its units
	(map (# (- (/ %0 (n2i (get :zoom *window*))) %1)) (. (get :child pcb_scroll) :pref_size) (slice (first pcb) 0 2)))
(def *window* :zoom +min_zoom)
(win-load "apps/science/pcb/data/test4.pcb")
(defq pa_border (pa-border))
(assert-true "a board is drawn as big as it says, and as much round it each way" (and (apply (const =) pa_border) (<= 0 (first pa_border) 4)))
((. *key_map_control* :find (code "}")))
(assert-eq "a step nearer" 6.0 (get :zoom *window*))
(assert-list-eq "and drawn again at it" pa_border (pa-border))
(times 12 ((. *event_map* :find +event_zoom_in)))
(assert-eq "no nearer than the most" +max_zoom (get :zoom *window*))
(times 12 ((. *event_map* :find +event_zoom_out)))
(assert-eq "nor further than the least" +min_zoom (get :zoom *window*))

;the bars that pick one of a few: a key lights its button
(defun pa-key (key)
	; (pa-key key) -> (mode shown mode_button layer_button)
	((. *key_map* :find (code key)))
	(list *mode* *show* (. *mode_toolbar* :get_selected) (. *layer_toolbar* :get_selected)))
(assert-list-eq "gerber, and back" '(1 0) (list (third (pa-key "g")) (third (pa-key "a"))))
(assert-list-eq "all layers is the first button, layer 1 the next, 4 the last"
	(list (list +pcb_mode_normal +pcb_show_all 0 0) (list +pcb_mode_normal 0 0 1) (list +pcb_mode_normal 3 0 4))
	(map (const pa-key) '("0" "1" "4")))
(. *layer_toolbar* :set_selected 2)
((. *event_map* :find +event_layer))
(assert-eq "and a button shows what its key does" 1 *show*)

;the job: the settings of its spinners, each in its own place, and the board
(defq select (task-mboxes +select_size))
(each (lambda ((spinner &ignore) value) (def spinner :value value)) (route-spinners) '(2 7 3 1 2))
(route)
(defq pa_job (mail-read pa_child))
(assert-list-eq "the settings as they are shown" '(2 7 3 1 2)
	(getf-> pa_job +pcb_job_grid_res +pcb_job_vias_cost +pcb_job_flood_range +pcb_job_even_range +pcb_job_odd_range))
(assert-list-eq "where to answer" (list (elem-get select +select_reply) (elem-get select +select_prog))
	(getf-> pa_job +pcb_job_reply +pcb_job_prog))
(assert-eq "and the board as it was read" (load "apps/science/pcb/data/test4.pcb") (slice pa_job +pcb_job_data -1))
(defq pa_was (elem-get select +select_reply))
(stop-route)
(assert-eq "told to stop by an empty message" "" (mail-read pa_child))
(assert-true "what it still says is not heard" (nql pa_was (elem-get select +select_reply)))
