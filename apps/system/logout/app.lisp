(import "usr/env.inc")
(import "gui/lisp.inc")

(enums +event +event_size
	(enum logout quit shutdown))

(defq +sign_size 72)

(defun warning-sign (size col)
	; (warning-sign size col) -> canvas
	;a triangle of glass with round corners, as a window's own buttons are
	(defq canvas (Canvas size size 1) s (n2q size) r (* s 0.09) c (/ s 2.0)
		top (* s 0.17) foot (* s 0.83) mark (skin-mix col 0 0.8)
		shape (path c top (* s 0.89) foot (* s 0.11) foot)
		shine (path c (* s 0.17) (* s 0.67) (* s 0.47) (* s 0.33) (* s 0.47)))
	(. canvas :set_canvas_flags +canvas_flag_antialias)
	(. canvas :fill 0)
	;its rim, then its face, each the triangle and a round line on its edge
	(each (lambda ((light dark r))
			(. canvas :set_linear 0.0 (- top r) 0.0 (+ foot r) `((0.0 ,light) (1.0 ,dark)))
			(.-> canvas (:fpoly 0.0 0.0 +winding_none_zero (path-stroke-polygon shape r +join_round))
				(:fpoly 0.0 0.0 +winding_none_zero (list shape))))
		(list (list (skin-mix col 0 0.3) (skin-mix col 0 0.5) r)
			(list (skin-mix col 0xffffff 0.35) (skin-mix col 0 0.12) (- r 1.2))))
	;the shine on its top, and its mark
	(. canvas :set_linear 0.0 (* s 0.17) 0.0 (* s 0.47) '((0.0 0x70ffffff) (1.0 0x08ffffff)))
	(. canvas :fpoly 0.0 0.0 +winding_none_zero (list shine))
	(. canvas :set_color mark)
	(.-> canvas (:fpoly 0.0 0.0 +winding_none_zero
			(list (path-stroke-polyline (path c (* s 0.38) c (* s 0.6)) (* s 0.045) +join_round +cap_round +cap_round)))
		(:fpoly 0.0 0.0 +winding_none_zero (list (path-gen-arc c (* s 0.75) 0.0 +fp_2pi (* s 0.05) (path))))
		(:swap +pixmap_mode_normal)))

(ui-window *window* (:resizable :nil)
	(ui-title-bar _ "Logout Manager" () ())
	(ui-element _ (warning-sign +sign_size (get :paper_warning *env*)))
	(ui-label _ (:text "Do you wish to exit?"
			:flow_flags (logior +flow_flag_align_vcenter +flow_flag_align_hcenter)))
	(ui-grid _ (:grid_width 2)
		(ui-buttons ("Cancel") +event_close)
		(ui-buttons ("Logout" "Quit" "Shutdown") +event_logout)))

(defun main ()
	(. *window* :open :middle)
	(while (cond
			((= (defq id (getf (defq msg (mail-read (task-mbox))) +ev_msg_target_id)) +event_layout)
				;resized GUI
				(. *window* :middle))
			((= id +event_close)
				;app close
				:nil)
			((= id +event_logout)
				;logout button
				(gui-logout-rpc))
			((= id +event_quit)
				;quit button, this desktop goes, the network lives on
				;while it has another desktop, or a terminal
				(gui-quit-rpc))
			((= id +event_shutdown)
				;shutdown button, every node of this network that is on
				;this machine goes, this one last
				(defq me (task-nodeid))
				(each (# (open-task "apps/system/logout/shutdown.lisp" %0 +kn_call_pin 0 (task-mbox)))
					(filter (# (nql %0 me)) (lisp-nodes :t)))
				(task-sleep 200000)
				(pii-exit))
			((. *window* :event msg))))
	(. *window* :close))
