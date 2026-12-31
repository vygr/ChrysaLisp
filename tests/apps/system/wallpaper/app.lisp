(report-header "Wallpaper: the picture nearest the screen's size, or a plain one")
(defq main :nil)
(import "usr/env.inc")
(import "gui/lisp.inc")
;there is no screen: what the GUI is to be given is kept, and a picture is
;not read, which one is kept
(defq wp_given (list) wp_read (list))
(redefun gui-rpc (view cmd) (push wp_given (list view cmd)) view)
(redefun canvas-load (file &rest _) (push wp_read file) (Canvas 64 48))
(import "apps/system/wallpaper/app.lisp")

(assert-eq "an app by its name" "apps/system/launcher/app.lisp" (app-path "system/launcher"))

(defq *env* (env 11) screen (View) wallpaper (View)
	images_info '((640 480 24) (1280 1024 32) (1920 1080 24)) wp_front (list))
(def *env* :wallpaper_images '("small" "middle" "wide") :wallpaper_paper 0xff123456)
(defun wp-of (w h)
	; (wp-of w h) -> (file opaque width height)
	;the picture a screen of that size gets, and the view of it
	(. screen :set_bounds 0 0 w h)
	(refresh-wallpaper)
	(bind '(view cmd) (last wp_given))
		(if (/= cmd +gui_rpc_type_add_back) (push wp_front cmd))
	(cat (list (last wp_read) (if (bits? (. view :get_flags) +view_flag_opaque) :t :nil)) (slice (. view :get_bounds) 2 4)))
(assert-list-eq "the first that covers it, a screen as big as one, between two, and as small as any"
	'(("small" :t 640 480) ("middle" :nil 1200 1000) ("wide" :t 1700 1000))
	(map (const wp-of) '(640 1200 1700) '(480 1000 1000)))

;a user with no pictures
(defq images_info '() wp_read (list))
(wp-of 64 32)
(assert-list-eq "none is read, nothing is seen through it, and each is given to the GUI to go at the back" (list '() +view_flag_opaque '())
	(list wp_read (logand (. wallpaper :get_flags) +view_flag_opaque) wp_front))
