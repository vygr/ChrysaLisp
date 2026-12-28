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
	images_info '((640 480 24) (1280 1024 32) (1920 1080 24)))
(def *env* :wallpaper_images '("small" "middle" "wide") :wallpaper_paper 0xff123456)
(defun wp-of (w h)
	; (wp-of w h) -> (file opaque width height)
	;the picture a screen of that size gets, and the view of it
	(. screen :set_bounds 0 0 w h)
	(refresh-wallpaper)
	(bind '(view cmd) (last wp_given))
	(assert-eq "given to the GUI, to go at the back" +gui_rpc_type_add_back cmd)
	(cat (list (last wp_read) (if (bits? (. view :get_flags) +view_flag_opaque) :t :nil)) (slice (. view :get_bounds) 2 4)))
(test-cases
	(str (wp-of 640 480)) (str '("small" :t 640 480))
	(str (wp-of 1200 1000)) (str '("middle" :nil 1200 1000))
	(str (wp-of 1700 1000)) (str '("wide" :t 1700 1000))
	(str (wp-of 100 100)) (str '("small" :t 100 100)))

;a user with no pictures
(defq images_info '() wp_read (list))
(wp-of 64 32)
(assert-list-eq "none is read" '() wp_read)
(assert-true "and nothing is seen through it" (bits? (. wallpaper :get_flags) +view_flag_opaque))
