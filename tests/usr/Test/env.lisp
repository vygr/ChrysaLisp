(report-header "The user the tests run as: what its environment has otherwise than the system's")
(import "usr/env.inc")

;loaded for this test, and not in the place of the one there is
(defq *env* :nil *env_props* :nil *env_root* :nil)
(env-load "Test")
(assert-list-eq "whose it is" '("Test" "usr/Test/" "Test> ") (list (get :user *env*) (get :home *env*) (get :terminal_prompt *env*)))
(assert-list-eq "no app opens by itself, and no wallpaper" '(() ()) (list (get :launcher_auto_apps *env*) (get :wallpaper_images *env*)))
(assert-eq "more of a terminal kept than the system does" 1000 (get :terminal_lines *env*))
(assert-true "each font it has is one, a name in this file that is no font is none" (every (# (get %0 *env*))
	'(:font_display :font_title :font_sub_title :font_bold :font_button :font_warning)))
(assert-true "a paper is a colour with no light through it"
	(every (# (= 0xff (logand 0xff (>> (get %0 *env*) 24)))) '(:paper_window :paper_title :paper_slider :paper_toolbar :paper_toolbar2 :ink_hint)))
(assert-list-eq "what it does not say is the system's" '("Etc/GMT" 1) (list (get :clock_timezone *env*) (get :border_window *env*)))
