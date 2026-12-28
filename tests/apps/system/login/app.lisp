(report-header "Login: who signs on, and what is started for them")
(defq main :nil)
(import "usr/env.inc")
(import "gui/lisp.inc")
;nothing is started: what would be is kept, in the place of (open-child)
(defq lo_started (list))
(redefun open-child (path mode) (push lo_started (list path mode)) (mail-mbox))
(import "apps/system/login/app.lisp")

(def username :clear_text "kim")
(assert-eq "the name written" "kim" (get-username))
(def username :clear_text "")
(assert-eq "none written is a guest" "Guest" (get-username))
(assert-true "who has an environment to give to one new" (/= (age "usr/Guest/env.inc") 0))

;a session begun as a user's asks nothing, so nor is there one to wait for
(defq *env_node_user* "Test")
(main)
(defq lo_paths (map (const first) lo_started))
(assert-eq "six services, no two the same" 6 (length (unique (sort (cat lo_paths)))))
(assert-true "each a file there is" (every (# (/= (age %0) 0)) lo_paths))
(assert-list-eq "what is of the desktop and the sound of this node's host, and is on it"
	'("apps/system/wallpaper/app.lisp" "service/audio/app.lisp" "service/clipboard/app.lisp")
	(sort (map (const first) (filter (# (= (second %0) +kn_call_pin)) lo_started))))
