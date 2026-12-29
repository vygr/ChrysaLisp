(report-header "Launcher: which category an app is in")
(defq main :nil)
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "apps/system/launcher/app.lisp")

(defq name_to_path_map (Fmap 11))
(defun lc-apps (cat_name)
	; (lc-apps cat_name) -> (app ...)
	;what the layout has in a category
	(if (defq cat_data (. (. *config* :find :categories) :find cat_name)) (. cat_data :find :apps) (list)))
(defun lc-put (cat_name fn)
	; (lc-put cat_name fn)
	;the apps of a category made another list
	(. (. (. *config* :find :categories) :find cat_name) :update :apps fn))

;the layout there is with none kept
(setq *config* (config-default))
(defq lc_asked (map (const lc-apps) '(System Desktop Tools Media Games Demos Science)))
(scan-apps)
(assert-list-eq "every app the default names is on the disk, and none is moved"
	lc_asked (map (const lc-apps) '(System Desktop Tools Media Games Demos Science)))
(assert-true "an app is found by its name" (eql (. name_to_path_map :find "voxel") "demos/voxel"))

;one kept from before the default had a place for an app, or two
(setq *config* (config-default))
(lc-put 'Demos (# (filter (# (nql %0 "voxel")) %0)))
(lc-put 'Tools (# (push (filter (# (nql %0 "edit")) %0) "worlds" "no_such_app")))
(lc-put 'Demos (# (filter (# (nql %0 "worlds")) %0)))
(. (. *config* :find :categories) :insert 'Generic (scatter (Emap) :collapsed :nil :apps (list "voxel" "template")))
(scan-apps)
(assert-true "one put with the others goes where the default has it" (find "voxel" (lc-apps 'Demos)))
(assert-true "and is not left there" (not (find "voxel" (lc-apps 'Generic))))
(assert-true "one that has no other place stays" (find "template" (lc-apps 'Generic)))
(assert-true "one the user moved stays where it was put" (and (find "worlds" (lc-apps 'Tools)) (not (find "worlds" (lc-apps 'Demos)))))
(assert-true "one the layout has nowhere goes where the default has it" (find "edit" (lc-apps 'Tools)))
(assert-true "one not on the disk goes" (not (find "no_such_app" (lc-apps 'Tools))))
(assert-true "none is there twice" (= (length (filter (# (eql %0 "voxel")) (lc-apps 'Demos))) 1))
