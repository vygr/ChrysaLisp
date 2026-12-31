(report-header "GUI: the properties of a ui form, the user's variants, a view found, and a tree of them saved")
;nothing before it, so what it needs and does not import is an error here
(import "gui/lisp.inc")
(import "usr/env.inc")
(import "lib/collections/tree.inc")

;a property said twice is the last, one said :erase is taken away
(defun ul-merged (&rest props) (first (ui-merge-props props)))
(assert-list-eq "what is said last is it, where it was first, erased is not in it, and is said to be, said again after that, it is, and of none, none"
	'((:a 3 :b 2) ((:b 2) (:a)) (:a 4) (() ()))
	(list (ul-merged :a 1 :b 2 :a 3) (map (const cat) (ui-merge-props '(:a 1 :b 2 :a :erase))) (ul-merged :a 1 :a :erase :a 4) (ui-merge-props :nil)))
(assert-list-eq "a variant is the user's, and which it was is kept"
	'(:text "t" :paper (get :paper_toolbar *env*) :variants (list :paper :paper_toolbar (get :paper_toolbar *env*)))
	(ul-merged :text "t" :paper :paper_toolbar))
(assert-list-eq "a role's may be another's of the same property, but not of another property, that is only its value" '((:border_button (get :border_title *env*)) (:paper :ink_window))
	(list (slice (ul-merged :border_button :border_title) 0 2) (ul-merged :paper :ink_window)))
(assert-list-eq "what a bar's buttons show, by name, by code and as text" (list (num-to-utf8 +sym_undo) (num-to-utf8 0xe95f) "ok" :nil)
	(ui-symbols '(+sym_undo 0xe95f "ok" :nil)))

;what a view is given from the user
(assert-true "the user's properties are the looks of views, and all of them"
	(and (every (# (some (lambda (plain) (starts-with plain (str (first %0)))) '(":font" ":paper" ":ink" ":border" ":shadow"))) (env-props))
		(every (# (some (lambda ((key &ignore)) (eql key %0)) (env-props))) '(:paper_window :ink_window :font_window :border_button :shadow_window))))
(assert-list-eq "and are on the root of each window made" (map (# (get %0 *env*)) '(:paper_window :shadow_window))
	(map (# (get %0 (env-root))) '(:paper_window :shadow_window)))

(ui-window ul_window ()
	(ui-title-bar ul_title "A title" (+sym_close "b") 100)
	(ui-stack ul_stack '("one" "two") ()
		(ui-label ul_label (:text "in one"))
		(ui-scroll ul_scroll +scroll_flag_vertical ()
			(ui-flow ul_page (:flow_flags +flow_down)
				(ui-label ul_deep (:text "deep"))
				(ui-label _ (:text "deeper"))))))
(assert-list-eq "a window made is on that root, with its variants found" (list (env-root) (get :paper_window *env*)) (list (penv ul_window) (get :paper ul_window)))
(assert-list-eq "a bar's buttons send events one after another" '("b" 101)
	(progn (defq ul_button (ui-find ul_window :text "b"))
		(list (get :text ul_button) (first (get :targets ul_button)))))

;the first of a tree, by what it is or a property
(assert-list-eq "found by its type, with its colon, or one it is made on, itself first" (list ul_title ul_title ul_window)
	(map (# (ui-find ul_window :type %0)) '("Title" ":Title" :View)))
(assert-list-eq "by a property, however deep, one that is a number, as it prints, and one there is not" (list ul_deep ul_page :nil)
	(list (ui-find ul_window :text "deep") (ui-find ul_window :flow_flags +flow_down) (ui-find ul_window :text "dee")))

(ui-tool-tips ul_stack '("the first" "the second"))
(assert-list-eq "a stack's tips are its tabs'" '("the first" "the second") (map (# (get :tip_text %0)) (. (. ul_stack :get_radio_bar) :children)))
(def (defq *window* ul_window) :zoom 1.5)
(assert-eq "a size by the zoom of the window" 30 (page-scale 20))

;a tree of views, saved and read again
(defun ul-saved (view &optional depth keys)
	; (ul-saved view [depth keys]) -> tree
	(ui-save (defq out (memory-stream)) view depth keys)
	(stream-seek out 0 +from_start)
	(tree-load out))
(defun ul-props (tree &rest keys) (map (# (. tree :find %0)) keys))
(. ul_deep :set_bounds 3 4 50 20)
(def ul_deep :words '(plain "a str" 7) :odd (sym "(x"))
(defq ul_tree (ul-saved ul_deep))
(assert-list-eq "its type, its place, and what it is, a symbol that is no keyword its text" '(:Label (3 4 50 20) "deep" ("plain" "a str" 7) "(x") (ul-props ul_tree :type :bounds :text :words :odd))
(def ul_deep :font (get :font_small *env*))
(assert-list-eq "a font is its name and size" '(("fonts/OpenSans-Regular.ctf" 12)) (ul-props (ul-saved ul_deep) :font))
(assert-list-eq "only the keys asked for" '(:nil 7 "deep") (progn (def ul_deep :n 7) (ul-props (ul-saved ul_deep :nil '(:n :text)) :words :n :text)))
(defun ul-texts (tree)
	; (ul-texts tree) -> (text ...)
	(defq out (list) todo (list tree))
	(while (defq at (pop todo))
		(if (defq text (. at :find :text)) (push out text))
		(if (defq in (. at :find :children)) (setq todo (cat todo (reverse in)))))
	out)
(assert-list-eq "none deep, how many there are" '(2 :nil) (ul-props (ul-saved ul_page 0) :children_count :children))
(assert-list-eq "a page in a scroll is not opened, but where it is the one saved" '(() ("deep" "deeper"))
	(list (filter (# (starts-with "deep" %0)) (ul-texts (ul-saved ul_window))) (ul-texts (ul-saved ul_page))))
