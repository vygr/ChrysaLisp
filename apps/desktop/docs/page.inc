;what is put on a page by a handler, ./handlers/, of Docs and of any app that shows things as it does

(import "gui/lisp.inc")

;module
(env-push)

(defun page-add (page view)
	; (page-add page view) -> page
	;put on the page, and if it is wider, in a scroll as wide as the page. It
	;is on it as it is measured, as what it does not set it finds there
	(. page :add_child view)
	(defq width (get :min_width page))
	(when (> (first (. view :pref_size)) width)
		(def (defq scroll (Scroll +scroll_flag_horizontal)) :min_width width :fit_height 100)
		(. page :add_child scroll)
		(. scroll :add_child view))
	page)

;module
(export-symbols '(page-add))
(env-pop)
