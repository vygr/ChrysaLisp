;what is put on a page by a handler, ./handlers/, of Docs and of any app that shows things as it does. The app has
;handlers, an Emap of those that are loaded, *mem_stream*, :nil, and syntax, a Syntax, as they find them there

(import "gui/lisp.inc")
(import "service/lock/app.inc")

;module
(env-push)

(defun handler-func (state)
	; (handler-func state) -> handler
	;what takes the lines of a block of a kind, loaded the first time: (handler state page line) -> state
	(unless (defq handler (. handlers :find state))
		(defq module (cat "apps/desktop/docs/handlers/" (rest state) ".inc"))
		(with-read-lock module
			(repl (file-stream module) module))
		(. handlers :insert state handler))
	handler)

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
(export-symbols '(page-add handler-func))
(env-pop)
