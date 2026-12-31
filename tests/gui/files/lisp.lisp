(report-header "Files: every folder of it shut, and opened")

(import "usr/env.inc")
(import "gui/lisp.inc")

(ui-window fl_window ()
	(ui-element fl_files (Files "a title" 0)))
(each (# (. fl_files :add_route %0)) '("a/b/one" "a/two" "c/three"))
(defq fl-toggles (# (filter (lambda (view) (and (Node? view) (find (get :text view) (list +files_open +files_shut))))
		(. (get :file_tree fl_files) :flatten)))
	fl-hidden (# (length (filter (lambda (view) (bits? (. view :get_flags) +view_flag_hidden))
		(. (get :file_tree fl_files) :flatten)))))
(defun fl-open () (length (filter (# (eql (get :text %0) +files_open)) (fl-toggles))))
(assert-eq "a folder each of its toggles, open" 3 (fl-open))
(. fl_files :collapse)
(assert-list-eq "shut, what is in one is hidden, and each toggle still in sight says shut" '(:t 2)
	(list (> (fl-hidden) 0) (length (filter (# (eql (get :text %0) +files_shut)) (fl-toggles)))))
(. fl_files :expand)
(assert-list-eq "opened, nothing is, nor any toggle of one shut" '(0 3) (list (fl-hidden) (fl-open)))

;the Docs app follows a link only to a document of its tree, and asks the
;tree, so whatever the tree was filled from is the limit. A tree as the
;app fills its own
(defun fl-found (files)
	; (fl-found files) -> (:t | :nil ...)
	(map (# (if (. fl_docs :find_node %0) :t)) files))
(ui-window fl_window2 ()
	(ui-files fl_docs "Project" 0 :nil))
(. fl_docs :populate "docs" '(".md"))
(assert-list-eq "a document under the root is in the tree, not one above it, nor one not there, nor a file that is no document" '(:t :nil :nil :nil)
	(fl-found '("docs/gui/event_dispatch.md" "README.md" "docs/gui/no_such.md" "docs/history/press/1991-12_byte.pdf")))
(. fl_docs :empty)
(. fl_docs :populate "docs/gui" '(".md"))
(assert-list-eq "with another root, what is under it is in, and what was in is out" '(:t :nil) (fl-found '("docs/gui/event_dispatch.md" "docs/ai_digest/summary.md")))
