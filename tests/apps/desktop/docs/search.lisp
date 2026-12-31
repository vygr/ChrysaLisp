(report-header "Docs: finding in the page and in the documents, on views of the test's own, with no window opened")
;search.inc is a part of the app: the window its widgets are of, and what of
;the app it calls, the search of the files and going to a document, here
;ones that keep what they are asked
(import "usr/env.inc")
(import "gui/lisp.inc")
(import "lib/text/searching.inc")
(import "apps/desktop/docs/widgets.inc")
(defq +doc_root "docs" +doc_types ''(".md") ds_asked (list) ds_gives (list) ds_shown (list))
(redefun files-search (pattern whole_words regexp ignore_case files opts)
	(push ds_asked (list pattern whole_words regexp ignore_case))
	ds_gives)
(defun show-file (file) (push ds_shown file))
(import "apps/desktop/docs/search.inc")

;a page of four texts
(defq *whole_words* :nil *regexp* :nil *ignore_case* :nil *last_key* "" *last_files* (list) *current_file* "docs/b.md"
	*last_widget* :nil *search_widgets* (list))
(. *page_scroll* :add_child (defq ds_page (Flow)))
(each (lambda (text)
		(def (defq view (Text)) :text text)
		(. ds_page :add_child view)
		(push *search_widgets* view))
	'("the cat" "a dog" "other cat" "The end"))
(defun ds-find (text) (. *find_text* :set_text text))
(defun ds-found (action)
	; (ds-found action) -> text | :nil
	;the text the find is on after an action
	(action)
	(if *last_widget* (get :text *last_widget*)))
(defun ds-lit ()
	; (ds-lit) -> (text ...)
	;those shown as found
	(map (# (get :text %0)) (filter (# (nql (get :paper %0) 0)) *search_widgets*)))

;up and down the page, round from the last to the first
(ds-find "the")
(assert-list-eq "down goes from the first to the last, and round, and up the other way" '("the cat" "other cat" "the cat" "other cat" "the cat")
	(map (const ds-found) (list action-find-down action-find-down action-find-down action-find-up action-find-up)))
(assert-list-eq "only the one it is on is lit" '("the cat") (ds-lit))

;the three buttons
(assert-list-eq "any case: it stays where it was, and the last is found too, whole words: still there, and other is not a the" '("the cat" "The end" "The end" "the cat" "The end")
	(map (const ds-found) (list action-ignore-case action-find-up action-whole-words action-find-down action-find-down)))
(assert-eq "off, so is one off again" :nil (progn (action-whole-words) (action-ignore-case) (or *whole_words* *ignore_case*)))
(ds-find "^a|end$")
(assert-list-eq "as plain text there is none, so none is lit, as a regexp there are two, one then the other" '(:nil () "a dog" "The end")
	(list (ds-found action-find-down) (ds-lit) (ds-found action-regexp) (ds-found action-find-down)))
(ds-find "")
(assert-list-eq "of nothing, after one was found or none was, nothing is, by the button that asks and by the next, and nothing is lit" '(:nil :nil :nil ())
	(push (map (const ds-found) (list action-find-down action-find-down action-regexp)) (ds-lit)))
(action-regexp)

;the documents: asked the once of each thing looked for
(defq ds_gives '("docs/a.md" "docs/b.md" "docs/c.md") ds_asked (list))
(ds-find "cat")
(action-next-doc)
(defq ds_first (cat ds_shown))
(action-next-doc)
(action-prev-doc)
(action-prev-doc)
(assert-list-eq "the documents are searched for it, by the buttons as they are, and no more for the same" '(("cat" :nil :t :nil)) ds_asked)
(assert-list-eq "the next after the one shown, round to the first, and back the way it came" '(("docs/c.md") ("docs/c.md" "docs/a.md" "docs/c.md" "docs/b.md")) (list ds_first ds_shown))
(setq *current_file* "docs/z.md" ds_shown (list))
(action-prev-doc)
(defq ds_one ds_shown)
(setq ds_gives (list) ds_shown (list))
(ds-find "zebra")
(action-next-doc)
(assert-list-eq "from one it is not in, the first, and found in none, it goes nowhere" '(("docs/a.md") ()) (list ds_one ds_shown))
