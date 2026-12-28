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
(assert-list-eq "down goes from the first to the last, and round" '("the cat" "other cat" "the cat")
	(map (# (ds-found %0)) (list action-find-down action-find-down action-find-down)))
(assert-list-eq "up goes the other way" '("other cat" "the cat")
	(map (# (ds-found %0)) (list action-find-up action-find-up)))
(assert-list-eq "only the one it is on is lit" '("the cat") (ds-lit))

;the three buttons
(assert-eq "any case: it stays where it was" "the cat" (ds-found action-ignore-case))
(assert-eq "and the last is found too" "The end" (ds-found action-find-up))
(assert-eq "whole words: still there" "The end" (ds-found action-whole-words))
(assert-list-eq "other is not a the" '("the cat" "The end") (map (# (ds-found %0)) (list action-find-down action-find-down)))
(assert-eq "and off, so is one off again" :nil (progn (action-whole-words) (action-ignore-case) (or *whole_words* *ignore_case*)))
(ds-find "^a|end$")
(assert-eq "as plain text there is none" :nil (ds-found action-find-down))
(assert-list-eq "so none is lit" '() (ds-lit))
(assert-eq "as a regexp there are two, the first" "a dog" (ds-found action-regexp))
(assert-eq "and the second" "The end" (ds-found action-find-down))
(ds-find "")
(assert-list-eq "of nothing, after one was found or none was, nothing is, by the button that asks and by the next" '(:nil :nil :nil)
	(map (# (ds-found %0)) (list action-find-down action-find-down action-regexp)))
(assert-list-eq "and nothing is lit" '() (ds-lit))
(action-regexp)

;the documents: asked the once of each thing looked for
(defq ds_gives '("docs/a.md" "docs/b.md" "docs/c.md") ds_asked (list))
(ds-find "cat")
(action-next-doc)
(assert-list-eq "the documents are searched for it, by the buttons as they are" '(("cat" :nil :t :nil)) ds_asked)
(assert-list-eq "the next after the one shown" '("docs/c.md") ds_shown)
(action-next-doc)
(action-prev-doc)
(action-prev-doc)
(assert-list-eq "round to the first, and back the way it came" '("docs/c.md" "docs/a.md" "docs/c.md" "docs/b.md") ds_shown)
(assert-eq "and they are searched no more for the same" 1 (length ds_asked))
(setq *current_file* "docs/z.md" ds_shown (list))
(action-prev-doc)
(assert-list-eq "from one it is not in, the first" '("docs/a.md") ds_shown)
(setq ds_gives (list) ds_shown (list))
(ds-find "zebra")
(action-next-doc)
(assert-list-eq "found in none, it goes nowhere" '() ds_shown)
