(report-header "Docs: a document made a page, by the handler of each kind of block, with no window opened")
;the program's own functions: a task runs one main, the suite's here, so
;first there is none to be taken for one of the same name
(defq main :nil)
(import "apps/desktop/docs/app.lisp")

;what the app's main has of its own, and a document of the test's: text,
;code to be read, a table of plain text, code that is run, and text again
(defq handlers (Emap) syntax (Syntax) scroll_pos (Fmap) *config* :nil *last_widget* :nil *search_widgets* (list)
	*mem_stream* :nil da_file (cat "tests/scratch/docs_app_" (str (pii-pid)) ".md"))
(save {# The First Heading

Some words of it.

```vdu
(defq a 1)
```
```code
one	two
```
```lisp
(+ 40 2)
```
## The Last

The end of it.
} da_file)

(defq da_kinds (list))
(each (lambda (file)
		(push da_kinds (slice file (rfind "/" file) -5)))
	(sort (files-all "apps/desktop/docs/handlers" '(".inc"))))
(assert-true "a kind of block has a handler, each a function read the once"
	(every (lambda (kind)
			(defq state (sym (cat ":" kind)) handler (handler-func state))
			(and (lambda-func? handler) (eql handler (handler-func state)))) da_kinds))

(defun da-kinds (file)
	; (da-kinds file) -> (kind ...)
	;the page of a document, what each thing on it is, from the top
	(populate-page file)
	;its margin, the page and its margin
	(defq page (second (. (get :child *page_scroll*) :children)))
	(map (lambda (view) (some (lambda ((is? kind)) (if (is? view) kind))
			(list (list Md? 'md) (list Text? 'text) (list Vdu? 'vdu) (list Backdrop? 'framed) (list Scroll? 'wide))))
		(. page :children)))
(assert-list-eq "a page is its text, code in a frame, a table with none, and a lisp block's code and what it gives"
	'(md framed text vdu text framed text framed text md) (da-kinds da_file))
(assert-eq "all of its text is there to find in" :t
	(every (lambda (word) (some (# (if (found? (get :text %0) word) :t)) *search_widgets*)) '("Heading" "words" "Last" "end")))
(assert-eq "a heading is a place in it" 1 (length (filter (# (and (Md? %0) (. %0 :find_anchor "the-last"))) (. (get :child *page_scroll*) :flatten))))
(save (cat "```vdu\n" (pad "(defq wide 1)" 200) "1\n```\n") da_file)
(assert-list-eq "code wider than a page is in a scroll of its own" '(wide text) (da-kinds da_file))
(save "" da_file)
(assert-list-eq "a document with nothing in it is an empty page" '() (da-kinds da_file))
(pii-remove da_file)

;a block that goes wrong is gone over to its end, and only it
(assert-list-eq "after a line that failed: the text goes on, a block is skipped, its end ends it"
	'(:text :skip :skip :text) (map (const state-failed) '(:text :text :vdu :vdu) '("words" "```vdu" "code" "```")))
(assert-list-eq "what is skipped is all up to the end of the block" '(:skip :text)
	(map (# ((handler-func :skip) :skip :nil %0)) '("# not a heading" "```")))

;an app shown in a page has no events, and the libraries it loads count
(enums +event +event_size
	(enum da_one da_two))
(enums +da_set 3
	(enum one two))
(assert-list-eq "the events of an app in a page are 0, any other set is as it is written" '(0 0 3 4 5)
	(list +event_da_one +event_da_two +da_set_one +da_set_two +da_set_size))

;every app the documents show, a line of a widget block each, loads in a
;page as the app reads it
;stands on the files of docs .md
;stands on the files of apps widgets.inc
(defq select (task-mboxes +select_size) da_shown (list))
(each (lambda (file)
		(defq da_in :nil)
		(lines! (# (if da_in (push da_shown %0)) (setq da_in (starts-with "```widget" %0)) :nil) (file-stream file)))
	(files-all "docs" '(".md")))
(defun da-page (width)
	; (da-page width) -> page
	;an empty page, on the user's root as one being made is
	(def (defq page (Flow)) :min_width width :flow_flags +flow_down_fill)
	(. (env-root) :add_back page)
	page)
(assert-true "the documents show some apps" (nempty? da_shown))
(assert-list-eq "apps of the documents that are not one thing in a page" '()
	(filter (lambda (line)
			(test-note line)
			(defq da_page (da-page 4096) da_state ((handler-func :widget) :widget da_page line))
			(nand (eql da_state :widget) (= (length (. da_page :children)) 1)))
		(usort da_shown)))

;what is as wide as a page is put on it as it is, wider and it is in a
;scroll that is no wider than the page
(defun da-put (page)
	; (da-put page) -> ((scroll width) ...)
	;each thing on a page, is it in a scroll, and how wide it is
	(map (# (list (if (Scroll? %0) :t) (first (. %0 :pref_size)))) (. page :children)))
(assert-list-eq "what is wider than the page is in a scroll as wide as the page" '((:nil 99) (:nil 100) (:t 100))
	(progn (defq da_page (da-page 100))
		(each (lambda (width)
				(def (defq da_view (Backdrop)) :min_width width :min_height 10 :paper +argb_black)
				(page-add da_page da_view)) '(99 100 101))
		(da-put da_page)))
(assert-list-eq "so is an app of the documents' too wide for one" '((:t 100))
	(progn (defq da_page (da-page 100))
		((handler-func :widget) :widget da_page (first da_shown))
		(da-put da_page)))
;measured with the padding it is shown with: a pixel less and it is in a scroll
(defq da_page (da-page 4096))
((handler-func :widget) :widget da_page (first da_shown))
(defq da_wide (second (first (da-put da_page))))
(assert-list-eq "an app is measured as it is shown" '(:t :nil)
	(map (lambda (width)
			((handler-func :widget) :widget (defq da_page (da-page width)) (first da_shown))
			(first (first (da-put da_page)))) (list (dec da_wide) da_wide)))

;its fonts are of the user's, the bold and italic named from the plain
(assert-list-eq "each font it asks for is there" '()
	(filter (# (= (age %0) 0)) (list +doc_font +doc_font_bold +doc_font_italic +doc_font_bold_italic +terminal_font +symbol_font)))

;the environment its lisp blocks run in and the app's hold each other: it is
;let go of, or this task never ends
(defq da_env (env))
(while da_env (undef da_env '*handler_env*) (setq da_env (penv da_env)))
