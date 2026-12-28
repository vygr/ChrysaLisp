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

;its fonts are of the user's, the bold and italic named from the plain
(assert-list-eq "each font it asks for is there" '()
	(filter (# (= (age %0) 0)) (list +doc_font +doc_font_bold +doc_font_italic +doc_font_bold_italic +terminal_font +symbol_font)))

;the environment its lisp blocks run in and the app's hold each other: it is
;let go of, or this task never ends
(defq da_env (env))
(while da_env (undef da_env '*handler_env*) (setq da_env (penv da_env)))
