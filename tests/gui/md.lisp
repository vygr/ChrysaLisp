(report-header "Md: a table keeps to the page, a long path is cut to fit its cell, and a table too wide is scrolled")

(import "usr/env.inc")
(import "gui/lisp.inc")

(defun md-make (lines)
	;a page of that markdown, 640 wide, and how wide it then wants to be
	(def (defq md (Md)) :page_width 640)
	(. md :populate_lines lines)
	(list md (first (. md :pref_size))))

(defun md-texts (view)
	;the text of every Text of a view, in order, those of no text left out
	(filter (const nempty?) (map (# (if (def? :text %0) (str (get :text %0)) ""))
			(filter (const Text?) (. view :flatten)))))

;the table of docs/history/press/README.md is where this was seen, a
;file with a long name made the Docs app page many times its width
(defq md_path "docs/history/press/1990-04_personal_computer_world.pdf"
	md_lines (list
		"| Date | Publication | Article | Author | File |"
		"|------|-------------|---------|--------|------|"
		(cat "| Apr 1990 | Personal Computer World | Newsprint | not credited | " md_path " |")
		"| Jan 1991 | Parallelogram | Tao Systems advertisement | | [pdf](a.pdf) |"))
(bind '(md_md md_w) (md-make md_lines))
(defq md_all (md-texts md_md) md_joined (apply (const cat) (map (const trim) md_all)))
(assert-list-eq "a long path in a cell, the table is no wider than the page, the path is all there, in more than one part, cut after a _ - . or /" '(:t :t :t :t)
	(map (# (if %0 :t)) (list (<= md_w 660) (nempty? (substr md_joined md_path)) (notany (# (nempty? (substr %0 md_path))) md_all)
		(some (# (find (last (trim %0)) "_-./")) md_all))))

;a cell with nothing in it is a cell
(defq md_rows (filter (const Grid?) (. md_md :flatten)) md_last (. (last md_rows) :children))
(assert-list-eq "a row has its five cells, the empty one is empty, and what follows it stays in its own column" '(5 () ("[pdf](a.pdf) "))
	(list (length md_last) (md-texts (elem-get md_last 3)) (md-texts (last md_last))))

;a word with nowhere to cut it is cut where it must be
(bind '(md_md md_w) (md-make (list "| a | b | c | d |" "|---|---|---|---|" (cat "| " (pad "" 90 "W") " | b | c | d |"))))
(assert-true "a long word with no place to cut is still kept to the page" (<= md_w 660))

;text that is not a table is as it was
(bind '(md_md md_w) (md-make (list "some words of a paragraph, lib/text/format.inc and all")))
(assert-list-eq "a paragraph is its words" '("some " "words " "of " "a " "paragraph, " "lib/text/format.inc " "and " "all ")
	(md-texts md_md))

;so many columns that they can not all be on the page: a scroll
(defq md_cols (map! (# (cat "col" (str (!)))) '() 0 16))
(bind '(md_md md_w) (md-make (list (cat "| " (join md_cols " | ") " |")
			(cat "|" (join (map (lambda (&ignore) "---") md_cols) "|") "|") (cat "| " (join md_cols " | ") " |"))))
(assert-true "a table of 16 columns is put in a scroll, and the page is no wider for it" (and (some (const Scroll?) (. md_md :flatten)) (<= md_w 660)))
(bind '(md_md md_w) (md-make md_lines))
(assert-eq "one of 5 is not" :nil (some (const Scroll?) (. md_md :flatten)))

;a link is its text, as a Link, which knows where it goes, in an Md that
;was given an event for a Link to send
(defq md_line "see [More power](a/b.md) and ![a pic](x.png), not [this] (that) nor `[code](x)`")
(def (defq md_md (Md)) :page_width 640 :link_event 99)
(. md_md :populate_lines (list md_line))
(defq md_links (filter (const Link?) (. md_md :flatten)))
(assert-list-eq "the text of a link is what is shown, each word of it, and each word knows where the link goes" '(("More " "a/b.md") ("power " "a/b.md") ("a " "x.png") ("pic" "x.png"))
	(map (# (list (str (get :text %0)) (get :link %0))) md_links))
(assert-list-eq "what is round a link is as it was, and a comma after one sits against it"
	'("see " "More " "power " "and " "a " "pic" ", ")
	(slice (md-texts md_md) 0 7))
(assert-true "what is not a link, and what is quoted as code, is left"
	(and (find "[this] " (md-texts md_md)) (find "[code](x) " (md-texts md_md))))
(assert-true "each Link is connected to the event" (every (# (eql (get :targets %0) (nums 99))) md_links))
(def (defq md_md (Md)) :page_width 640 :link_event 99)
(. md_md :populate_lines (list "# A title with [a link](t.md)"))
(assert-list-eq "a link in a heading is one too" '("t.md" "t.md")
	(map (# (get :link %0)) (filter (const Link?) (. md_md :flatten))))

;the documents name each other in code quotes, and the name is the link
(def (defq md_md (Md)) :page_width 640 :link_event 99)
(. md_md :populate_lines (list "As stated in its own documentation ([`lisp.md`](../lisp/lisp.md)), and **in bold ([`a b.md`](c.md))**."))
(defq md_links (filter (const Link?) (. md_md :flatten)))
(assert-list-eq "a link whose text is quoted as code is a link, to where it says, and of the colour of a link, not of code"
	(list (list "lisp.md" "../lisp/lisp.md" (get :ink_link *env*)) (list "a" "c.md" (get :ink_link *env*)) (list "b.md" "c.md" (get :ink_link *env*)))
	(map (# (list (trim (str (get :text %0))) (get :link %0) (get :ink %0))) md_links))
(assert-list-eq "a bracket a link is written against sits against it, both sides"
	'("documentation " "(" "lisp.md" "), ") (slice (md-texts md_md) 5 9))

;an Md that was given none, the News app's say, has nothing to follow a
;link with, and shows it as it is written, where it goes can be read
(bind '(md_md md_w) (md-make (list md_line)))
(assert-true "with no event there are no Links, and a link is as it is written" (and (notany (const Link?) (. md_md :flatten)) (find "power](a/b.md) " (md-texts md_md))))

;where a link of a document goes
(assert-list-eq "one in a folder up and across, a . is no move, a place in a file is not part of its name, from the root, and more folders up than there are stops at the root"
	'("docs/gui/b.md" "docs/lisp/x/b.md" "docs/lisp/b.md" "docs/b.md" "b.md")
	(map (const md-link-file) '("docs/lisp/a.md" "docs/lisp/a.md" "docs/lisp/a.md" "docs/lisp/a.md" "docs/a.md")
		'("../gui/b.md" "./x/b.md" "b.md#here" "/docs/b.md" "../../../b.md")))

(ui-window md_window ()
	(ui-files md_files "Project" 0 :nil))

;docs/test.md is the page a person tries the text handler on, and its last
;section is links of every kind. Here it is drawn, as the Docs app does,
;and each link asked of the tree, so the page and the code are kept in step
(defq md_page (list))
(lines! (lambda (line) (push md_page line) :nil) (file-stream "docs/test.md"))
(def (defq md_md (Md)) :page_width 640 :link_event 99)
(. md_md :populate_lines md_page)
(defq md_links (filter (const Link?) (. md_md :flatten))
	md_targets (reduce (# (if (find (get :link %1) %0) %0 (push %0 (get :link %1)))) md_links (list))
	md_places (filter (# (starts-with "#" %0)) md_targets)
	md_targets (filter (# (not (starts-with "#" %0))) md_targets))
(. md_files :populate "docs" '(".md"))
(defq md_go (filter (# (and (not (find ":" %0)) (ends-with ".md" (defq f (md-link-file "docs/test.md" %0)))
				(. md_files :find_node f))) md_targets))
(assert-list-eq "the links not followed are the web, a pdf, a picture, out of the root, and one not there"
	'("https://github.com/vygr/ChrysaLisp" "history/press/1991-12_byte.pdf" "../screen_shot_5.png" "../README.md" "no_such_document.md")
	(filter (# (not (find %0 md_go))) md_targets))

;a place, what is after the # of a link, is a heading by its name
(assert-list-eq "the name of a heading, of one with a link in it, and of one with code and marks in it" '("heading-level-1-34pt" "a-heading-with-a-link-in-it" "the-each-function--friends")
	(map (const md-anchor) '("Heading Level 1 (34pt)" "A heading with [a link](gui/comms.md) in it" "The `(each)` function & friends!")))
(assert-list-eq "a page's links to a place in itself, two are headings of it, one is not" '(:t :t :nil)
	(map (# (if (. md_md :find_anchor (rest %0)) :t :nil)) md_places))
(defq md_top (. md_md :find_anchor "text-handler-master-test-suite") md_tab (. md_md :find_anchor "standard-table-with-inline-styles"))
(bind '(w h) (. md_md :pref_size))
(. md_md :change 0 0 w h)
(assert-true "the first heading is at the top of the page, the table's well down it" (and (= 0 (second (. md_md :get_relative md_top))) (> (second (. md_md :get_relative md_tab)) 1000)))
(assert-eq "an Md that was never drawn has no places" :nil (. (Md) :find_anchor "x"))

;ui-save of a page, which widgets -t Docs sends: the words of an Md are
;symbols, :nil, a lone : and (file-stream) among them, and are read back as
;they were written; in a Scroll the page is a subtree, and is not gone into
(bind '(md_md &ignore) (md-make (list "A `(file-stream)` word, a `:nil` and a lone : here.")))
(defq md_out (string-stream (cat "")))
(ui-save md_out md_md)
(assert-true "a page saved is read back" (progn (tree-load (string-stream (str md_out))) :t))
(assert-true "with its words as text" (nempty? (substr (str md_out) "\q(file-stream) \q")))
(def (defq md_scroll (Scroll +scroll_flag_vertical)) :min_width 640 :min_height 100)
(. md_scroll :add_child md_md)
(setq md_out (string-stream (cat "")))
(ui-save md_out md_scroll)
(assert-true "a page in a Scroll is saved without its children"
	(and (nempty? (substr (str md_out) ":children_count")) (empty? (substr (str md_out) "[(file-stream) ]"))))

;a list with no blank line before its items is drawn as a list all the
;same, each item a line of its own and a * its bullet, not one paragraph
;with a * read as italic; a line of text that begins with a number and a
;point is not taken for an item, unless after one or as a first, 0. or 1.
(defun md-rows (lines)
	;the lines an Md draws of these, each the text of its words
	(def (defq md (Md)) :page_width 640)
	(. md :populate_lines lines)
	(map (# (apply (const cat) (md-texts %0))) (filter (const Flow?) (. md :children))))
(defq md_bullet (cat (num-to-utf8 +sym_small) " "))
(assert-list-eq "a packed list is drawn as the same list spaced"
	(md-rows '("Text." "" "*	first" "" "*	second" "	its second line" "" "*	third"))
	(md-rows '("Text." "*	first" "*	second" "	its second line" "*	third")))
(assert-list-eq "each item its line and its bullet"
	(list "Text. " (cat md_bullet "first ") (cat md_bullet "second its second line ") (cat md_bullet "third "))
	(md-rows '("Text." "*	first" "*	second" "	its second line" "*	third")))
(assert-list-eq "a numbered list after text, its items packed"
	'("Text. " "1. one " "2. two " "3. three ")
	(md-rows '("Text." "1. one" "2. two" "3. three")))
(assert-list-eq "a line of text that begins 5. stays in its paragraph"
	'("the prime 2 to the 130 less 5. The sum is a number. ")
	(md-rows '("the prime 2 to the 130 less" "5. The sum is a number.")))

;a line of three - or more is a rule, one or two are text
(defun md-rule? (line)
	;does a page of that line alone say nothing, a rule has no text
	(empty? (md-texts (first (md-make (list line))))))
(assert-list-eq "three or more of - are a rule" '(:nil :nil :t :t :t) (map md-rule? '("-" "--" "---" "----" "----------")))
