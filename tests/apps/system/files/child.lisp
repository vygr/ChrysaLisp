(report-header "The file picker: a path taken apart and put together, what a folder lists, and its places")
(defq main :nil)
;what it keeps is in the user's folder, by where that is as it is loaded:
;for this test a folder of its own
(import "usr/env.inc")
(defq fi_root (cat "tests/scratch/files_child_" (str (pii-pid))) fi_home (get :home *env*))
(def *env* :home (cat fi_root "/home/"))
(import "apps/system/files/child.lisp")

(test-cases
	(folder-of "././apps//") "apps"
	(folder-of "./") "."
	(folder-of "") "."
	(folder-of "/") "/"
	(folder-of "store:") "store:"
	(folder-of "store://kim/") "store://kim/"
	(folder-above ".") "."
	(folder-above "/") "/"
	(folder-above "apps") "."
	(folder-above "/tmp") "/"
	(folder-above "store:") "store:"
	(folder-above "store:docs") "store:"
	(folder-above "store://kim/") "store://kim/"
	(folder-above "store://kim/docs") "store://kim/"
	(folder-said ".") "./"
	(folder-said "/") "/"
	(folder-said "apps") "apps/"
	(folder-said "store:") "store:"
	(name-last "a.txt") "a.txt"
	(name-last "/a.txt") "a.txt"
	(name-last "store://kim/docs/a.txt") "a.txt")

;in a folder and up out of it is that folder, and the name the name
(defun fi-back (folder)
	(defq full (path-in folder "x.txt"))
	(list (folder-above full) (name-last full)))
(assert-list-eq "in the tree, the host, the store and another's, and up again" '(("." "x.txt") ("/" "x.txt") ("store:" "x.txt") ("store://kim/" "x.txt"))
	(map (const fi-back) '("." "/" "store:" "store://kim/")))

;a place by its own name, and by the folder above it too where two have it
(defq fi_all '("docs/data" "media/data" "docs/gui"))
(test-cases
	(place-name "docs/gui" fi_all) "gui/"
	(place-name "docs/data" fi_all) "docs/data/"
	(place-name "a/b/data" (cat fi_all '("a/b/data"))) "b/data/"
	(place-name "/" fi_all) "/")

;what a folder lists: folders first, each in order, not what is hidden, and
;of kinds or a filter only a folder that has something of them in it
(defq *save* :nil *names* :nil *given* (list) *exts* (list) *app* :nil *app_places* (list "") *pattern* ""
	*folder* "." *items* (list) *replace* :t *place_list* (list))
(each (# (save "some text" (cat fi_root %0)))
	'("/b.txt" "/a.md" "/.hidden" "/none/x.txt" "/deep/er/c.md" "/built/obj/d.md"))
(defun fi-lists (exts pattern)
	(setq *exts* exts *pattern* pattern)
	(go-to fi_root)
	*items*)
(assert-list-eq "all of it, a row and its line each, its path said, and one that was to be replaced is asked again"
	(list '("built/" "deep/" "none/" "a.md" "b.txt") 10 (cat fi_root "/") :nil)
	(list (fi-lists '() "") (length (. *list* :children)) (. *path* :get_text) *replace*))
(assert-list-eq "of a kind, not what is built, a filter of the names, and of what is in the folders, and of a kind and a filter, both"
	'(("deep/" "a.md") ("deep/") ("none/" "b.txt")) (map (const fi-lists) '((".md") () (".txt")) '("" "^c" "[bx]")))
(assert-list-eq "none, and it says so" '(() "Nothing here") (list (fi-lists '(".zzz") "") (get :text (first (. *list* :children)))))

;the places down the side: the tree and the user's folder, those the app
;gave that are there, and where it last was, each the once
(defq *given* (list fi_root "no/such/folder" ".") *app_places* (list (cat fi_root "/a.md") (cat fi_root "/deep") fi_root "docs"))
(places-show)
(assert-list-eq "the places, and what they are called"
	(list (list "." (folder-of (get :home *env*)) fi_root (cat fi_root "/deep") "docs") (list "The tree" "Your folder" (cat (last (split fi_root "/")) "/") "deep/" "docs/"))
	(list *place_list* (map (# (get :text %0)) (. *places* :children))))

;what a file is, shown: text as its words, one no previewer has by its length
(preview-show (cat fi_root "/a.md"))
(defq fi_shown (length (. *preview* :children)))
(save "12\x005" (cat fi_root "/e.zzz"))
(preview-show (cat fi_root "/e.zzz"))
(assert-list-eq "one thing shown, and how long it is, if it can not be" '(1 ("4 bytes")) (list fi_shown (map (# (get :text %0)) (. *preview* :children))))
(preview-show (cat fi_root "/nothing"))
(assert-list-eq "nothing of one not there" '() (. *preview* :children))

;where an app was: the file last taken, and its folder first of those of
;before, each the once
(defun fi-kept (path)
	(places-keep "fi_app" path)
	(places-of "fi_app"))
(defq fi_first (places-of "fi_app"))
(each (const fi-kept) '("docs/a.md" "docs/gui/b.md" "docs/c.md" "d.md"))
(assert-list-eq "none kept, then the file last taken, its folder first, and those of before, of the tree, its top, the host and a store, each the once"
	'(("") ("/tmp/e.md" "/tmp" "." "docs" "docs/gui") ("store:a/f.md" "store:a" "/tmp" "." "docs" "docs/gui"))
	(list fi_first (fi-kept "/tmp/e.md") (fi-kept "store:a/f.md")))
(assert-list-eq "another app has its own" '("") (places-of "fi_other"))
(defq fi_places (load (file-places-file)))
(places-keep :nil "docs/z.md")
(assert-eq "of no app none is kept" fi_places (load (file-places-file)))
(def *env* :home fi_home)
(pii-remove fi_root)
