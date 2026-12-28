(report-header "The file picker: a path taken apart and put together, what a folder lists, and its places")
(defq main :nil)
;what it keeps is in the user's folder, by where that is as it is loaded:
;for this test a folder of its own
(import "usr/env.inc")
(defq fi_root (cat "tests/scratch/files_child_" (str (pii-pid))) fi_home (get :home *env*))
(def *env* :home (cat fi_root "/home/"))
(import "apps/system/files/child.lisp")

(test-cases
	(folder-of "./apps/system/") "apps/system"
	(folder-of "././apps//") "apps"
	(folder-of "./") "."
	(folder-of "") "."
	(folder-of "/") "/"
	(folder-of "/tmp//") "/tmp"
	(folder-of "store:") "store:"
	(folder-of "store:docs/") "store:docs"
	(folder-of "store://kim/") "store://kim/"
	(folder-above ".") "."
	(folder-above "/") "/"
	(folder-above "apps") "."
	(folder-above "apps/system/files") "apps/system"
	(folder-above "/tmp") "/"
	(folder-above "/tmp/a") "/tmp"
	(folder-above "store:") "store:"
	(folder-above "store:docs") "store:"
	(folder-above "store:docs/a") "store:docs"
	(folder-above "store://kim/") "store://kim/"
	(folder-above "store://kim/docs") "store://kim/"
	(folder-above "store://kim/docs/a") "store://kim/docs"
	(folder-said ".") "./"
	(folder-said "/") "/"
	(folder-said "apps") "apps/"
	(folder-said "store:") "store:"
	(folder-said "store://kim/") "store://kim/"
	(name-last "a.txt") "a.txt"
	(name-last "docs/gui/a.txt") "a.txt"
	(name-last "/a.txt") "a.txt"
	(name-last "store:a.txt") "a.txt"
	(name-last "store://kim/docs/a.txt") "a.txt")

;in a folder and up out of it is that folder, and the name the name
(each (lambda (fi_in)
		(defq fi_full (path-in fi_in "x.txt"))
		(assert-list-eq (cat "in " fi_in " and up") (list fi_in "x.txt") (list (folder-above fi_full) (name-last fi_full))))
	'("." "/" "apps" "apps/system" "/tmp" "store:" "store:docs" "store://kim/" "store://kim/docs"))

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
(assert-list-eq "all of it" '("built/" "deep/" "none/" "a.md" "b.txt") (fi-lists '() ""))
(assert-eq "a row and its line each" 10 (length (. *list* :children)))
(assert-eq "its path said" (cat fi_root "/") (. *path* :get_text))
(assert-eq "one that was to be replaced is asked again" :nil *replace*)
(assert-list-eq "of a kind, not what is built" '("deep/" "a.md") (fi-lists '(".md") ""))
(assert-list-eq "of two kinds" '("deep/" "none/" "a.md" "b.txt") (fi-lists '(".md" ".txt") ""))
(assert-list-eq "a filter is of the names, and of what is in the folders" '("deep/") (fi-lists '() "^c"))
(assert-list-eq "of a kind and a filter, both" '("none/" "b.txt") (fi-lists '(".txt") "[bx]"))
(assert-list-eq "none" '() (fi-lists '(".zzz") ""))
(assert-eq "and it says so" "Nothing here" (get :text (first (. *list* :children))))

;the places down the side: the tree and the user's folder, those the app
;gave that are there, and where it last was, each the once
(defq *given* (list fi_root "no/such/folder" ".") *app_places* (list (cat fi_root "/a.md") (cat fi_root "/deep") fi_root "docs"))
(places-show)
(assert-list-eq "the places" (list "." (folder-of (get :home *env*)) fi_root (cat fi_root "/deep") "docs") *place_list*)
(assert-list-eq "and what they are called" (list "The tree" "Your folder" (cat (last (split fi_root "/")) "/") "deep/" "docs/")
	(map (# (get :text %0)) (. *places* :children)))

;what a file is, shown: text as its words, one no previewer has by its length
(preview-show (cat fi_root "/a.md"))
(assert-eq "one thing shown" 1 (length (. *preview* :children)))
(save "12\x005" (cat fi_root "/e.zzz"))
(preview-show (cat fi_root "/e.zzz"))
(assert-list-eq "how long it is, if it can not be" '("4 bytes") (map (# (get :text %0)) (. *preview* :children)))
(preview-show (cat fi_root "/nothing"))
(assert-list-eq "nothing of one not there" '() (. *preview* :children))

;where an app was: the file last taken, and its folder first of those of
;before, each the once
(defun fi-kept (path)
	(places-keep "fi_app" path)
	(places-of "fi_app"))
(assert-list-eq "none kept" '("") (places-of "fi_app"))
(assert-list-eq "a file" '("docs/a.md" "docs") (fi-kept "docs/a.md"))
(assert-list-eq "one of another folder" '("docs/gui/b.md" "docs/gui" "docs") (fi-kept "docs/gui/b.md"))
(assert-list-eq "of the first again" '("docs/c.md" "docs" "docs/gui") (fi-kept "docs/c.md"))
(assert-list-eq "of the top of the tree" '("d.md" "." "docs" "docs/gui") (fi-kept "d.md"))
(assert-list-eq "of the host" '("/tmp/e.md" "/tmp" "." "docs" "docs/gui") (fi-kept "/tmp/e.md"))
(assert-list-eq "of a store" '("store:a/f.md" "store:a" "/tmp" "." "docs" "docs/gui") (fi-kept "store:a/f.md"))
(assert-list-eq "another app has its own" '("") (places-of "fi_other"))
(defq fi_places (load (file-places-file)))
(places-keep :nil "docs/z.md")
(assert-eq "of no app none is kept" fi_places (load (file-places-file)))
(def *env* :home fi_home)
(pii-remove fi_root)
