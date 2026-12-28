(report-header "System: what a store says as text, an entry of its path map, a manifest, and who keeps a block")

(import "lib/fs/store_text.inc")

(assert-list-eq "an entry written as a line is read as it was, a path with spaces in it too"
	(list "d/a name with spaces" (sha256 "x") 12 '(("aaaa" 2) ("bbbb" 1)) "bbbb" '("aaaa" "bbbb") :nil 0)
	(store-entry-read (store-entry-line (list "d/a name with spaces" (sha256 "x") 12 '(("aaaa" 2) ("bbbb" 1)) "bbbb" '("aaaa" "bbbb") :nil 0))))
(assert-list-eq "an entry that says how many copies is read as it was, and one written before it could is read as not saying"
	(list 5 0 :t)
	(list (elem-get (store-entry-read (store-entry-line (list "d/x" (sha256 "x") 12 '(("aaaa" 2)) "aaaa" '("aaaa") :nil 5))) +store_entry_copies)
		(elem-get (store-entry-read "- 0 aaaa:1 aaaa aaaa 1 d/old one") +store_entry_copies)
		(elem-get (store-entry-read "- 0 aaaa:1 aaaa aaaa 1/2 d/old one") +store_entry_deleted)))
(assert-list-eq "a line that is not all there is no entry" (list :nil :nil) (map (const store-entry-read) (list "" "- 0 aaaa:1")))
(assert-eq "how many times a path has been written" 7 (store-vv-total '(("a" 5) ("b" 2))))
(assert-list-eq "lines as text, and back, none that is empty" '("a" "b c") (store-lines (store-text (list "a" "" "b c"))))

;a manifest, made into what is kept for it, and walked back. What is kept is
;a map here, as it is a volume in a store
(defq st_kept (Fmap 11))
(defun st-put (data) (. st_kept :insert (defq name (sha256 data)) data) name)
(defun st-names (n) (map! (# (sha256 (str (!)))) (list) 0 n))
(defun st-back (n)
	;an object of so many blocks: is it had back, how many blocks its manifest is, how high
	(defq names (st-names n) top (store-manifest-make (* n 10) names (const st-put)) walked (store-manifest-walk top (# (. st_kept :find %0))))
	(list (first walked) (= (length (second walked)) n) (every (const eql) (second walked) names) (length (third walked))
		(second (store-manifest-read (. st_kept :find top)))))
(assert-list-eq "a manifest of none, of one, of all one block holds: one block" '((0 :t :t 1 0) (10 :t :t 1 0) (10000 :t :t 1 0))
	(map (const st-back) (list 0 1 +store_manifest_names)))
(assert-list-eq "of one more, a tree: a top over two" '(10010 :t :t 3 1) (st-back (inc +store_manifest_names)))
(assert-eq "what is no manifest is not read as one" :nil (store-manifest-read "a line\nanother\n"))
(defq st_top (store-manifest-make 10010 (st-names 1001) (const st-put)) st_lost (first (third (store-manifest-read (. st_kept :find st_top)))) st_parts (list (list) (list)))
(assert-eq "a manifest with a block of it lost is not had" :nil
	(store-manifest-walk st_top (# (if (nql %0 st_lost) (. st_kept :find %0))) st_parts))
(assert-list-eq "and what of it was had, and what not, is said" (list 2 (list st_lost)) (list (length (first st_parts)) (second st_parts)))

;who keeps a block
(assert-list-eq "three are to keep a block: of five members three do, of two both, of one that one" '(3 2 1)
	(map (# (length (store-rank "a block" %0 3))) '(("a" "b" "c" "d" "e") ("a" "b") ("a"))))
(assert-list-eq "one more copy adds a member, and moves the block from none" (store-rank "a block" '("a" "b" "c" "d" "e") 2)
	(slice (store-rank "a block" '("a" "b" "c" "d" "e") 3) 0 2))
