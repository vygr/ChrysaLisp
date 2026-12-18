(report-header "Cache: what an app makes kept, on disk by content and in the node's memory")

(import "lib/files/cache.inc")

;a folder of this run's own under cache/, gone at the end, and what is
;made counted
(defq tc_app (cat "test_cache_" (str (pii-time)) "_" (str (random 1000000000)))
	tc_folder (cat "cache/" tc_app) tc_made 0 tc_sources '("lib/files/cache.inc" "tests/system/test_cache.lisp")
	tc_most 1000000)

(defun tc-make (text)
	(++ tc_made)
	text)

;on disk: made the once, then read back as it was, a thing of its own
;made again
(assert-eq "made the first time" "bytes of a" (cache-made tc_app "a" tc_sources (# (tc-make "bytes of a")) tc_most))
(assert-eq "read back the second" "bytes of a" (cache-made tc_app "a" tc_sources (# (tc-make "other")) tc_most))
(assert-eq "made the once" 1 tc_made)
(assert-eq "another thing made" "bytes of b" (cache-made tc_app "b" tc_sources (# (tc-make "bytes of b")) tc_most))
(assert-eq "and only it" 2 tc_made)
(assert-eq "nothing kept of nothing made" "" (cache-made tc_app "empty" tc_sources (# (tc-make "")) tc_most))
(assert-eq "and read back" "" (cache-made tc_app "empty" tc_sources (# (tc-make "not empty")) tc_most))

;a file cut short, as one half written, is made again
(defq tc_file (cache-file tc_app "a" tc_sources))
(save (slice (load tc_file) 0 12) tc_file)
(assert-eq "a file cut short made again" "made again" (cache-made tc_app "a" tc_sources (# (tc-make "made again")) tc_most))
(assert-eq "and kept whole" "made again" (cache-made tc_app "a" tc_sources (# (tc-make "other")) tc_most))

;the key: by what, and by the text of each source
(assert-true "a key of other sources is other" (nql (cache-key "a" tc_sources) (cache-key "a" (rest tc_sources))))
(assert-eq "a key is the same each time" (cache-key "a" tc_sources) (cache-key "a" tc_sources))
(assert-eq "a key is 64 hex digits" 64 (length (cache-key "a" tc_sources)))

;a file's sources: it, what it imports on through, and their natives
(defq tc_imports (cache-imports "lib/files/cache.inc"))
(assert-true "a file among its own sources" (find "lib/files/cache.inc" tc_imports))
(assert-true "what it imports" (find "service/lock/app.inc" tc_imports))
(assert-true "and on through, sha256 imports its natives" (find "lib/crypto/lisp.vp" tc_imports))
(assert-true "each the once" (= (length tc_imports) (length (reduce (lambda (u f) (if (find f u) u (push u f))) tc_imports (list)))))

;in memory: found while held, the one object, let go of when none holds it
(defq tc_obj (cache-kept "test cache obj" tc_sources (# (list (tc-make 1)))))
(assert-true "kept, the same object" (eql tc_obj (cache-kept "test cache obj" tc_sources (# (list 2)))))
(assert-true "found" (eql tc_obj (cache-find "test cache obj" tc_sources)))
(cache-flush)
(assert-true "held, kept by a flush" (eql tc_obj (cache-find "test cache obj" tc_sources)))
(setq tc_obj :nil)
(cache-flush)
(assert-eq "let go of when none holds it" :nil (cache-find "test cache obj" tc_sources))
(assert-eq "kept from elsewhere" "x" (first (cache-keep "test cache kept" tc_sources (list "x"))))
(assert-eq "nothing holds it, so let go of" :nil (progn (cache-flush) (cache-find "test cache kept" tc_sources)))

(pii-remove tc_folder)
(assert-eq "its folder gone" 0 (age tc_folder))

;kept to so many bytes: past them the oldest let go of, the newest kept
(defq tc_trim (cat tc_app "_trim") tc_big (pad "" 1000 "x"))
(times 20 (cache-made tc_trim (str "t" (!)) tc_sources (# (cat tc_big)) 8000))
(bind '(tc_names &ignore) (dir-list (cat "cache/" tc_trim)))
(assert-true "kept to what it may keep" (<= (length tc_names) 8))
(assert-true "the newest kept" (find (cache-what (path-name (cache-file tc_trim "t19" tc_sources))) (map (const cache-what) tc_names)))
(pii-remove (cat "cache/" tc_trim))

;a folder over its most when the run starts, as one left by nodes that
;each wrote too little to trim it, is trimmed at this node's first write
(defq tc_over (cat tc_app "_over") tc_over_folder (cat "cache/" tc_over))
(times 10 (save tc_big (cat tc_over_folder "/old" (str (!)))))
(cache-made tc_over "new" tc_sources (# (cat tc_big)) 5000)
(bind '(tc_names &ignore) (dir-list tc_over_folder))
(assert-true "trimmed at the first write" (<= (length tc_names) 5))
(assert-true "what was written kept" (find "new" (map (const cache-what) tc_names)))
(pii-remove tc_over_folder)

;a file's name says what it is, each letter and digit, any other a _
(assert-eq "what a file is, by its name" "object_12_3_x" (cache-what (path-name (cache-file "x" "object 12 3+x" tc_sources))))
(assert-eq "a name of no key is all what" "old" (cache-what "old"))

;by a rule of the app's: here the least numbered what let go of first,
;made most first, then trimmed to 6 of 10
(defq tc_rule (cat tc_app "_rule") tc_rank (lambda (what time size) (str-to-num (slice what 1 -1))))
(times 10 (cache-made tc_rule (str "r" (- 9 (!))) tc_sources (# (cat tc_big)) 100000))
(cache-trim (cat "cache/" tc_rule) 6000 :nil tc_rank)
(bind '(tc_names &ignore) (dir-list (cat "cache/" tc_rule)))
(defq tc_whats (map (const cache-what) tc_names))
(assert-true "the rule's most kept, though made first" (find "r9" tc_whats))
(assert-true "the rule's least let go of" (not (find "r1" tc_whats)))
(pii-remove (cat "cache/" tc_rule))

;the least lately used let go of first: a file read is written again,
;so it is kept though made first, a second or more after, as a file's
;time is in seconds
(defq tc_lru (cat tc_app "_lru") tc_fresh *cache_fresh*)
(times 4 (cache-made tc_lru (str "u" (!)) tc_sources (# (cat tc_big)) 100000))
(task-sleep 2100000)
(def *root_env* '*cache_fresh* -1)
(cache-made tc_lru "u0" tc_sources (# (tc-make "other")) 100000)
(def *root_env* '*cache_fresh* tc_fresh)
(task-sleep 1100000)
(times 4 (cache-made tc_lru (str "v" (!)) tc_sources (# (cat tc_big)) 100000))
(cache-trim (cat "cache/" tc_lru) 7000)
(bind '(tc_names &ignore) (dir-list (cat "cache/" tc_lru)))
(defq tc_whats (map (const cache-what) tc_names))
(assert-true "the one used kept, though made first" (find "u0" tc_whats))
(assert-true "one made with it and not used let go of" (not (find "u1" tc_whats)))
(pii-remove (cat "cache/" tc_lru))
