(report-header "Cache: what an app makes kept, on disk by content and in the node's memory")

(import "lib/files/cache.inc")

;a folder of this run's own under cache/, gone at the end, and what is
;made counted
(defq tc_app (cat "test_cache_" (str (pii-time)) "_" (str (random 1000000000)))
	tc_folder (cat "cache/" tc_app) tc_made 0 tc_sources '("lib/files/cache.inc" "tests/system/test_cache.lisp"))

(defun tc-make (text)
	(++ tc_made)
	text)

;on disk: made the once, then read back as it was, a thing of its own
;made again
(assert-eq "made the first time" "bytes of a" (cache-made tc_app "a" tc_sources (# (tc-make "bytes of a"))))
(assert-eq "read back the second" "bytes of a" (cache-made tc_app "a" tc_sources (# (tc-make "other"))))
(assert-eq "made the once" 1 tc_made)
(assert-eq "another thing made" "bytes of b" (cache-made tc_app "b" tc_sources (# (tc-make "bytes of b"))))
(assert-eq "and only it" 2 tc_made)
(assert-eq "nothing kept of nothing made" "" (cache-made tc_app "empty" tc_sources (# (tc-make ""))))
(assert-eq "and read back" "" (cache-made tc_app "empty" tc_sources (# (tc-make "not empty"))))

;a file cut short, as one half written, is made again
(defq tc_file (cat tc_folder "/" (cache-key "a" tc_sources)))
(save (slice (load tc_file) 0 12) tc_file)
(assert-eq "a file cut short made again" "made again" (cache-made tc_app "a" tc_sources (# (tc-make "made again"))))
(assert-eq "and kept whole" "made again" (cache-made tc_app "a" tc_sources (# (tc-make "other"))))

;the key: by what, and by the text of each source
(assert-true "a key of other sources is other" (nql (cache-key "a" tc_sources) (cache-key "a" (rest tc_sources))))
(assert-eq "a key is the same each time" (cache-key "a" tc_sources) (cache-key "a" tc_sources))
(assert-eq "a key is 64 hex digits" 64 (length (cache-key "a" tc_sources)))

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
