(report-header "System: exFAT, a volume in a memory stream")

(import "lib/fs/exfat.inc")

(defun xf-volume (size &optional label cluster_shift)
	;a new volume, formatted and mounted, and the stream it is in
	(defq stream (string-stream (cat (pad "" size "\x00"))))
	(list (and (exfat-format stream size label cluster_shift) (exfat-mount stream)) stream))

(defun xf-bytes (len seed)
	;bytes that are not all the same, and differ with the seed
	(defq out (cat (pad "" len "\x00")))
	;a megabyte of these is a second of a small machine: it gives way as it goes
	(each! (# (if (= (logand (!) 0x3fff) 0) (task-slice))
			(set-byte out (!) (logand (+ (* (!) 7) (>> (!) 8) seed) 0xff))) '() 0 len)
	out)

(defun xf-names (vol path)
	(sort (map (const first) (exfat-list vol path))))

(defun xf-flags (stream)
	;the flags of the volume, as the device has them
	(stream-seek stream 0 +from_start)
	(getf (read-blk stream 512) +exfat_boot_flags))

;;;;;;;;;;;;;;;;;;;;;;;;
; format and mount
;;;;;;;;;;;;;;;;;;;;;;;;

(bind '(vol stream) (xf-volume 0x200000 "TESTVOL"))
(assert-true "format and mount" vol)
(assert-eq "new volume is empty" 0 (length (exfat-list vol "")))
(assert-eq "cluster size" 4096 (exfat-cluster-size vol))
(assert-true "not unclean" (not (get :unclean vol)))
(defq free0 (exfat-free vol))
(assert-true "free space" (> free0 0x180000))
(assert-eq "upper case of a" 0x41 (exfat-upper vol 0x61))
(assert-eq "upper case of e acute" 0xc9 (exfat-upper vol 0xe9))
(assert-eq "too small to format" :nil
	(exfat-format (string-stream (cat (pad "" 0x10000 "\x00"))) 0x10000))
(assert-eq "not a volume" :nil (exfat-mount (string-stream (cat (pad "" 0x10000 "\x00")))))

;;;;;;;;;;;;;;;;;;;;;;;;
; files
;;;;;;;;;;;;;;;;;;;;;;;;

(defq small "Hello from ChrysaLisp" big (xf-bytes 20000 1))
(assert-true "save small" (exfat-save vol "hello.txt" small))
(assert-eq "load small" small (exfat-load vol "hello.txt"))
(assert-eq "name with no regard to case" small (exfat-load vol "HELLO.TXT"))
(assert-true "save empty" (exfat-save vol "empty" ""))
(assert-eq "load empty" "" (exfat-load vol "empty"))
(assert-true "save big" (exfat-save vol "big.bin" big))
(assert-eq "load big" big (exfat-load vol "big.bin"))
(assert-eq "size of big" 20000 (third (exfat-find vol "big.bin")))
(defq long_name "a name that is a good deal longer than fifteen characters.dat")
(assert-true "save long name" (exfat-save vol long_name small))
(assert-eq "load long name" small (exfat-load vol long_name))
(defq uni_name (cat "caf" (num-to-utf8 0xe9) " " (num-to-utf8 0x3b1) (num-to-utf8 0x1f600) ".txt"))
(assert-true "save unicode name" (exfat-save vol uni_name small))
(assert-true "list has unicode name" (find uni_name (xf-names vol "")))
(assert-eq "upper case of unicode name" small
	(exfat-load vol (cat "CAF" (num-to-utf8 0xc9) " " (num-to-utf8 0x391) (num-to-utf8 0x1f600) ".TXT")))
(assert-eq "no such file" :nil (exfat-load vol "nothing"))
(assert-eq "file count" 5 (length (exfat-list vol "")))

;;;;;;;;;;;;;;;;;;;;;;;;
; replace
;;;;;;;;;;;;;;;;;;;;;;;;

(defq index (elem-get (exfat-find vol "big.bin") +fs_entry_index) bigger (xf-bytes 50000 2))
(assert-true "replace with bigger" (exfat-save vol "big.bin" bigger))
(assert-eq "load bigger" bigger (exfat-load vol "big.bin"))
(assert-eq "entries stay where they were" index (elem-get (exfat-find vol "big.bin") +fs_entry_index))
(assert-true "replace with smaller" (exfat-save vol "big.bin" small))
(assert-eq "load smaller" small (exfat-load vol "big.bin"))
(assert-true "replace with empty" (exfat-save vol "big.bin" ""))
(assert-eq "load emptied" "" (exfat-load vol "big.bin"))
(assert-eq "file count after replace" 5 (length (exfat-list vol "")))

;;;;;;;;;;;;;;;;;;;;;;;;
; directories
;;;;;;;;;;;;;;;;;;;;;;;;

(assert-true "mkdir" (exfat-mkdir vol "docs"))
(assert-eq "mkdir again" :nil (exfat-mkdir vol "docs"))
(assert-true "mkdir nested" (exfat-mkdir vol "docs/deep"))
(assert-eq "mkdir with no parent" :nil (exfat-mkdir vol "none/deep"))
(assert-true "save in directory" (exfat-save vol "docs/deep/note.txt" small))
(assert-eq "load from directory" small (exfat-load vol "docs/deep/note.txt"))
(assert-eq "save over a directory" :nil (exfat-save vol "docs" small))
(assert-eq "load a directory" :nil (exfat-load vol "docs"))
(assert-eq "delete a directory with things in it" :nil (exfat-delete vol "docs"))
(defq walked (list))
(exfat-walk vol "docs" (lambda (path entry) (push walked path)))
(assert-list-eq "walk" '("docs/deep" "docs/deep/note.txt") walked)

;a directory with more in it than one cluster holds
(exfat-mkdir vol "many")
(exfat-begin vol)
(each! (# (exfat-save vol (cat "many/file number " (str (!)) ".txt") (str (!)))) '() 0 150)
(exfat-end vol)
(assert-eq "directory grown" 150 (length (exfat-list vol "many")))
(assert-true "directory is more than a cluster" (> (third (exfat-find vol "many")) 4096))
(assert-eq "first of many" "0" (exfat-load vol "many/file number 0.txt"))
(assert-eq "last of many" "149" (exfat-load vol "many/file number 149.txt"))

;;;;;;;;;;;;;;;;;;;;;;;;
; rename
;;;;;;;;;;;;;;;;;;;;;;;;

(assert-true "rename" (exfat-rename vol "hello.txt" "greeting.txt"))
(assert-eq "old name gone" :nil (exfat-find vol "hello.txt"))
(assert-eq "new name" small (exfat-load vol "greeting.txt"))
(assert-true "rename by case alone" (exfat-rename vol "greeting.txt" "Greeting.TXT"))
(assert-true "case as given" (find "Greeting.TXT" (xf-names vol "")))
(assert-true "rename to a longer name" (exfat-rename vol "Greeting.TXT" "a very much longer greeting than before.txt"))
(assert-eq "longer name" small (exfat-load vol "a very much longer greeting than before.txt"))
(assert-true "move to a directory" (exfat-rename vol "a very much longer greeting than before.txt" "docs/hi.txt"))
(assert-eq "moved" small (exfat-load vol "docs/hi.txt"))
(assert-eq "rename onto another" :nil (exfat-rename vol "docs/hi.txt" "empty"))
(assert-eq "rename of nothing" :nil (exfat-rename vol "nothing" "something"))
(assert-eq "directory into itself" :nil (exfat-rename vol "docs" "docs/deep/docs"))
(assert-true "move a directory" (exfat-rename vol "docs/deep" "deep"))
(assert-eq "what was in it came too" small (exfat-load vol "deep/note.txt"))

;;;;;;;;;;;;;;;;;;;;;;;;
; delete, and the room it gives back
;;;;;;;;;;;;;;;;;;;;;;;;

(defq before (exfat-free vol))
(exfat-save vol "gone.bin" big)
(assert-eq "room taken" (- before 20480) (exfat-free vol))
(assert-true "delete" (exfat-delete vol "gone.bin"))
(assert-eq "room given back" before (exfat-free vol))
(assert-eq "delete again" :nil (exfat-delete vol "gone.bin"))
(assert-true "delete empty directory" (and (exfat-mkdir vol "bare") (exfat-delete vol "bare")))
(assert-eq "the root is not deleted" :nil (exfat-delete vol ""))

;;;;;;;;;;;;;;;;;;;;;;;;
; the volume says when it is being written
;;;;;;;;;;;;;;;;;;;;;;;;

(assert-eq "not busy" 0 (logand (xf-flags stream) +exfat_vol_flag_busy))
(exfat-begin vol)
(assert-eq "busy" +exfat_vol_flag_busy (logand (xf-flags stream) +exfat_vol_flag_busy))
(exfat-save vol "held.txt" small)
(assert-true "unclean if mounted now" (get :unclean (exfat-mount (string-stream (cat (progn (stream-seek stream 0 +from_end) (str stream)))))))
(exfat-end vol)
(assert-eq "not busy again" 0 (logand (xf-flags stream) +exfat_vol_flag_busy))

;;;;;;;;;;;;;;;;;;;;;;;;
; mounted again, it is all still there
;;;;;;;;;;;;;;;;;;;;;;;;

(defq names (xf-names vol "") free (exfat-free vol) again (exfat-mount stream))
(assert-true "mount again" again)
(assert-true "clean" (not (get :unclean again)))
(assert-list-eq "same names" names (xf-names again ""))
(assert-eq "same room" free (exfat-free again))
(assert-eq "same file" small (exfat-load again "docs/hi.txt"))
(assert-eq "same many" 150 (length (exfat-list again "many")))

;;;;;;;;;;;;;;;;;;;;;;;;
; a small volume of small clusters, broken up, then full
;;;;;;;;;;;;;;;;;;;;;;;;

(bind '(vol stream) (xf-volume 0x100000 :nil 0))
(assert-true "format with 512 byte clusters" vol)
(assert-eq "small cluster size" 512 (exfat-cluster-size vol))
(exfat-begin vol)
(each! (# (exfat-save vol (cat "f" (str (!))) (xf-bytes 3000 (!)))) '() 0 40)
(each! (# (exfat-delete vol (cat "f" (str (* (!) 2))))) '() 0 20)
(exfat-end vol)
;all the room after them is taken, which leaves the gaps of 6 clusters
(assert-true "fill the room after" (exfat-save vol "filler.bin" (xf-bytes (- (exfat-free vol) (* 20 3072)) 3)))
;no run of free clusters is long enough, so this one has a chain
(defq spread (xf-bytes 30000 99))
(assert-true "save into the gaps" (exfat-save vol "spread.bin" spread))
(assert-eq "it has a chain" :nil (elem-get (exfat-find vol "spread.bin") +fs_entry_no_fat))
(assert-eq "load from the gaps" spread (exfat-load vol "spread.bin"))
(assert-eq "those left alone are whole" (xf-bytes 3000 7) (exfat-load vol "f7"))

;fill it
(defq room (exfat-free vol) most (xf-bytes (- room 2048) 5))
(assert-true "nearly fill" (exfat-save vol "most.bin" most))
(assert-eq "too big to fit" :nil (exfat-save vol "over.bin" (xf-bytes 8192 6)))
(assert-eq "nothing left behind" :nil (exfat-find vol "over.bin"))
(assert-eq "room as it was" 2048 (exfat-free vol))
;no room for old and new together, the old is let go first
(defq other (xf-bytes (- room 1024) 8))
(assert-true "replace when nearly full" (exfat-save vol "most.bin" other))
(assert-eq "replaced" other (exfat-load vol "most.bin"))
;no room even so, and the old is still there
(assert-eq "replace too big" :nil (exfat-save vol "most.bin" (xf-bytes (+ room 4096) 9)))
(assert-eq "old still there" other (exfat-load vol "most.bin"))
(assert-eq "broken up file still whole" spread (exfat-load vol "spread.bin"))
(defq again (exfat-mount stream))
(assert-eq "full volume mounts again" other (exfat-load again "most.bin"))
(assert-eq "same room on the full volume" (exfat-free vol) (exfat-free again))
;the room is kept as clusters are taken and given back, and is what a count of the bitmap says
(defq kept_free (exfat-free vol))
(def vol :free :nil)
(assert-eq "the room kept as it goes is the room counted" (exfat-free vol) kept_free)

;a folder that files are added to one after another keeps what it was read
;as, with each new one put in, and is not read again for each: what it
;says it has is what a mount of the volume after finds there
(bind '(xf_d xf_d_stream) (xf-volume 0x200000))
(exfat-mkdir xf_d "many")
(defq xf_d_want (map! (# (cat "f" (str (!)))) '() 0 300))
(exfat-begin xf_d)
(each (# (exfat-save xf_d (cat "many/" %0) (xf-bytes 100 (length %0)))) xf_d_want)
(exfat-end xf_d)
(assert-list-eq "files added one after another are all in the folder" (sort (cat xf_d_want)) (xf-names xf_d "many"))
(assert-eq "and each is found, as it was saved" (xf-bytes 100 4) (exfat-load xf_d "many/f150"))
(exfat-delete xf_d "many/f7")
(exfat-save xf_d "many/later" "after the delete")
(assert-eq "one added after a delete is there" "after the delete" (exfat-load xf_d "many/later"))
(defq xf_d_again (exfat-mount xf_d_stream))
(assert-list-eq "mounted again it has the same" (xf-names xf_d "many") (xf-names xf_d_again "many"))
(assert-eq "and the same in each" (xf-bytes 100 4) (exfat-load xf_d_again "many/f150"))

;a name of ASCII is read as its low bytes, and found by its own upper
;case. One whose characters have a 0 for their low byte, U+4E00 of CJK
;is 0x00 0x4e, "N" if only its bytes that are not 0 were read, is not
;one of ASCII, nor is it the same name as one of ASCII that looks like it
(bind '(xf_n xf_n_stream) (xf-volume 0x200000))
(defq xf_cjk (cat (num-to-utf8 0x4e00) (num-to-utf8 0x4100))
	xf_part (cat "abc" (num-to-utf8 0xe9))
	xf_hex "00ff1e2a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6")
(assert-true "a name of ASCII the length of a block's" (exfat-save xf_n xf_hex "hex"))
(assert-true "a name of characters whose low byte is 0" (exfat-save xf_n xf_cjk "cjk"))
(assert-true "and one of ASCII its bytes would be" (exfat-save xf_n "NA" "na"))
(assert-true "a name of ASCII but for one character" (exfat-save xf_n xf_part "e acute"))
(assert-list-eq "each listed as it was saved" (sort (list xf_hex xf_cjk "NA" xf_part)) (xf-names xf_n ""))
(assert-eq "found in upper case" "hex" (exfat-load xf_n (to-upper xf_hex)))
(assert-eq "the one whose low bytes are 0" "cjk" (exfat-load xf_n xf_cjk))
(assert-eq "is not the one of ASCII" "na" (exfat-load xf_n "na"))
(assert-eq "upper case of one partly ASCII" "e acute" (exfat-load xf_n (cat "ABC" (num-to-utf8 0xc9))))
(defq xf_n_again (exfat-mount xf_n_stream))
(assert-list-eq "mounted again, the same names" (xf-names xf_n "") (xf-names xf_n_again ""))
(assert-eq "and found" "cjk" (exfat-load xf_n_again xf_cjk))

;;;;;;;;;;;;;;;;;;;;;;;;
; the volume checked
;;;;;;;;;;;;;;;;;;;;;;;;

(defun xc-has (lines start &optional also)
	;is there a line that begins so, with also in it if given
	(some (# (and (starts-with start %0) (or (not also) (found? %0 also)))) lines))

(bind '(xc_vol xc_stream) (xf-volume 0x200000))
(exfat-save xc_vol "a.bin" (xf-bytes 10000 3))
(exfat-mkdir xc_vol "d")
;more than a cluster of entries, so the folder is grown
(each! (# (exfat-save xc_vol (cat "d/f" (str (!))) (xf-bytes 3000 (!)))) '() 0 60)
(assert-true "the folder grew past a cluster" (> (third (exfat-find xc_vol "d")) 4096))
(assert-list-eq "a sound volume says nothing" '() (exfat-check xc_vol))
;a cluster of a file marked free, and another file then given it
(defq xc_a (exfat-find xc_vol "a.bin"))
(exfat-mark xc_vol (elem-get xc_a +fs_entry_start) :nil)
(assert-true "in use, marked free" (xc-has (exfat-check xc_vol) "/a.bin: 1 clusters in use marked free"))
;one let go is given out only once the bitmap that has it free is written
(exfat-sync xc_vol)
(exfat-save xc_vol "b.bin" "b")
(defq xc_lines (exfat-check xc_vol))
(assert-true "a cluster two files have" (xc-has xc_lines "cluster " "/b.bin"))
(assert-true "and who has it" (xc-has xc_lines "cluster " "/a.bin"))
;a cluster marked in use that nothing has
(exfat-alloc xc_vol 1)
(assert-true "had by nothing" (xc-has (exfat-check xc_vol) "1 clusters marked in use are had by nothing"))
;a file's cluster marked free, for the mend below
(exfat-mark xc_vol (elem-get (exfat-find xc_vol "d/f0") +fs_entry_start) :nil)
;a folder as it is kept that is not as the device has it
(defq xc_d (exfat-find xc_vol "d"))
(exfat-list xc_vol "d")
(. (get :dirs xc_vol) :insert (elem-get xc_d +fs_entry_start) (list (list) (Fmap 1)))
(assert-true "a folder kept wrong" (xc-has (exfat-check xc_vol) "/d: the directory as it is kept"))
(defun xc-mendable (lines)
	;the lines a mend puts right
	(some (# (or (found? %0 "marked free") (found? %0 "had by nothing") (found? %0 "as it is kept"))) lines))
;mended: one in use marked free is marked in use, one nothing has is let
;go of, the folder is read again, and the cluster two have is only said
(assert-true "a mend says what it did"
	(xc-has (exfat-check xc_vol :t) "mended: 1 clusters marked in use, 1 free, 1 directories read again"))
(defq xc_lines (exfat-check xc_vol))
(assert-true "after it, only what a mend can not put right" (and (xc-has xc_lines "cluster ") (not (xc-mendable xc_lines))))
(assert-true "and so the device has it" (not (xc-mendable (exfat-check (exfat-mount xc_stream)))))
;a check a step at a time, a thing a step, while the volume is written:
;nothing marked meanwhile is said, nor mended
(bind '(xs_vol xs_stream) (xf-volume 0x200000))
(each! (# (exfat-save xs_vol (cat "f" (str (!))) (xf-bytes 3000 (!)))) '() 0 8)
(exfat-check-begin xs_vol :t)
(assert-eq "a check is under way" :t (exfat-check-busy? xs_vol))
(each! (# (exfat-check-step xs_vol 0)) '() 0 8)
(exfat-save xs_vol "late.bin" (xf-bytes 9000 7))
(exfat-delete xs_vol "f3")
(while (exfat-check-step xs_vol 0))
(assert-list-eq "a check while the volume is written says nothing of what was written" '() (exfat-check-end xs_vol))
(assert-list-eq "and its mend let go of nothing written meanwhile" '() (exfat-check xs_vol))
(assert-eq "what was written is had back" (xf-bytes 9000 7) (exfat-load xs_vol "late.bin"))

;;;;;;;;;;;;;;;;;;;;;;;;
; let go of part way
;;;;;;;;;;;;;;;;;;;;;;;;

;a batch whose cache is written as a full one is, then its task killed:
;what is on the device has no cluster had and marked free, and a cluster
;let go in it is not given out again in it
(bind '(xk_vol xk_stream) (xf-volume 0x200000))
(exfat-save xk_vol "old.bin" (xf-bytes 5000 1))
(defq xk_old (exfat-find xk_vol "old.bin") xk_old (exfat-chain xk_vol (elem-get xk_old +fs_entry_start) (third xk_old) (elem-get xk_old +fs_entry_no_fat)))
(exfat-begin xk_vol)
(exfat-delete xk_vol "old.bin")
(exfat-save xk_vol "new.bin" (xf-bytes 9000 2))
(exfat-flush xk_vol)
(assert-list-eq "a batch cut short leaves the device sound" '() (exfat-check (exfat-mount xk_stream)))
(defq xk_new (exfat-find xk_vol "new.bin"))
(assert-true "one let go is not given out in the same batch"
	(notany (# (find %0 xk_old)) (exfat-chain xk_vol (elem-get xk_new +fs_entry_start) (third xk_new) (elem-get xk_new +fs_entry_no_fat))))
(exfat-end xk_vol)

;the clusters exFAT chooses of itself, 128KB on a volume over 32GB
(assert-eq "exFAT's own clusters on a volume over 32GB are 128KB" 8 (exfat-cluster-shift 0x1000000000))
