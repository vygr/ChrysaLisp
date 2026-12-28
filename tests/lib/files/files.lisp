(report-header "Files: one of the host copied over another, how long it is, and that said")

(import "lib/files/files.inc")

(defq fc_from (cat "tests/scratch/copy_" (str (pii-pid)) ".txt") fc_to (cat fc_from ".to"))
;more than the piece a copy reads at a time, and not a whole number of them
(defq fc_text (pad "" 150001 "copied over "))
(save fc_text fc_from)
(save (pad "" 200000 "x") fc_to)
(assert-eq "a file copied over a longer one says so" :t (file-copy fc_from fc_to))
(assert-true "and is it, to its end" (eql fc_text (load fc_to)))
(assert-eq "one that is not there is not copied" :nil (file-copy (cat fc_from ".none") fc_to))
(assert-true "and what was there is as it was" (eql fc_text (load fc_to)))
(assert-eq "how long it is" 150001 (file-size fc_to))
(assert-eq "and one that is not there is of no length" 0 (file-size (cat fc_from ".none")))
(each (const pii-remove) (list fc_from fc_to))
(assert-list-eq "a size as a person says it, to a tenth" '("0 B" "1023 B" "1.0 KB" "146.4 KB" "1.0 MB" "4.0 GB")
	(map (const size-said) '(0 1023 1024 150001 1048576 4294967296)))
