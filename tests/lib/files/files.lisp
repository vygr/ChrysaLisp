(report-header "Files: one of the host copied over another")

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
(each (const pii-remove) (list fc_from fc_to))
