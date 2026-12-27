;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; tests: apps/science/telemetry/record.inc, the record kept of a training
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(report-header "Apps/Science/Telemetry: the record of a training")
(import "apps/science/telemetry/record.inc")

(defq tr_said (list '(:start "one" () ()) '(:nets (1)) '(:step 0 0 5 5 5 1 5) '(:progress 0 1 10) '(:measure 0 ((0 7) (1 8))) '(:nets (2)) '(:step 0 1 4 4 4 1 4) '(:measure 9 ((1 9))))
	tr_kept (reduce (# (ifn (record-with %0 %1) %0)) tr_said (list)))
(assert-list-eq "what is of a moment is not kept, and of the networks the last" '(:start :step :measure :nets :step :measure) (map (const first) tr_kept))
(assert-list-eq "the last networks they are" '(2) (second (elem-get tr_kept 3)))
(assert-eq "of what it does not keep it says so" :nil (record-with tr_kept '(:progress 0 1 10)))
(assert-list-eq "cleared, its history goes and the rest stays" '(:start :nets) (map (const first) (record-with tr_kept '(:cleared))))
(assert-list-eq "another start is another record" '(:start) (map (const first) (record-with tr_kept '(:start "one" () ()))))
(assert-eq "one's measures, by which of them, and none it was not in" "((0 8) (1 9))" (str (measured-points '((0 ((0 7) (1 8))) (9 ((1 9)))) 1)))
(assert-eq "another's" "((0 7))" (str (measured-points '((0 ((0 7) (1 8))) (9 ((1 9)))) 0)))
;the file, as it is and as it was
(assert-eq "a file has each by its name" (str (list (list "one" tr_kept) (list "two" (list)))) (str (records-of (list (list "one" tr_kept) (list "two" (list))) "one")))
(assert-eq "one of before has the first's alone" (str (list (list "one" tr_kept))) (str (records-of tr_kept "one")))
(assert-eq "none is none" "()" (str (records-of (list) "one")))
(assert-eq "what is no thing of a record is let go of" (str (list (list "one" (list (first tr_said))))) (str (records-of (list (list "one" (list (first tr_said) '(:odd 1) 5)) 7) "one")))
