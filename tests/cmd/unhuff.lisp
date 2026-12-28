(report-header "unhuff: what huff made, back to what it was, and what is not that is said")
(import "lib/task/pipe.inc")

(defun uh-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq uh_base (cat "tests/scratch/test_unhuff_" (str (pii-pid)) "_") uh_none (cat uh_base "none")
	uh_file (cat uh_base "data") uh_huff (cat uh_base "huff")
	;every byte there is, ten times
	uh_bytes (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 2560)))
(save uh_bytes uh_file)
(uh-out (cat "huff " uh_file " | save " uh_huff))

(assert-eq "every byte, of a file" uh_bytes (uh-out (cat "unhuff " uh_huff)))
(assert-eq "and of stdin" uh_bytes (uh-out (cat "cat " uh_huff " | unhuff")))
(save (slice (load uh_huff) 0 200) uh_file)
(assert-true "cut short, that is said" (ends-with "unhuff: it stops before its end\n" (uh-out (cat "unhuff " uh_file))))
(save "" uh_file)
(assert-eq "an empty file is not one of huff's" "unhuff: it stops before its end\n" (uh-out (cat "unhuff " uh_file)))
(assert-eq "nothing by huff, and back" "" (uh-out (cat "huff " uh_file " | unhuff")))
(assert-eq "a book that is not there is said" (cat "unhuff: no codebook " uh_none "\n")
	(uh-out (cat "unhuff -c " uh_none " " uh_huff)))

(each (const pii-remove) (list uh_file uh_huff))
