(report-header "cat: files one after another, as they are")
(import "lib/task/pipe.inc")

(defun ca-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq ca_base (cat "tests/scratch/test_cat_" (str (pii-pid)) "_") ca_none (cat ca_base "none")
	ca_a (cat ca_base "a") ca_b (cat ca_base "b") ca_big (cat ca_base "big") ca_list (cat ca_base "list")
	;every byte there is, and more than the 1024 that are read at a time
	ca_bytes (apply (const cat) (map! (# (char (logand (* (!) 7) 0xff))) '() 0 2500)))
(save "one\ntwo" ca_a)
(save "x\n" ca_b)
(save ca_bytes ca_big)
(save (cat ca_b "\n" ca_a "\n") ca_list)

(assert-eq "two files, nothing put between them" "one\ntwox\n" (ca-out (cat "cat " ca_a " " ca_b)))
(assert-eq "one that is not there is passed over" "x\none\ntwo" (ca-out (cat "cat " ca_b " " ca_none " " ca_a)))
(assert-eq "any byte, a file of more than a piece" ca_bytes (ca-out (cat "cat " ca_big)))
(assert-eq "the paths from stdin, in their order" "x\none\ntwo" (ca-out (cat "cat " ca_list " | cat")))
(assert-eq "-f: the name of each, a comment, before it"
	(apply (const cat) (map (lambda ((file text))
				(defq rule (cat ";;" (apply (const cat) (map (const (# (progn %0 ";"))) file))))
				(cat "\n" rule "\n; " file "\n" rule "\n" text))
			(list (list ca_b "x\n") (list ca_a "one\ntwo"))))
	(ca-out (cat "cat -f " ca_b " " ca_a)))

(each (const pii-remove) (list ca_a ca_b ca_big ca_list))
