(report-header "grep: the lines of files that match, from a command line")

(import "lib/task/pipe.inc")

(defun gc-run (cmdline)
	;what a command line says, its lines
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(filter (const nempty?) (split (apply (const cat) (cat (list "") out)) "\n")))

;files of this run's own, by its pid
(defq gc_pid (str (pii-pid)) gc_a (cat "tests/scratch/test_grep_a_" gc_pid ".txt")
	gc_b (cat "tests/scratch/test_grep_b_" gc_pid ".txt")
	gc_c (cat "tests/scratch/test_grep_c_" gc_pid ".txt")
	gc_d (cat "tests/scratch/test_grep_d_" gc_pid ".txt"))
(save "a1\nb2 x\nc3\nd4\ne5 x\nf6\ng7\nh8\ni9\nj10 x x\nk11\nplain words here\n" gc_a)
(save "q X\n" gc_b)

;lines over the end of what is searched at once, the last with no line feed
(save (cat (apply (const cat) (map! (# (cat "line " (str (!)) "\n")) '() 0 30000)) "z end") gc_c)
;and over what a pattern is given its own code after
(save (apply (const cat) (map! (# (cat "a line of some length, its number " (str (!)) "\n")) '() 0 40000)) gc_d)

;the help whole, the quotes of its example not ending it
(defq gc_help (gc-run "grep -h"))

(test-cases
	(nil? (find "    A pattern with spaces, ! or | in it is quoted, \q!word!\q, as" gc_help)) :nil
	(last gc_help) "    then will grep from stdin."
	(gc-run (cat "grep x " gc_a)) '("b2 x" "e5 x" "j10 x x")
	(gc-run (cat "grep -n x " gc_a)) '("2:b2 x" "5:e5 x" "10:j10 x x")
	;a pattern of spaces quoted, and of ! its word bound
	(gc-run (cat "grep \qx x\q " gc_a)) '("j10 x x")
	(gc-run (cat "grep -x \q!words!\q " gc_a)) '("plain words here")
	(gc-run (cat "grep -x [a-c][0-9] " gc_a)) '("a1" "b2 x" "c3")
	(gc-run (cat "grep -w word " gc_a)) '()
	(gc-run (cat "grep -i x " gc_b)) '("q X")
	(gc-run (cat "grep -c " (hex-encode "e5") " " gc_a)) '("e5 x")
	;how many lines, of each of several paths, and those that do not
	(gc-run (cat "grep -k x " gc_a)) '("3")
	(gc-run (cat "grep -k -i x " gc_a " " gc_b)) (list (cat gc_a ":3") (cat gc_b ":1"))
	(gc-run (cat "grep -v -k x " gc_a)) '("9")
	(gc-run (cat "grep -x -n \q9999$|^z\q " gc_c)) '("10000:line 9999" "20000:line 19999" "30000:line 29999" "30001:z end")
	(gc-run (cat "grep -x -k ^line " gc_c)) '("30000")
	(gc-run (cat "grep -x -k \q[a-z]+\\s+[0-9]+$\q " gc_d)) '("40000")
	;lines about each match, -- between groups apart
	(gc-run (cat "grep -n -C 1 x " gc_a))
		'("1-a1" "2:b2 x" "3-c3" "4-d4" "5:e5 x" "6-f6" "--" "9-i9" "10:j10 x x" "11-k11")
	(gc-run (cat "grep -C 2 j10 " gc_a)) '("h8" "i9" "j10 x x" "k11" "plain words here")
	;only the text that matches, as it is in the line
	(gc-run (cat "grep -n -o x " gc_a)) '("2:x" "5:x" "10:x" "10:x")
	(gc-run (cat "grep -o -x [a-c][0-9] " gc_a)) '("a1" "b2" "c3")
	(gc-run (cat "grep -i -o x " gc_b)) '("X")
	;file mode, the names of those with a line that matches, in whatever
	;order they come, farmed, and how many
	(sort (gc-run (cat "grep -f -i x " gc_a " " gc_b))) (sort (list gc_a gc_b))
	(gc-run (cat "grep -f -k \qx x\q " gc_a " " gc_b)) (list (cat gc_a ":1")))

(each (# (if (pii-fstat %0) (pii-remove %0))) (list gc_a gc_b gc_c gc_d))
