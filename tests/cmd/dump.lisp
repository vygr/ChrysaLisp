(report-header "dump: a file in hex, where each row is from and its characters")
(import "lib/task/pipe.inc")

(defun du-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq du_base (cat "tests/scratch/test_dump_" (str (pii-pid)) "_") du_a (cat du_base "a") du_b (cat du_base "b"))
(save "Hello World\n\xff\x00!" du_a)
(save "AB" du_b)

(test-cases
	;eight to a row, what can not be printed is a point, a short row's
	;characters under those above
	(du-out (cat "dump " du_a))
	"00000000 48 65 6C 6C 6F 20 57 6F Hello Wo\n00000008 72 6C 64 0A FF 00 21    rld...!\n"
	(du-out (cat "cat " du_a " | dump"))
	"00000000 48 65 6C 6C 6F 20 57 6F Hello Wo\n00000008 72 6C 64 0A FF 00 21    rld...!\n"
	(du-out (cat "dump -c " du_a)) "00000000 48 65 6C 6C 6F 20 57 6F\n00000008 72 6C 64 0A FF 00 21\n"
	(du-out (cat "dump -o -w 4 " du_b)) "41 42       AB\n"
	(du-out (cat "dump -o -c -w 16 " du_a)) "48 65 6C 6C 6F 20 57 6F 72 6C 64 0A FF 00 21\n"
	;each file from 0, one not there passed over
	(du-out (cat "dump -c " du_b " " du_base "none " du_b)) "00000000 41 42\n00000000 41 42\n")

(each (const pii-remove) (list du_a du_b))
