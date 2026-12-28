(report-header "edit: files changed by a script, from the command line or a file")
(import "lib/task/pipe.inc")

(defun ec-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;files of this run's own, by its pid
(defq ec_base (cat "tests/scratch/test_edit_" (str (pii-pid)) "_") ec_a (cat ec_base "a.txt")
	ec_b (cat ec_base "b.txt") ec_script (cat ec_base "script.lisp") ec_list (cat ec_base "list"))
(save "one\ntwo\n" ec_a)
(save "three\n" ec_b)

(assert-eq "-c: each file is said" (cat "Edited: " ec_a "\nEdited: " ec_b "\n")
	(ec-out (cat "edit -j 8 -c \q(edit-insert {x})\q " ec_a " " ec_b)))
(assert-list-eq "and each is changed, from its top" '("xone\ntwo\n" "xthree\n") (list (load ec_a) (load ec_b)))
(assert-eq "-q: only what the script prints" (cat ec_a "\n")
	(ec-out (cat "edit -q -c \q(edit-print (edit-get-filename))\q " ec_a)))
(assert-eq "a script that changes nothing leaves the file as it was" "xone\ntwo\n" (load ec_a))

(save "(defun edit-script () (edit-find {o}) (edit-cursors) (edit-insert +ec_with))" ec_script)
(assert-eq "-s after a -c: the script of the file has what that made" ""
	(ec-out (cat "edit -q -c \q(defq +ec_with {0})\q -s " ec_script " " ec_a)))
(assert-eq "every one found changed" "x0ne\ntw0\n" (load ec_a))
(save "(defq ec_mark {*}) (defun edit-script () (edit-insert (cat ec_with ec_mark)))" ec_script)
(ec-out (cat "edit -q -c \q(defq ec_with {%})\q -s " ec_script " " ec_a))
(assert-eq "a variable of the -c, and one of the script's own" "%*x0ne\ntw0\n" (load ec_a))
(save "x0ne\ntw0\n" ec_a)
(ec-out (cat "edit -q " ec_a))
(assert-eq "with neither a -c nor a -s the file is as it was" "x0ne\ntw0\n" (load ec_a))

;files named by stdin, each a batch of its own, one that is wrong
(save (cat ec_a "\n" ec_b "\n") ec_list)
(ec-out (cat "cat " ec_list " | edit -q -j 1 -c \q(edit-delete)\q"))
(assert-list-eq "the files from stdin, farmed" '("0ne\ntw0\n" "three\n") (list (load ec_a) (load ec_b)))
(defq ec_said (ec-out (cat "edit -j 8 -c \q(edit-insert {y}) (if (found? (edit-get-filename) {a.txt}) (throw {ec no good} 1))\q " ec_a " " ec_b)))
(assert-true "an error is said, by the file it was in" (found? ec_said (cat "Error editing " ec_a ": Error: ec no good")))
(assert-true "and the next file is done" (ends-with (cat "Edited: " ec_b "\n") ec_said))
(assert-list-eq "the one with the error left as it was" '("0ne\ntw0\n" "ythree\n") (list (load ec_a) (load ec_b)))

(each (const pii-remove) (list ec_a ec_b ec_script ec_list))
