(report-header "key: what it will not do, told by the name alone")
(import "lib/task/pipe.inc")

(defun ky-out (cmdline)
	;what a command line says, all of it
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(join out ""))

;the keyring of this machine is not to be looked in nor changed by a test:
;each of these is turned away by its name, before a key is come to. What is
;done with a keyring is tests/service/net/keys.lisp's, with one of its own
(defq ky_none "Name a key, key lists them.\n" ky_bad "A key's name is letters, digits, - and _, 32 at most.\n"
	ky_long (apply (const cat) (map! (const (# "k")) '() 0 33)))
(test-cases
	(ky-out "key -n") ky_none
	(ky-out "key -x") ky_none
	(ky-out "key -n ../mesh_key") ky_bad
	(ky-out "key -x ../mesh_key") ky_bad
	(ky-out "key -d a.b") ky_bad
	(ky-out (cat "key -n " ky_long)) ky_bad)
(assert-true "an option it has not is its help, not a list of the keys" (starts-with "Usage: key " (ky-out "key -z")))
