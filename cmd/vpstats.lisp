(import "lib/task/options.inc")
(import "lib/asm/ops.inc")

(defq usage `(
(("-h" "--help")
"Usage: vpstats [options] [path] ...

    options:
        -h --help: this help info.

    Scan for VP instruction usage stats, of the VP made, the
    files of obj/vp/, not the source:

        files obj/vp/ .vp | vpstats

    If no paths given on command line
    then will take paths from stdin.")
))

;do the work on a file
(defun work (file)
	(lines! (lambda (line)
			(defq split_line (split line (const (char-class " ()'\t\r\q")))
				type (sym (first split_line)))
			(when (find type +vp_emit_ops)
				(pinsert inst_counts type (inc (ifn (pfind inst_counts type) 0))))
			:nil)
		(file-stream file)))

(defun main ()
	;initialize pipe details and command args, abort on error
	(when (and
			(defq stdio (create-stdio))
			(defq args (options stdio usage)))
		(defq inst_counts (pmap))
		(defq jobs (options-files args))
		;gather instruction stats
		(each (const work) (usort jobs))
		;display results
		(defq inst_list (partition inst_counts 2))
		(print "VP instruction usage stats")
		(print "Total instructions: " (reduce (# (+ %0 (second %1))) inst_list 0))
		(each (# (print "inst: " (pad (first %0) 16) " cnt: " (pad (second %0) 5)))
			(sort inst_list (# (- (second %1) (second %0)))))))
