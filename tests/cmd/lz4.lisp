(report-header "lz4: a frame any LZ4 reads")
(import "lib/task/pipe.inc")

(defun lf-hex (cmdline)
	;what a command line says, in hex
	(defq out (list))
	(pipe-run cmdline (# (push out %0)))
	(hex-encode (join out "")))

;files of this run's own, by its pid
(defq lf_file (cat "tests/scratch/test_lz4_" (str (pii-pid))))

;the frame of the standard: the magic, the flags, how big a block may be and
;the check of those two, each block its length and what is in it, and a
;length of 0. A block no smaller for it is as it was, the top bit of its
;length set
(save "abc" lf_file)
(assert-eq "three bytes, a block as it was"
	"04224D184040C00300008061626300000000" (lf-hex (cat "lz4 " lf_file)))
(assert-eq "from stdin the same" "04224D184040C00300008061626300000000"
	(lf-hex (cat "cat " lf_file " | lz4")))
(assert-eq "-w: the least of the four sizes that holds it is said" "04224D184050770300008061626300000000"
	(lf-hex (cat "lz4 -w 65537 " lf_file)))
(save "" lf_file)
(assert-eq "of nothing, no block" "04224D184040C000000000" (lf-hex (cat "lz4 " lf_file)))
(save (apply (const cat) (map! (const (# "ChrysaLisp ")) '() 0 200)) lf_file)
(assert-true "what says one thing over and over is far smaller" (< (length (lf-hex (cat "lz4 " lf_file))) (* 2 (/ 2200 10))))
(pii-remove lf_file)
