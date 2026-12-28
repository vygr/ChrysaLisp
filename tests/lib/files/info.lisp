(report-header "Source info: registers as they are written, and the source in the order it is read; what is said of a class is in cmd/tca and cmd/trace")
(import "lib/files/info.inc")

(assert-list-eq "runs of registers by their ends, one alone by itself" '("r1-r3" "r5") (format-group "r" '(1 2 3 5)))
(assert-list-eq "from 0, and two are a run" '(":d0-:d1" ":d14-:d15") (format-group ":d" '(0 1 14 15)))
(assert-list-eq "none of none" '() (format-group "r" '()))
(assert-list-eq "one" '("r7") (format-group "r" '(7)))

(defq fi_files (files-all-vp-source))
(assert-list-eq "each .vp of the tree is there the once" (sort (files-all-source '(".vp") 2)) (sort (filter (# (ends-with ".vp" %0)) fi_files)))
(assert-list-eq "none before one that it includes" '()
	(filter (# (defq at (!)) (some (# (defq to (find %0 fi_files)) (and to (> to at))) (files-depends %0))) fi_files))
