(report-header "files: a folder, a file, or how the names begin")

(import "lib/task/pipe.inc")

(defun fi-said (line)
	(defq said "")
	(pipe-run line (lambda (text) (setq said (cat said text))))
	(split said "\n"))

(assert-list-eq "a folder, with its / or not" '(:t :t) (list (nempty? (fi-said "files lib/math/ .inc")) (eql (str (fi-said "files lib/math/ .inc")) (str (fi-said "files lib/math .inc")))))
(assert-list-eq "a file, if it ends so" '(("LLM.md") ()) (list (fi-said "files LLM.md .md") (fi-said "files LLM.md .inc")))
(assert-list-eq "those that begin so, in a folder and at the root" '(("lib/math/vector.inc") ("LLM.md"))
	(list (fi-said "files lib/math/vec .inc") (fi-said "files LL .md")))
(assert-list-eq "a folder that is not there is none of them" '() (fi-said "files lib/mat/ .inc"))
