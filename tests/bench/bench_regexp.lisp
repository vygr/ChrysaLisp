;regexps: a pattern of each kind matched and searched, some beside the
;hand-written primitive that does the same job, a text found as it is, the
;lines of a text in one call, and a pattern compiled; over a text made here,
;the same each run, so the times are of the engine and not of the tree

(defq br_templates (list
		"(defun name_~ (a b) (+ a b))"
		"	(defq x_~ ~.5 y \qtext\q)"
		"; a comment, line ~ of the words in it"
		"	(elem-get list ~)"
		""
		"		(eql a b) (nql c_~ d)"
		"	(lock-name ~ lock)"
		"(defmethod :thing_~ (this)")
	br_lines (map! (lambda ()
			(defq at (!) line (elem-get br_templates (% at (length br_templates))))
			(join (split line "~") (str at)))
		'() 0 2000)
	br_n (* 10 (length br_lines))
	br_re (Regexp 11)
	br_digits (char-class "0-9"))

(defun br-meta (pat &optional words) (if words (. br_re :compile pat :t) (. br_re :compile pat)))
(defq br_defun (br-meta "defun") br_absent (br-meta "zqzq")
	br_digit (br-meta "[0-9]") br_word1 (br-meta "^\\S+")
	br_alt (br-meta "(eql|nql) ") br_whole (br-meta "elem-get" :t)
	br_star (br-meta ".*lock") br_groups (br-meta "(\\w+)_(\\d+)")
	br_words3 (br-meta "\\w+-\\w+-\\w+") br_defq (br-meta "\\(defq [a-z_]+ ")
	br_real (br-meta "[0-9]+\\.[0-9]+") br_lazy (br-meta "[a-z]+?\\s")
	br_never (br-meta ".*zqzq"))

(bench "regexp match? defun, a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_defun)) br_lines)))
(bench "regexp match? zqzq, none in any line" br_n
	(times 10 (each (# (. br_re :match? %0 br_absent)) br_lines)))
(bench "regexp :search defun, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_defun)) br_lines)))
(bench "found? defun, a text as it is, a line" br_n
	(times 10 (each (# (found? %0 "defun")) br_lines)))
(bench "regexp :search_lines defun, a line" br_n
	(times 10 (. br_re :search_lines br_lines br_defun)))
(bench "regexp :search_lines zqzq, a line" br_n
	(times 10 (. br_re :search_lines br_lines br_absent)))
(bench "regexp match? [0-9], a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_digit)) br_lines)))
(bench "hand (bskipn digits), a line" br_n
	(times 10 (each (# (< (bskipn br_digits %0 0) (length %0))) br_lines)))
(bench "regexp :search ^\\S+, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_word1)) br_lines)))
(bench "hand (bskipn white_space), a line" br_n
	(times 10 (each (# (bskipn +char_class_white_space %0 0)) br_lines)))
(bench "regexp match? (eql|nql), a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_alt)) br_lines)))
(bench "regexp match? elem-get whole word, a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_whole)) br_lines)))
(bench "regexp match? .*lock, a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_star)) br_lines)))
(bench "regexp :search (\\w+)_(\\d+), groups, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_groups)) br_lines)))
(bench "regexp :search \\w+-\\w+-\\w+, a chain, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_words3)) br_lines)))
(bench "regexp :search \\(defq [a-z_]+ , a chain, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_defq)) br_lines)))
(bench "regexp :search [0-9]+\\.[0-9]+, a chain, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_real)) br_lines)))
(bench "regexp :search [a-z]+?\\s, a lazy chain, a line" br_n
	(times 10 (each (# (. br_re :search %0 br_lazy)) br_lines)))
(bench "regexp :search_lines \\(defq [a-z_]+ , a chain, a line" br_n
	(times 10 (. br_re :search_lines br_lines br_defq)))
(bench "regexp match? .*zqzq, no line holds zqzq, a line" br_n
	(times 10 (each (# (. br_re :match? %0 br_never)) br_lines)))
(bench "a pattern compiled, a new engine each" 1000
	(times 1000 (. (Regexp 1) :compile "(\\w+)_(\\d+)")))
