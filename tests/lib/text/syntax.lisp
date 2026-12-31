(report-header "Syntax: the ink of each character of a line, and its tabs")

(import "lib/text/syntax.inc")

(defq sx_inks '(:ink_keyword1 :ink_keyword2 :ink_keyword3 :ink_keyword4 :ink_strings :ink_numbers
	:ink_keysyms :ink_constants :ink_globals :ink_comments :ink_text))

(defun sx-inks (syntax line)
	; (sx-inks syntax line) -> ((str key) ...)
	;the runs of a line that are of one ink, each its text and the name of the
	;ink. No two inks are given the one colour for it
	(defq runs (list))
	(each (lambda (cell)
			(defq key (some (# (if (= (logand cell (const (lognot 0xffffffff))) (get %0 syntax)) %0)) sx_inks)
				text (char (logand cell 0xffffffff)))
			(if (and (nempty? runs) (eql key (second (last runs))))
				(elem-set (last runs) 0 (cat (first (last runs)) text))
				(push runs (list text key))))
		(. syntax :colorise line))
	runs)

(defun sx-new ()
	; (sx-new) -> syntax
	(defq syntax (Syntax) colors (Fmap 1))
	(each (# (. colors :insert %0 (+ 0xff000000 (* (inc (!)) 0x101010)))) sx_inks)
	(. syntax :set_colors colors))

;what kind of name each is: a lambda, a macro, a function of VP, and a word
;of the language that is none of them
(assert-list-eq "words that have an ink of their own"
	'(("join" :ink_keyword2) (" " :ink_text) ("when" :ink_keyword3) (" " :ink_text) ("first" :ink_keyword1)
		(" " :ink_text) ("&rest" :ink_keyword4) (" mine" :ink_text))
	(sx-inks (sx-new) "join when first &rest mine"))
(assert-list-eq "a constant, a global, a key, a number, one below 0"
	'(("+mine" :ink_constants) (" " :ink_text) ("*mine*" :ink_globals) (" " :ink_text) (":mine" :ink_keysyms)
		(" " :ink_text) ("12" :ink_numbers) (" " :ink_text) ("-12" :ink_numbers))
	(sx-inks (sx-new) "+mine *mine* :mine 12 -12"))
(assert-list-eq "a string of each kind, and a comment"
	(list (list {\qa b\q} :ink_strings) '(" " :ink_text) '("{c d}" :ink_strings) '(" " :ink_text) '(";when" :ink_comments))
	(sx-inks (sx-new) (cat {\qa b\q} " {c d} ;when")))
(assert-list-eq "a line of nothing" '() (. (Syntax) :colorise ""))

;a string goes on from line to line
(defq sx_syntax (sx-new))
(assert-list-eq "a string left open is one on the next line, till it is shut"
	'((("{when" :ink_strings)) (("when}" :ink_strings) (" " :ink_text) ("when" :ink_keyword3)))
	(list (sx-inks sx_syntax "{when") (sx-inks sx_syntax "when} when")))

;tabs, to the column each is at, and never those in a string
(assert-list-eq "tabs made spaces, those of a string left" '("" "    a   b" "ab  {a\tb}   c")
	(map (# (. (Syntax) :line_expand %0 4)) '("" "\ta\tb" "ab\t{a\tb}\tc")))
(assert-list-eq "spaces made tabs, those of a string left" '("" "\ta\tb" "ab\t{a   b}\t   c")
	(map (# (. (Syntax) :line_compress %0 4)) '("" "    a   b" "ab  {a   b}    c")))

(assert-list-eq "a cell is the code of its character, its colour over that"
	(list (code "a") (pixmap-from-argb32 0xff123456 15))
	(list (logand (defq sx_cell (first (. (. (Syntax) :set_colors (scatter (Fmap 1) :ink_text 0xff123456)) :colorise "a"))) 0xffffffff)
		(logand (>> sx_cell 32) 0xffffffff)))
