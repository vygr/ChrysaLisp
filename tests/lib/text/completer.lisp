(report-header "Completer: what a Tab does to a line")

(import "lib/text/completer.inc")

(defq co_words (Dictionary 31) co_tab (Completer co_words))
(each (# (. co_words :insert_word %0)) '("there" "these" "their" "then" "dyslexia" "dyslexic" "receive" "relieve" "phone" "fine" "really" "relay"))
(. co_words :count_words (string-stream "their there their these then their fine fine fine fine relay relay\nreceive"))
(defun co-tabs (text cursor tabs)
	;the line after so many Tabs, one after another, and its choices
	(defq out :nil)
	(times tabs
		(setq out (. co_tab :tab text cursor))
		(bind '(text1 cursor1 &ignore) out) (setq text text1 cursor cursor1))
	out)

(assert-list-eq "as far as all go, the rest of the line as it was, and no choice made" '("a dyslexi now" 9 ("dyslexia" "dyslexic") -1) (co-tabs "a dysl now" 6 1))
(assert-list-eq "where they part the commonest first, each in turn and round again" '("their" "then" "there" "these" "their") (map! (# (first (co-tabs "the" 3 (+ (!) 2)))) '() 0 5))
(assert-list-eq "a misspelt one is mended, its capital kept, and what is round it" '("(Receive)" 8 ("Receive" "Relieve") 0) (co-tabs "(Recieve)" 8 1))
(assert-list-eq "by sound, and a double left out, before a commoner word" '("phone" "really") (list (first (co-tabs "fone" 4 1)) (first (co-tabs "realy" 5 1))))
(assert-list-eq "a path, to where its ways part" '("see lib/text/dictionary.inc " "x lib/math/") (list (first (co-tabs "see lib/text/dictio" 19 1)) (first (co-tabs "x lib/mat" 9 1))))
(assert-list-eq "what is near nothing, or too little of it, is let be" '(("qqqzzz" 6 () -1) ("t" 1 () -1)) (list (co-tabs "qqqzzz" 6 1) (co-tabs "t" 1 1)))

(assert-list-eq "words nobody writes do not stop it, and the next Tab goes on from what it filled in" '(("relay" 5 ("relay" "relieve") 0) "relieve")
	(list (co-tabs "rel" 3 1) (first (co-tabs "rel" 3 2))))
(assert-list-eq "where a path parts what there is" '("apps/de" 7 ("demos/" "desktop/") -1) (co-tabs "apps/de" 7 1))
