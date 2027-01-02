(report-header "The words of a language model")

(import "lib/language/words.inc")

;a model of few words, in a folder as one is given out in: a byte is written as itself, or as one of the characters past
;those, \u0120 a space, and the tokens are in the order they were joined
(defq wd_dir (cat "tests/scratch/tmp_words_" (str (pii-time))) wd_each (lambda (fn) (each fn (list "vocab.json" "tokenizer.json")))
	wd_tokens '("!" "\\\q" "a" "b" "c" "\u0120" "\u00c3" "\u00a9" "\u0120a" "ab" "bc" "\u0120ab" "\\\\" "\u010a"))
(save (cat "{\n" (join (map (# (str "    \q" %0 "\q: " (!))) wd_tokens) ",\n") "\n}\n") (cat wd_dir "/vocab.json"))
(save "{\qversion\q: 1, \qadded_tokens\q: [{\qid\q: 14, \qcontent\q: \q<|end|>\q, \qspecial\q: true}], \qmodel\q: {}}" (cat wd_dir "/tokenizer.json"))
(defq wd_words (Words wd_dir))
;of a and b, and b and c, the two that were joined first are joined first, and a word goes with the space before it
(assert-list-eq "the pair of the least number is joined first" '((9 4) (8 10) (11) (2 5 11)) (map (# (. wd_words :joined %0)) '("abc" " abc" " ab" "a  ab")))
(assert-list-eq "what is written past the plain characters is the bytes it stands for" '((6 7) (1) (12) (13 9))
	(map (# (. wd_words :ids %0)) '("\xc3\xa9" "\q" "\\" "\nab")))
(assert-list-eq "back as it was, and one that is no text is only had by its name" '("ab \xc3\xa9!\n" 14 "")
	(list (. wd_words :text (. wd_words :ids "ab \xc3\xa9!\n")) (. wd_words :name '<|end|>) (. wd_words :bytes_of 14)))
(wd_each (# (pii-remove (cat wd_dir "/" %0))))
(pii-remove wd_dir)

;where a text is cut is as the models were taught it, each of these as the tokenizer of one has it
(defun wd-cut (text) (defq out (list) i 0) (while (< i (length text)) (defq to (words-next text i)) (push out (slice text i to)) (setq i to)) out)
(test-cases
	(wd-cut "Hello,   world!!  \n\n\n  It's we'LL go") '("Hello" "," "  " " world" "!!" "  \n\n\n" " " " It" "'s" " we" "'LL" " go")
	(wd-cut "x = 12.5\t\ty\r\n") '("x" " =" " " "1" "2" "." "5" "\t" "\ty" "\r\n")
	(wd-cut "(a) caf\xc3\xa9 \xe2\x80\x94 \xe6\x97\xa5\xe6\x9c\xac\xe3\x80\x82 ok   ") '("(a" ")" " caf\xc3\xa9" " \xe2\x80\x94" " \xe6\x97\xa5\xe6\x9c\xac" "\xe3\x80\x82" " ok" "   ")
	(wd-cut "!\n\nnext") '("!\n\n" "next"))
