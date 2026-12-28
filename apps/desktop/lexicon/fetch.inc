;what Datamuse has of a word: how it is said, what it means, and the words
;that mean the same and the other way

(import "lib/net/json_get.inc")
(import "lib/net/url.inc")

(defq +lexicon_site "http://api.datamuse.com/words?")

(defun lexicon-words (relation word most)
	; (lexicon-words relation word most) -> (word ...)
	(filter (const nempty?) (map (# (ifn (pfind %0 :word) ""))
		(ifn (json-get (cat +lexicon_site relation "=" (url-encode word) "&max=" (str most))) (list)))))

(defun lexicon-lookup (word)
	; (lexicon-lookup word) -> (:lookup word phonetic ((kind meaning) ...) (synonym ...) (antonym ...))
	(defq entries (ifn (json-get (cat +lexicon_site "sp=" (url-encode word) "&md=dpr&max=1")) (list))
		entry (if (nempty? entries) (first entries) (pmap)))
	(list :lookup word
		(ifn (some (# (if (starts-with "pron:" %0) (trim (slice %0 5 -1)))) (ifn (pfind entry :tags) (list))) "")
		(map (lambda (meaning)
				(if (defq tab (find "\t" meaning))
					(list (slice meaning 0 tab) (slice meaning (inc tab) -1))
					(list "def" meaning)))
			(ifn (pfind entry :defs) (list)))
		(lexicon-words "rel_syn" word 10) (lexicon-words "rel_ant" word 8)))
