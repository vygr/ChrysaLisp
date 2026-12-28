(report-header "Symbols: a code for each name, of those Unicode leaves to its users; what they are of is in lib/gui/symbol_set")
(import "lib/consts/symbols.inc")

;the words of the file from its names on, a name and its code
(defq kg_words (split (load "lib/consts/symbols.inc") (const (char-class " \t\n()")))
	kg_pairs (partition (slice kg_words (inc (find "defq" kg_words)) -1) 2) kg_codes (map (# (str-to-num (second %0))) kg_pairs))
(assert-true "a name and a code each" (every (# (and (= (length %0) 2) (starts-with "+sym_" (first %0)))) kg_pairs))
(assert-true "each over the one before it, so no two are one" (every (const <) kg_codes (rest kg_codes)))
;the private use area, U+E000 to U+F8FF
(assert-true "none is a char of a language" (<= 0xe000 (first kg_codes) (last kg_codes) 0xf8ff))
(assert-list-eq "loaded, each name is its code" kg_codes (map (# (eval (sym (first %0)))) kg_pairs))
