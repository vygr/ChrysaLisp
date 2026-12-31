;words that are too long for a line, as the lines of them

(import "gui/font/lisp.inc")

(defun words-lines (text font room limit)
	; (words-lines text font room limit) -> (line ...)
	;the words of a text as lines no wider than room, no more of them than
	;limit, the last with all that is left. A word is never cut
	(reduce (lambda (lines word)
			(defq line (if (nempty? lines) (cat (last lines) " " word) word))
			(when (and (nempty? lines)
					(or (= (length lines) limit) (<= (first (font-glyph-bounds font line)) room)))
				(pop lines) (setq word line))
			(push lines word))
		(split text " ") (list)))
